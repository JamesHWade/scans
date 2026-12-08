"""Modal H100 ASGI endpoint exposing Quail AI-SQL for R `scans::quail_backend()`."""

from __future__ import annotations

import os
import secrets
import uuid
from typing import Any

import modal

app = modal.App("scans-quail")

model_cache = modal.Volume.from_name("scans-quail-cache", create_if_missing=True)

web_image = modal.Image.debian_slim(python_version="3.12").pip_install(
    "fastapi>=0.115.0",
    "uvicorn>=0.32.0",
)

worker_image = (
    modal.Image.debian_slim(python_version="3.12")
    .pip_install(
        "quail-engine>=0.1.0",
        "pyarrow>=17.0.0",
    )
    .env({"HF_HOME": "/cache/huggingface"})
)

runs_store = modal.Dict.from_name("scans-quail-runs", create_if_missing=True)

# DocumentProvider requires a uniquely keyed row identifier per table; tables not
# in this mapping (such as `losses`) are registered as plain Arrow tables.
ID_COLS: dict[str, str] = {
    "trajectories": "trajectory_id",
    "transcripts": "trajectory_id",
    "turns": "turn_id",
    "events": "event_id",
    "exchanges": "exchange_id",
    "evaluations": "evaluation_id",
}


def _table_from_payload(columns: dict[str, list[Any]]) -> "pa.Table":
    import pyarrow as pa

    if not columns:
        return pa.table({})
    return pa.table(columns)


def _normalize_span_value(val: Any) -> Any:
    """Convert Quail 0-based half-open [start, end) spans to R 1-based inclusive [start + 1, end]."""
    if val is None:
        return None
    if isinstance(val, dict) and "start" in val and "end" in val:
        start, end = val["start"], val["end"]
    elif isinstance(val, (list, tuple)) and len(val) >= 2:
        start, end = val[0], val[1]
    else:
        return val
    if start is None or end is None:
        return None
    start_i, end_i = int(start), int(end)
    if start_i < 0 or end_i <= start_i:
        return None
    return [start_i + 1, end_i]


def _normalize_spans(pydict: dict[str, list[Any]]) -> dict[str, list[Any]]:
    out = dict(pydict)
    for col_name, col_vals in pydict.items():
        if col_name == "char_span" or col_name.endswith("_char_span"):
            out[col_name] = [_normalize_span_value(v) for v in col_vals]
    return out


@app.cls(
    image=worker_image,
    gpu="H100",
    timeout=600,
    scaledown_window=120,
    volumes={"/cache": model_cache},
    secrets=[modal.Secret.from_name("quail-api-key", required=False)],
)
class QuailWorker:
    @modal.enter()
    def startup(self) -> None:
        self._sessions: dict[str, Any] = {}

    @modal.exit()
    def shutdown(self) -> None:
        for session in self._sessions.values():
            close_fn = getattr(session, "close", None)
            if callable(close_fn):
                close_fn()
        self._sessions.clear()

    def _get_session(self, model: str) -> Any:
        import quail

        if model not in self._sessions:
            config = quail.EngineConfig(model=model, device="h100-sxm")
            self._sessions[model] = quail.Session(config=config)
        return self._sessions[model]

    def _execute(
        self,
        model: str,
        sql: str,
        tables: dict[str, dict[str, list[Any]]],
    ) -> dict[str, Any]:
        import quail

        session = self._get_session(model)
        for name, cols in tables.items():
            arrow_tbl = _table_from_payload(cols)
            id_col = ID_COLS.get(name)
            if id_col is not None and id_col in arrow_tbl.column_names:
                session.register(
                    name,
                    quail.DocumentProvider.from_table(arrow_tbl, id_col=id_col),
                )
            else:
                session.register(name, arrow_tbl)
        result_tbl = session.sql(sql).collect()
        return {"columns": _normalize_spans(result_tbl.to_pydict())}

    @modal.method()
    def execute(
        self,
        model: str,
        sql: str,
        tables: dict[str, dict[str, list[Any]]],
    ) -> dict[str, Any]:
        return self._execute(model=model, sql=sql, tables=tables)

    @modal.method()
    def run_job(
        self,
        run_id: str,
        model: str,
        sql: str,
        tables: dict[str, dict[str, list[Any]]],
    ) -> None:
        try:
            result = self._execute(model=model, sql=sql, tables=tables)
            runs_store[run_id] = {"status": "completed", "result": result}
        except Exception as exc:  # noqa: BLE001
            runs_store[run_id] = {"status": "failed", "error": str(exc)}


@app.function(
    image=web_image,
    timeout=600,
    scaledown_window=120,
    secrets=[modal.Secret.from_name("quail-api-key", required=False)],
)
@modal.asgi_app()
def web() -> Any:
    from fastapi import Depends, FastAPI, Header, HTTPException
    from pydantic import BaseModel

    api = FastAPI(title="scans Quail AI-SQL Endpoint")
    worker = QuailWorker()

    class QueryRequest(BaseModel):
        model: str = "qwen3-4b-fp8"
        sql: str
        tables: dict[str, dict[str, list[Any]]]

    def verify_auth(authorization: str | None = Header(default=None)) -> None:
        expected = os.environ.get("QUAIL_API_KEY", "").strip()
        allow_unauth = (
            os.environ.get("QUAIL_ALLOW_UNAUTHENTICATED", "").strip().lower() == "true"
        )
        if not expected:
            if allow_unauth:
                return
            raise HTTPException(
                status_code=503,
                detail=(
                    "QUAIL_API_KEY is not configured. Configure the Modal secret "
                    "or set QUAIL_ALLOW_UNAUTHENTICATED=true for local development."
                ),
            )
        if not authorization or not authorization.startswith("Bearer "):
            raise HTTPException(status_code=401, detail="Missing Bearer token.")
        token = authorization.removeprefix("Bearer ").strip()
        if not secrets.compare_digest(token, expected):
            raise HTTPException(status_code=403, detail="Invalid API key.")

    @api.get("/health")
    def health() -> dict[str, str]:
        return {"status": "ok"}

    @api.post("/v1/query", dependencies=[Depends(verify_auth)])
    def query_sync(req: QueryRequest) -> dict[str, Any]:
        return worker.execute.remote(model=req.model, sql=req.sql, tables=req.tables)

    @api.post("/v1/runs", dependencies=[Depends(verify_auth)])
    def submit_run(req: QueryRequest) -> dict[str, str]:
        run_id = uuid.uuid4().hex
        runs_store[run_id] = {"status": "running"}
        worker.run_job.spawn(
            run_id=run_id,
            model=req.model,
            sql=req.sql,
            tables=req.tables,
        )
        return {"run_id": run_id, "status": "running"}

    @api.get("/v1/runs/{run_id}", dependencies=[Depends(verify_auth)])
    def get_run(run_id: str) -> dict[str, Any]:
        record = runs_store.get(run_id)
        if record is None:
            raise HTTPException(status_code=404, detail="Unknown run_id.")
        return {"run_id": run_id, **record}

    return api
