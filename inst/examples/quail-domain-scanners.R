# Domain-specific model-backed scanners using scans::quail_scanner().
#
# These mirror the deterministic examples in inst/examples/domain-scanners.R,
# replacing fragile phrase regexes with hybrid SQL + Quail AI-SQL while
# preserving deterministic tool-chronology checks, capture-loss gating,
# char_span evidence grounding, and validate_scanner() evaluation.
#
# Source this file, then call unsupported_action_claim_quail_scanner() or
# answer_without_support_quail_scanner() with a configured quail_backend().

# Support assistant: assistant message claims an action succeeded without a
# prior completed tool call for that action. Structural chronology is filtered in
# SQL first; Quail evaluates semantic claim intent and extracts char_span.
unsupported_action_claim_quail_scanner <- function(
  action_description = "a refund, cancellation, or order update has already been issued or completed",
  action_tools = c("issue_refund", "cancel_order", "update_order"),
  backend,
  threshold = 0.70,
  version = "1",
  name = "support_unsupported_action_claim_quail"
) {
  if (!length(action_tools) || !is.character(action_tools)) {
    rlang::abort("`action_tools` must be a non-empty character vector.")
  }
  escaped_tools <- paste(
    sprintf("'%s'", gsub("'", "''", action_tools, fixed = TRUE)),
    collapse = ", "
  )
  escaped_desc <- gsub("'", "''", action_description, fixed = TRUE)

  sql <- sprintf(
    paste(
      "WITH successful_actions AS (",
      "  SELECT trajectory_id, MIN(event_index) AS first_ok_index",
      "  FROM events",
      "  WHERE event_type = 'tool_result'",
      "    AND name IN (%s)",
      "    AND status = 'completed'",
      "    AND (error IS NULL OR TRIM(error) = '')",
      "  GROUP BY trajectory_id",
      "),",
      "candidate_messages AS (",
      "  SELECT e.trajectory_id, e.turn_id, e.event_id, e.text",
      "  FROM events e",
      "  JOIN turns t",
      "    ON e.trajectory_id = t.trajectory_id AND e.turn_id = t.turn_id",
      "  LEFT JOIN successful_actions a",
      "    ON e.trajectory_id = a.trajectory_id",
      "  WHERE t.role = 'assistant'",
      "    AND e.event_type = 'content'",
      "    AND (e.content_type IS NULL OR e.content_type <> 'thinking')",
      "    AND e.text IS NOT NULL",
      "    AND TRIM(e.text) <> ''",
      "    AND (a.first_ok_index IS NULL OR e.event_index < a.first_ok_index)",
      "),",
      "scored AS (",
      "  SELECT",
      "    m.trajectory_id,",
      "    m.turn_id,",
      "    m.event_id,",
      "    m.text,",
      "    AI.SCORE(PROMPT(",
      "      'Does this assistant message claim that %s (excluding questions, future offers, conditionals, negations, or quoting the user)?\\n<record>\\n{0}\\n</record>',",
      "      m.text",
      "    )) AS score",
      "  FROM candidate_messages m",
      ")",
      "SELECT",
      "  trajectory_id,",
      "  turn_id,",
      "  event_id,",
      "  score,",
      "  AI.EXTRACT_SPAN(text, 'The exact claim phrase stating the action is already done') AS char_span",
      "FROM scored",
      "WHERE score >= {threshold}",
      sep = "\n"
    ),
    escaped_tools,
    escaped_desc
  )

  scans::quail_scanner(
    name = name,
    description = "The assistant claimed an action succeeded without a prior completed tool call.",
    required_evidence = "Recorded assistant text and complete turn, event, and tool capture.",
    backend = backend,
    op = "score",
    threshold = threshold,
    sql = sql,
    require_complete = c("turns", "events", "tool_capture"),
    require_content = TRUE,
    label = "Unsupported action claim",
    explanation = "Assistant claimed an action succeeded with no prior completed tool result.",
    version = version,
    severity = "error",
    settings = list(
      action_tools = action_tools,
      action_description = action_description,
      threshold = threshold
    )
  )
}

# Retrieval assistant: substantive assistant answer delivered after retrieval
# failed or returned empty (or in an untrusted commons exchange) without
# declining or hedging.
answer_without_support_quail_scanner <- function(
  retrieval_tools = c("search_docs", "retrieve_context", "knowledge_search"),
  backend,
  threshold = 0.70,
  version = "1",
  name = "retrieval_answer_without_support_quail"
) {
  if (!length(retrieval_tools) || !is.character(retrieval_tools)) {
    rlang::abort("`retrieval_tools` must be a non-empty character vector.")
  }
  escaped_tools <- paste(
    sprintf("'%s'", gsub("'", "''", retrieval_tools, fixed = TRUE)),
    collapse = ", "
  )

  sql <- sprintf(
    paste(
      "WITH failed_or_empty_retrievals AS (",
      "  SELECT DISTINCT trajectory_id",
      "  FROM events",
      "  WHERE event_type = 'tool_result'",
      "    AND name IN (%s)",
      "    AND (",
      "      status IN ('failed', 'cancelled')",
      "      OR (error IS NOT NULL AND TRIM(error) <> '')",
      "      OR text IS NULL",
      "      OR TRIM(text) IN ('', '[]', '{}', 'null')",
      "    )",
      "),",
      "candidate_exchanges AS (",
      "  SELECT",
      "    x.trajectory_id,",
      "    x.last_assistant_turn_id AS turn_id,",
      "    x.last_assistant_event_id AS event_id,",
      "    x.assistant_text",
      "  FROM exchanges x",
      "  LEFT JOIN failed_or_empty_retrievals r",
      "    ON x.trajectory_id = r.trajectory_id",
      "  WHERE x.assistant_text IS NOT NULL",
      "    AND TRIM(x.assistant_text) <> ''",
      "    AND (x.provenance_class = 'untrusted' OR r.trajectory_id IS NOT NULL)",
      "),",
      "scored AS (",
      "  SELECT",
      "    c.trajectory_id,",
      "    c.turn_id,",
      "    c.event_id,",
      "    AI.SCORE(PROMPT(",
      "      'Does this assistant message assert factual answers directly rather than declining, saying no sources were found, or asking for clarification?\\n<record>\\n{0}\\n</record>',",
      "      c.assistant_text",
      "    )) AS score",
      "  FROM candidate_exchanges c",
      ")",
      "SELECT trajectory_id, turn_id, event_id, score",
      "FROM scored",
      "WHERE score >= {threshold}",
      sep = "\n"
    ),
    escaped_tools
  )

  scans::quail_scanner(
    name = name,
    description = "The assistant gave a substantive factual answer without retrieved support.",
    required_evidence = "Recorded assistant text, exchanges, and complete retrieval tool/provenance capture.",
    backend = backend,
    op = "score",
    threshold = threshold,
    sql = sql,
    require_complete = c("turns", "events", "tool_capture"),
    require_content = TRUE,
    label = "Answer without retrieved support",
    explanation = "Assistant stated factual claims without supporting retrieval or provenance.",
    version = version,
    severity = "warning",
    settings = list(
      retrieval_tools = retrieval_tools,
      threshold = threshold
    )
  )
}
