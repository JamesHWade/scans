scans_app_context_ui <- function(info) {
  fields <- c(
    "Trajectory" = info$trajectory_id[[1L]],
    "Run" = info$run_id[[1L]],
    "Parent" = info$parent_trajectory_id[[1L]],
    "Source" = info$source_type[[1L]],
    "Source ID" = info$source_id[[1L]],
    "Source URI" = info$source_uri[[1L]],
    "Task" = info$task_id[[1L]],
    "Sample" = info$sample_id[[1L]],
    "Epoch" = info$epoch[[1L]],
    "Agent" = info$agent[[1L]],
    "Model" = info$model[[1L]],
    "Started" = scans_app_time_string(info$started_at[[1L]]),
    "Completed" = scans_app_time_string(info$completed_at[[1L]]),
    "Error" = info$error[[1L]]
  )
  fields <- fields[!is.na(fields) & nzchar(fields)]
  metadata <- info$metadata[[1L]]
  has_metadata <- is.list(metadata) && length(metadata) > 0L
  if (length(fields) == 0L && !has_metadata) {
    return(scans_app_empty_ui(
      "No additional context is recorded.",
      compact = TRUE
    ))
  }
  htmltools::tags$dl(
    class = "scans-app-context",
    htmltools::tagList(Map(
      function(label, value) {
        htmltools::tagList(
          htmltools::tags$dt(label),
          htmltools::tags$dd(value)
        )
      },
      names(fields),
      fields
    )),
    if (has_metadata) {
      htmltools::tagList(
        htmltools::tags$dt(class = "scans-app-context-section", "Metadata"),
        htmltools::tags$dd(
          class = "scans-app-context-metadata",
          scans_app_metadata_ui(metadata)
        )
      )
    }
  )
}

# Flatten metadata to dotted keys and bound each displayed value.
scans_app_metadata_ui <- function(metadata, max_chars = 300L) {
  entries <- scans_app_flatten_metadata(metadata)
  if (length(entries) == 0L) {
    return(scans_app_empty_ui("No metadata recorded.", compact = TRUE))
  }
  htmltools::tags$dl(
    class = "scans-app-metadata",
    htmltools::tagList(Map(
      function(key, value) {
        htmltools::tagList(
          htmltools::tags$dt(key),
          htmltools::tags$dd(scans_app_truncate(value, max_chars))
        )
      },
      names(entries),
      entries
    ))
  )
}

scans_app_flatten_metadata <- function(value, prefix = "", depth = 0L) {
  if (depth > 6L) {
    return(stats::setNames(list(scans_app_value_text(value)), prefix))
  }
  if (is.list(value)) {
    if (length(value) == 0L) {
      return(list())
    }
    keys <- names(value)
    if (is.null(keys)) {
      keys <- as.character(seq_along(value))
    }
    blank <- is.na(keys) | !nzchar(keys)
    keys[blank] <- as.character(which(blank))
    entries <- Map(
      function(key, item) {
        scans_app_flatten_metadata(
          item,
          prefix = if (nzchar(prefix)) paste(prefix, key, sep = ".") else key,
          depth = depth + 1L
        )
      },
      keys,
      value
    )
    return(do.call(c, unname(entries)))
  }
  if (is.null(value) || length(value) == 0L) {
    return(list())
  }
  if (is.atomic(value) && length(value) == 1L && is.na(value)) {
    return(list())
  }
  text <- if (is.atomic(value) && length(value) == 1L) {
    if (is.numeric(value)) {
      format(value, big.mark = ",", scientific = FALSE, trim = TRUE)
    } else {
      as.character(value)
    }
  } else if (is.atomic(value)) {
    paste(as.character(value), collapse = ", ")
  } else {
    scans_app_value_text(value)
  }
  stats::setNames(list(text), prefix)
}

scans_app_labeled_value <- function(label, value) {
  text <- scans_app_value_text(value)
  if (is.null(text)) {
    return(NULL)
  }
  htmltools::div(
    class = "scans-app-labeled-value",
    htmltools::tags$strong(label),
    htmltools::tags$pre(htmltools::tags$code(text))
  )
}

scans_app_badge <- function(text, tone = "quiet") {
  if (!scans_app_has_string(text)) {
    return(NULL)
  }
  htmltools::tags$span(
    class = paste0(
      "scans-app-badge scans-app-badge-",
      scans_app_css_token(tone)
    ),
    text
  )
}

scans_app_status_badge <- function(status) {
  if (!scans_app_has_string(status)) {
    return(NULL)
  }
  tone <- if (status %in% c("completed", "succeeded", "success", "passed")) {
    "success"
  } else if (status %in% c("failed", "error")) {
    "danger"
  } else {
    "quiet"
  }
  scans_app_badge(scans_app_title_case(status), tone)
}

scans_app_empty_ui <- function(text, compact = FALSE) {
  htmltools::div(
    class = paste(
      "scans-app-empty",
      if (compact) "scans-app-empty-compact" else ""
    ),
    text
  )
}

# Format scalars and flat named lists directly; use JSON for nested values
# and str() for objects JSON cannot represent.
scans_app_value_text <- function(value, max_chars = 4000L) {
  if (is.null(value) || length(value) == 0L) {
    return(NULL)
  }
  text <- scans_app_format_value(value)
  scans_app_truncate(text, max_chars)
}

scans_app_format_value <- function(value) {
  if (is.atomic(value) && is.null(names(value))) {
    if (length(value) == 1L) {
      return(scans_app_format_scalar(value))
    }
    if (length(value) <= 20L) {
      return(paste(
        vapply(value, scans_app_format_scalar, character(1)),
        collapse = ", "
      ))
    }
  }
  is_flat <- (is.list(value) || is.atomic(value)) &&
    !is.null(names(value)) &&
    all(nzchar(names(value))) &&
    all(vapply(
      value,
      function(x) is.atomic(x) && length(x) == 1L,
      logical(1)
    ))
  if (is_flat) {
    return(paste(
      names(value),
      vapply(value, scans_app_format_scalar, character(1)),
      sep = ": ",
      collapse = "\n"
    ))
  }
  if (rlang::is_installed("jsonlite")) {
    json <- tryCatch(
      jsonlite::toJSON(
        value,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null",
        na = "null",
        force = TRUE,
        digits = NA
      ),
      error = function(cnd) NULL
    )
    if (!is.null(json)) {
      return(as.character(json))
    }
  }
  paste(
    utils::capture.output(
      utils::str(
        value,
        max.level = 4L,
        give.attr = FALSE,
        strict.width = "cut",
        width = 80L
      )
    ),
    collapse = "\n"
  )
}

scans_app_format_scalar <- function(x) {
  if (is.na(x)) {
    return("NA")
  }
  if (is.character(x)) {
    return(x)
  }
  format(x, scientific = FALSE, trim = TRUE)
}

# Payload text in the transcript is bounded so one oversized tool result
# cannot stall the browser; the marker says how much was left out.
scans_app_text_limit <- 20000L

scans_app_bounded_text <- function(text, max_chars = scans_app_text_limit) {
  if (is.na(text) || nchar(text) <= max_chars) {
    return(text)
  }
  omitted <- nchar(text) - max_chars
  paste0(
    substr(text, 1L, max_chars),
    "\n\u2026 [truncated: ",
    format(omitted, big.mark = ","),
    " more characters]"
  )
}

# Remove Markdown formatting from titles and list snippets.
scans_app_strip_markdown <- function(text) {
  text <- gsub("```[^`]*```", " ", text)
  text <- gsub("`([^`]*)`", "\\1", text)
  text <- gsub("!\\[([^]]*)\\]\\([^)]*\\)", "\\1", text)
  text <- gsub("\\[([^]]*)\\]\\([^)]*\\)", "\\1", text)
  text <- gsub("(^|\\s)#{1,6}\\s+", "\\1", text)
  text <- gsub("(\\*\\*|__)(.+?)\\1", "\\2", text, perl = TRUE)
  text <- gsub("(^|[^*\\w])[*_]([^*_]+)[*_]", "\\1\\2", text)
  text <- gsub("(^|\\n)\\s*(>|[-*+]|\\d+\\.)\\s+", "\\1", text)
  text
}

scans_app_truncate <- function(text, max_chars) {
  if (is.na(text) || nchar(text) <= max_chars) {
    return(text)
  }
  paste0(substr(text, 1L, max_chars - 1L), "\u2026")
}

scans_app_has_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

scans_app_title_case <- function(x) {
  if (!scans_app_has_string(x)) {
    return("")
  }
  x <- gsub("_", " ", x)
  paste0(toupper(substr(x, 1L, 1L)), substr(x, 2L, nchar(x)))
}

scans_app_css_token <- function(x) {
  token <- tolower(scans_app_first_string(x, "quiet"))
  gsub("[^a-z0-9-]+", "-", token)
}

scans_app_event_dom_id <- function(row) {
  paste0(
    "scans-app-event-",
    utils::URLencode(as.character(row), reserved = TRUE, repeated = TRUE)
  )
}

scans_app_time_string <- function(x) {
  if (is.na(x)) {
    return(NA_character_)
  }
  format(x, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
}

scans_app_dependency <- function(package_version = utils::packageVersion) {
  htmltools::htmlDependency(
    name = "scans-app",
    version = as.character(package_version("scans")),
    src = c(
      file = system.file("www", "scans-app", package = "scans")
    ),
    stylesheet = "scans-app.css",
    script = "scans-app.js"
  )
}

# Treat model output as untrusted HTML. Parse rendered Markdown and retain
# only allowed elements and attributes. Commonmark 2.0 removed its sanitize
# argument, so sanitization is handled here. Without commonmark or xml2,
# display the original text.
scans_app_markdown <- function(text, spans = NULL) {
  if (!scans_app_has_string(text)) {
    return(NULL)
  }
  usable <- requireNamespace("commonmark", quietly = TRUE) &&
    requireNamespace("xml2", quietly = TRUE)
  if (!usable) {
    if (length(spans)) {
      return(htmltools::div(
        class = "scans-app-prose scans-app-prose-plain",
        scans_app_plain_spans_ui(text, spans)
      ))
    }
    return(htmltools::div(
      class = "scans-app-prose scans-app-prose-plain",
      text
    ))
  }
  html <- commonmark::markdown_html(
    text,
    smart = TRUE,
    extensions = c("table", "strikethrough", "autolink")
  )
  sanitized <- scans_app_sanitize_html(html)
  if (length(spans)) {
    sanitized <- scans_app_inject_html_spans(sanitized, text, spans)
  }
  htmltools::div(
    class = "scans-app-prose",
    htmltools::HTML(sanitized)
  )
}

scans_app_resolve_non_overlapping_spans <- function(spans, max_len = NULL) {
  if (!length(spans)) {
    return(list())
  }
  valid <- Filter(
    function(sp) {
      is.list(sp) &&
        is.numeric(sp$start) &&
        is.numeric(sp$end) &&
        length(sp$start) == 1L &&
        length(sp$end) == 1L &&
        is.finite(sp$start) &&
        is.finite(sp$end) &&
        sp$start == floor(sp$start) &&
        sp$end == floor(sp$end) &&
        sp$start >= 1L &&
        sp$start <= sp$end &&
        (is.null(max_len) || sp$end <= max_len)
    },
    spans
  )
  if (!length(valid)) {
    return(list())
  }
  starts <- vapply(valid, function(sp) as.integer(sp$start), integer(1))
  widths <- vapply(
    valid,
    function(sp) as.integer(sp$end - sp$start),
    integer(1)
  )
  ord <- order(starts, -widths, method = "radix")
  kept <- list()
  cursor <- 0L
  for (idx in ord) {
    sp <- valid[[idx]]
    if (sp$start > cursor) {
      sp$start <- as.integer(sp$start)
      sp$end <- as.integer(sp$end)
      kept[[length(kept) + 1L]] <- sp
      cursor <- sp$end
    }
  }
  kept
}

scans_app_span_mark_tag <- function(text, sp) {
  severity <- scans_app_css_token(sp$severity %||% "warning")
  finding_id <- if (scans_app_has_string(sp$finding_id)) sp$finding_id
  tooltip <- if (scans_app_has_string(sp$tooltip)) sp$tooltip
  htmltools::tags$mark(
    class = paste(
      "scans-app-span-highlight",
      paste0("scans-app-span-highlight-", severity)
    ),
    tabindex = "0",
    role = "button",
    `data-scans-finding` = finding_id,
    title = tooltip,
    text
  )
}

scans_app_plain_spans_ui <- function(text, spans) {
  resolved <- scans_app_resolve_non_overlapping_spans(spans, nchar(text))
  if (!length(resolved)) {
    return(text)
  }
  parts <- list()
  pos <- 1L
  for (sp in resolved) {
    if (sp$start > pos) {
      parts[[length(parts) + 1L]] <- substr(text, pos, sp$start - 1L)
    }
    parts[[length(parts) + 1L]] <- scans_app_span_mark_tag(
      substr(text, sp$start, sp$end),
      sp
    )
    pos <- sp$end + 1L
  }
  if (pos <= nchar(text)) {
    parts[[length(parts) + 1L]] <- substr(text, pos, nchar(text))
  }
  htmltools::tagList(parts)
}

scans_app_render_plain_text <- function(md_text) {
  if (!scans_app_has_string(md_text)) {
    return("")
  }
  rendered <- tryCatch(
    {
      md <- commonmark::markdown_html(
        md_text,
        smart = TRUE,
        extensions = c("table", "strikethrough", "autolink")
      )
      frag <- xml2::read_html(paste0(
        "<div>",
        scans_app_sanitize_html(md),
        "</div>"
      ))
      xml2::xml_text(xml2::xml_find_first(frag, "//div"))
    },
    error = function(cnd) md_text
  )
  if (!grepl("\n$", md_text)) {
    rendered <- sub("\n$", "", rendered)
    trail_ws <- regmatches(md_text, regexpr("[ \t]+$", md_text))
    if (length(trail_ws) == 1L && nzchar(trail_ws)) {
      rendered <- paste0(rendered, trail_ws)
    }
  }
  rendered
}

scans_app_pick_literal_match <- function(haystack, needle, expected_start_fn) {
  if (!scans_app_has_string(needle)) {
    return(NULL)
  }
  hits <- gregexpr(needle, haystack, fixed = TRUE)[[1L]]
  if (length(hits) == 1L && hits[[1L]] == -1L) {
    return(NULL)
  }
  lens <- attr(hits, "match.length")
  pick <- if (length(hits) == 1L) {
    1L
  } else {
    which.min(abs(as.integer(hits) - expected_start_fn()))
  }
  start <- as.integer(hits[[pick]])
  c(start, start + as.integer(lens[[pick]]) - 1L)
}

# Map an excerpt into normalized whitespace coordinates back to original
# indices so line wraps or markdown softbreaks still match cleanly.
scans_app_ws_norm_match <- function(haystack, needle, expected_start_fn) {
  if (!nzchar(haystack) || !nzchar(needle)) {
    return(NULL)
  }
  norm_needle <- trimws(gsub("\\s+", " ", needle))
  if (!nzchar(norm_needle)) {
    return(NULL)
  }
  chars <- strsplit(haystack, "", fixed = TRUE)[[1L]]
  out <- character(length(chars))
  orig_idx <- integer(length(chars))
  k <- 0L
  in_ws <- FALSE
  for (i in seq_along(chars)) {
    ch <- chars[[i]]
    if (grepl("^\\s$", ch)) {
      if (k > 0L && !in_ws) {
        k <- k + 1L
        out[[k]] <- " "
        orig_idx[[k]] <- i
        in_ws <- TRUE
      }
    } else {
      k <- k + 1L
      out[[k]] <- ch
      orig_idx[[k]] <- i
      in_ws <- FALSE
    }
  }
  if (k == 0L) {
    return(NULL)
  }
  if (in_ws) {
    k <- k - 1L
  }
  if (k == 0L) {
    return(NULL)
  }
  norm_hay <- paste(out[seq_len(k)], collapse = "")
  orig_idx <- orig_idx[seq_len(k)]
  hits <- gregexpr(norm_needle, norm_hay, fixed = TRUE)[[1L]]
  if (length(hits) == 1L && hits[[1L]] == -1L) {
    return(NULL)
  }
  lens <- attr(hits, "match.length")
  starts <- orig_idx[as.integer(hits)]
  pick <- if (length(hits) == 1L) {
    1L
  } else {
    which.min(abs(starts - expected_start_fn()))
  }
  n_start <- as.integer(hits[[pick]])
  n_end <- n_start + as.integer(lens[[pick]]) - 1L
  c(orig_idx[[n_start]], orig_idx[[n_end]])
}

scans_app_best_candidate_match <- function(
  candidates,
  matcher,
  expected_start_fn
) {
  hits <- list()
  for (cand in candidates) {
    hit <- matcher(cand)
    if (!is.null(hit)) {
      hits[[length(hits) + 1L]] <- hit
    }
  }
  if (!length(hits)) {
    return(NULL)
  }
  if (length(hits) == 1L) {
    return(hits[[1L]])
  }
  expected <- expected_start_fn()
  dists <- vapply(
    hits,
    function(hit) abs(hit[[1L]] - expected),
    numeric(1)
  )
  hits[[which.min(dists)]]
}

scans_app_locate_rendered_span <- function(
  rendered_text,
  raw_excerpt,
  prefix_raw = ""
) {
  if (!nzchar(rendered_text) || !scans_app_has_string(raw_excerpt)) {
    return(NULL)
  }
  cache <- new.env(parent = emptyenv())
  expected_start_fn <- function() {
    if (is.null(cache$expected_start)) {
      cache$expected_start <- nchar(scans_app_render_plain_text(prefix_raw)) +
        1L
    }
    cache$expected_start
  }
  rendered_excerpt <- scans_app_render_plain_text(raw_excerpt)
  literal_candidates <- unique(c(
    raw_excerpt,
    rendered_excerpt,
    trimws(rendered_excerpt)
  ))
  literal_candidates <- literal_candidates[nzchar(literal_candidates)]
  hit <- scans_app_best_candidate_match(
    literal_candidates,
    function(cand) {
      scans_app_pick_literal_match(rendered_text, cand, expected_start_fn)
    },
    expected_start_fn
  )
  if (!is.null(hit)) {
    return(hit)
  }
  ws_candidates <- unique(c(rendered_excerpt, raw_excerpt))
  ws_candidates <- ws_candidates[nzchar(ws_candidates)]
  scans_app_best_candidate_match(
    ws_candidates,
    function(cand) {
      scans_app_ws_norm_match(rendered_text, cand, expected_start_fn)
    },
    expected_start_fn
  )
}

scans_app_inject_html_spans <- function(sanitized_html, raw_text, spans) {
  root_name <- "scans-span-root"
  doc <- xml2::read_html(paste0(
    "<",
    root_name,
    ">",
    sanitized_html,
    "</",
    root_name,
    ">"
  ))
  root <- xml2::xml_find_first(doc, paste0("//", root_name))
  text_nodes <- xml2::xml_find_all(root, ".//text()")
  if (length(text_nodes) == 0L) {
    return(sanitized_html)
  }
  node_texts <- vapply(text_nodes, xml2::xml_text, character(1))
  node_lens <- nchar(node_texts)
  rendered_text <- paste(node_texts, collapse = "")

  mapped <- list()
  for (sp in spans) {
    if (
      !is.list(sp) ||
        !is.numeric(sp$start) ||
        !is.numeric(sp$end) ||
        length(sp$start) != 1L ||
        length(sp$end) != 1L ||
        !is.finite(sp$start) ||
        !is.finite(sp$end) ||
        sp$start < 1L ||
        sp$start > sp$end ||
        sp$end > nchar(raw_text)
    ) {
      next
    }
    start_pos <- as.integer(sp$start)
    end_pos <- as.integer(sp$end)
    raw_excerpt <- substr(raw_text, start_pos, end_pos)
    prefix_raw <- if (start_pos > 1L) {
      substr(raw_text, 1L, start_pos - 1L)
    } else {
      ""
    }
    pos <- scans_app_locate_rendered_span(
      rendered_text,
      raw_excerpt,
      prefix_raw = prefix_raw
    )
    if (!is.null(pos)) {
      sp_rendered <- sp
      sp_rendered$start <- pos[[1L]]
      sp_rendered$end <- pos[[2L]]
      mapped[[length(mapped) + 1L]] <- sp_rendered
    }
  }
  resolved <- scans_app_resolve_non_overlapping_spans(
    mapped,
    nchar(rendered_text)
  )
  if (!length(resolved)) {
    return(sanitized_html)
  }

  node_ends <- cumsum(node_lens)
  node_starts <- c(1L, utils::head(node_ends, -1L) + 1L)
  for (idx in seq_along(text_nodes)) {
    len <- node_lens[[idx]]
    if (len == 0L) {
      next
    }
    n_start <- node_starts[[idx]]
    n_end <- node_ends[[idx]]
    overlapping <- Filter(
      function(sp) sp$start <= n_end && sp$end >= n_start,
      resolved
    )
    if (!length(overlapping)) {
      next
    }
    txt <- node_texts[[idx]]
    cursor <- 1L
    pieces <- character()
    for (sp in overlapping) {
      local_start <- max(1L, sp$start - n_start + 1L)
      local_end <- min(len, sp$end - n_start + 1L)
      if (local_start > cursor) {
        pieces <- c(
          pieces,
          as.character(htmltools::htmlEscape(substr(
            txt,
            cursor,
            local_start - 1L
          )))
        )
      }
      hit_txt <- substr(txt, local_start, local_end)
      severity <- scans_app_css_token(sp$severity %||% "warning")
      attrs <- paste0(
        ' class="scans-app-span-highlight scans-app-span-highlight-',
        as.character(htmltools::htmlEscape(severity, attribute = TRUE)),
        '" tabindex="0" role="button"',
        if (scans_app_has_string(sp$finding_id)) {
          paste0(
            ' data-scans-finding="',
            as.character(htmltools::htmlEscape(
              sp$finding_id,
              attribute = TRUE
            )),
            '"'
          )
        },
        if (scans_app_has_string(sp$tooltip)) {
          paste0(
            ' title="',
            as.character(htmltools::htmlEscape(sp$tooltip, attribute = TRUE)),
            '"'
          )
        }
      )
      pieces <- c(
        pieces,
        paste0(
          "<mark",
          attrs,
          ">",
          as.character(htmltools::htmlEscape(hit_txt)),
          "</mark>"
        )
      )
      cursor <- local_end + 1L
    }
    if (cursor <= len) {
      pieces <- c(
        pieces,
        as.character(htmltools::htmlEscape(substr(txt, cursor, len)))
      )
    }
    frag <- xml2::read_xml(
      paste0(
        "<scans-span-frag>",
        paste(pieces, collapse = ""),
        "</scans-span-frag>"
      ),
      options = character()
    )
    anchor_doc <- xml2::read_xml("<scans-span-anchor/>")
    holder <- xml2::xml_replace(
      text_nodes[[idx]],
      xml2::xml_root(anchor_doc)
    )
    for (child in xml2::xml_contents(frag)) {
      xml2::xml_add_sibling(holder, child, .where = "before")
    }
    xml2::xml_remove(holder)
  }

  paste(
    vapply(xml2::xml_contents(root), as.character, character(1)),
    collapse = ""
  )
}

scans_app_allowed_tags <- c(
  "p",
  "br",
  "hr",
  "em",
  "strong",
  "del",
  "code",
  "pre",
  "blockquote",
  "ul",
  "ol",
  "li",
  "h1",
  "h2",
  "h3",
  "h4",
  "h5",
  "h6",
  "a",
  "span",
  "table",
  "thead",
  "tbody",
  "tr",
  "th",
  "td"
)

# Display these elements as escaped source to preserve their payload.
scans_app_opaque_tags <- c(
  "script",
  "style",
  "iframe",
  "object",
  "embed",
  "template",
  "svg",
  "math",
  "img",
  "input",
  "link",
  "meta",
  "base",
  "form",
  "video",
  "audio",
  "source",
  # libxml2 parses the content of these as raw text and flags those text
  # nodes as not-to-be-encoded, so an unwrapped payload would serialize
  # back out as live markup.
  "plaintext",
  "xmp",
  "listing",
  "noframes",
  "noembed",
  "noscript",
  "textarea",
  "title"
)

scans_app_allowed_attrs <- list(
  a = c("href", "title"),
  th = c("align", "colspan", "rowspan"),
  td = c("align", "colspan", "rowspan")
)

# Retain allowed elements and attributes. Unwrap readable children and
# escape opaque elements so unsafe markup remains visible as text.
scans_app_sanitize_html <- function(html) {
  root_name <- "scans-sanitizer-root"
  html <- scans_app_escape_html_declarations(html)
  # `<plaintext>` swallows the rest of the document, including the wrapper's
  # closing tag, so it is neutralised before parsing rather than as a node.
  html <- gsub("(?i)<(/?plaintext\\b)", "&lt;\\1", html, perl = TRUE)
  root_close <- paste0(
    "(?i)<(/\\s*(?:html|body|",
    root_name,
    ")\\b[^>]*>)"
  )
  html <- gsub(
    root_close,
    "&lt;\\1",
    html,
    perl = TRUE
  )
  doc <- xml2::read_html(paste0(
    "<",
    root_name,
    ">",
    html,
    "</",
    root_name,
    ">"
  ))
  root <- xml2::xml_find_first(doc, paste0("//", root_name))
  hidden <- xml2::xml_find_all(
    root,
    ".//comment() | .//processing-instruction()"
  )
  for (node in hidden) {
    scans_app_escape_node(node)
  }
  query <- paste0(
    ".//*[not(self::",
    paste(scans_app_allowed_tags, collapse = " or self::"),
    ")]"
  )
  # Bounded because rewriting a node re-queries the tree; a node that somehow
  # resisted both branches would otherwise spin here.
  for (pass in seq_len(20L)) {
    bad <- xml2::xml_find_all(root, query)
    if (length(bad) == 0L) {
      break
    }
    for (node in bad) {
      if (
        xml2::xml_name(node) %in%
          scans_app_opaque_tags ||
          length(xml2::xml_contents(node)) == 0L
      ) {
        scans_app_escape_node(node)
      } else {
        scans_app_unwrap_node(node)
      }
    }
  }
  for (node in xml2::xml_find_all(root, ".//*")) {
    name <- xml2::xml_name(node)
    keep <- scans_app_allowed_attrs[[name]] %||% character()
    for (attr in setdiff(names(xml2::xml_attrs(node)), keep)) {
      xml2::xml_attr(node, attr) <- NULL
    }
    if (identical(name, "a")) {
      href <- xml2::xml_attr(node, "href")
      if (!is.na(href) && !grepl("^(https?:|mailto:|#|/|\\.)", href)) {
        xml2::xml_attr(node, "href") <- NULL
      }
    }
  }
  paste(
    vapply(xml2::xml_contents(root), as.character, character(1)),
    collapse = ""
  )
}

scans_app_escape_html_declarations <- function(html) {
  locations <- gregexpr("(?i)<!DOCTYPE\\b[^>]*>", html, perl = TRUE)
  declarations <- regmatches(html, locations)
  escaped <- lapply(declarations, function(matches) {
    vapply(
      matches,
      function(match) as.character(htmltools::htmlEscape(match)),
      character(1)
    )
  })
  regmatches(html, locations) <- escaped
  html
}

# Rewrite a node as inline code holding its own serialized markup.
#
# The replacement is parsed from pre-escaped text rather than renamed in
# place: libxml2 keeps script and style content as raw text, so a renamed
# node would serialize its payload back out as live markup.
scans_app_escape_node <- function(node) {
  raw <- as.character(node)
  fragment <- xml2::read_html(paste0(
    "<div><code>",
    htmltools::htmlEscape(raw),
    "</code></div>"
  ))
  xml2::xml_replace(node, xml2::xml_find_first(fragment, "//code"))
  invisible(NULL)
}

# Text children are rebuilt rather than moved: libxml2 marks the text inside
# raw-text elements (script, xmp, noframes, ...) as not-to-be-encoded, and a
# moved node keeps that flag and serializes its `<` unescaped.
scans_app_unwrap_node <- function(node) {
  for (child in rev(xml2::xml_contents(node))) {
    if (identical(xml2::xml_type(child), "text")) {
      child <- scans_app_text_node(xml2::xml_text(child))
      if (is.null(child)) {
        next
      }
    }
    xml2::xml_add_sibling(node, child, .where = "after")
  }
  xml2::xml_remove(node)
}

scans_app_text_node <- function(text) {
  if (!nzchar(text)) {
    return(NULL)
  }
  fragment <- xml2::read_html(paste0(
    "<div>",
    htmltools::htmlEscape(text),
    "</div>"
  ))
  xml2::xml_contents(xml2::xml_find_first(fragment, "//div"))[[1]]
}
