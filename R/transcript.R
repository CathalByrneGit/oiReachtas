# Oireachtas debates are published as Akoma Ntoso 3.0 XML at data.oireachtas.ie.
# The XML structure is:
#
#   <akomaNtoso xmlns="http://docs.oasis-open.org/legaldocml/ns/akn/3.0">
#     <debate>
#       <meta>
#         <references>
#           <TLCPerson id="MemberCode" href="/ie/oireachtas/member/id/..." showAs="Full Name"/>
#           <TLCRole   id="role"       href="..."                          showAs="Role Name"/>
#         </references>
#       </meta>
#       <debateBody>
#         <debateSection id="..." name="debate">
#           <heading>Section Title</heading>
#           <!-- speeches can be at any depth of nested debateSections -->
#           <speech by="#MemberCode" as="#role">
#             <from>Full Name:</from>
#             <p>First paragraph.</p>
#             <p>Second paragraph.</p>
#           </speech>
#           <question by="#MemberCode" as="#role">...</question>
#           <answer   by="#MemberCode" as="#role">...</answer>
#         </debateSection>
#       </debateBody>
#     </debate>
#   </akomaNtoso>

# ---------------------------------------------------------------------------
# Public function
# ---------------------------------------------------------------------------

#' Retrieve and parse the full text of an Oireachtas debate transcript
#'
#' Fetches an [Akoma Ntoso](http://www.akomantoso.org/) 3.0 XML transcript
#' from `data.oireachtas.ie` and returns it as a tidy tibble with one row per
#' speech paragraph (or one row per speech when `by_para = FALSE`).
#'
#' The `formats_xml` column returned by [get_debates()] contains the URI
#' fragment to pass to this function.
#'
#' @param uri Character. Full URL **or** a fragment path (e.g.
#'   `"/ie/oireachtas/debate/..."`) from `get_debates()$formats_xml`. A vector
#'   of URIs is allowed: transcripts are fetched in turn (with a progress bar
#'   in interactive sessions) and row-bound, with an extra leading
#'   `debate_uri` column identifying the source.
#' @param by_para Logical. If `TRUE` (default) returns one row per paragraph.
#'   If `FALSE` collapses paragraphs into a single `text` string per speech
#'   (useful for document-level sentiment analysis).
#' @param include_narrative Logical. Include procedural `<narrative>` elements
#'   as rows with `speech_type = "narrative"`. Default `FALSE`.
#' @param on_error Character. Only used when `uri` has several elements:
#'   `"warn"` (default) skips transcripts that fail and emits one summary
#'   warning; `"stop"` re-throws the first error.
#'
#' @return A [tibble][tibble::tibble] (zero rows if the transcript contains no
#'   utterances) with columns:
#'   \describe{
#'     \item{`section_id`}{`debateSection` XML id attribute}
#'     \item{`section_heading`}{Heading of the innermost containing section}
#'     \item{`speech_no`}{Sequential speech/narrative index in the document}
#'     \item{`speech_type`}{`"speech"`, `"question"`, `"answer"`, or `"narrative"`}
#'     \item{`speaker_ref`}{Member code from the `by` attribute (NA when absent, e.g. narrative)}
#'     \item{`speaker_uri`}{Full member URI from `<meta>/<references>` (NA if not found)}
#'     \item{`speaker_name`}{Display name from `<from>` element or `<references>`}
#'     \item{`para_no`}{Paragraph number within speech (NA when `by_para = FALSE`)}
#'     \item{`text`}{Text content}
#'   }
#' @export
#'
#' @examples
#' \dontrun{
#' debates <- get_debates(chamber = "dail", date_start = "2023-01-17",
#'                        date_end = "2023-01-17")
#' transcript <- get_debate_text(debates$formats_xml[1])
#'
#' # One row per speech (for document-level analysis)
#' by_speech <- get_debate_text(debates$formats_xml[1], by_para = FALSE)
#' }
get_debate_text <- function(uri,
                            by_para            = TRUE,
                            include_narrative  = FALSE,
                            on_error           = c("warn", "stop")) {
  on_error <- match.arg(on_error)
  if (is.null(uri) || length(uri) == 0L || anyNA(uri) || !all(nzchar(uri))) {
    rlang::abort("`uri` must be one or more non-empty character strings",
                 class = "oireachtas_invalid_param")
  }

  one <- function(u) {
    .parse_akn(.oir_get_xml(u), by_para = by_para, include_narrative = include_narrative)
  }
  if (length(uri) == 1L) return(one(uri))

  failed <- character(0)
  res <- vector("list", length(uri))
  for (i in cli::cli_progress_along(uri, "Fetching transcripts")) {
    u <- uri[i]
    res[[i]] <- tryCatch(
      dplyr::mutate(one(u), debate_uri = u, .before = 1L),
      error = function(e) {
        if (on_error == "stop") stop(e)
        failed <<- c(failed, sprintf("%s (%s)", u, conditionMessage(e)))
        NULL
      }
    )
  }

  if (length(failed) > 0L) {
    warning(sprintf("[oiReachtas] %d of %d transcript(s) failed and were skipped:\n  %s",
                    length(failed), length(uri), paste(failed, collapse = "\n  ")),
            call. = FALSE)
  }
  dplyr::bind_rows(res)
}

# ---------------------------------------------------------------------------
# Internal parser
# ---------------------------------------------------------------------------

#' Parse an Akoma Ntoso 3.0 XML debate transcript into a tidy tibble
#'
#' @param xml_doc An xml2 document object.
#' @param by_para Logical. If TRUE, returns one row per paragraph. If FALSE, collapses speech.
#' @param include_narrative Logical. If TRUE, includes summary and narrative tags.
#'
#' @return A tibble with columns: section_id, section_heading, speech_no, speech_type,
#'   speaker_ref, speaker_uri, speaker_name, para_no, and text. Zero rows when
#'   the document has no utterances.
#' @keywords internal
.parse_akn <- function(xml_doc, by_para = TRUE, include_narrative = FALSE) {

  # 1. Namespace detection. Oireachtas XML fluctuates between .../akn/3.0 and
  #    .../akn/3.0/CSD13, so read it from the document rather than hard-coding.
  all_ns  <- xml2::xml_ns(xml_doc)
  akn_uri <- as.character(all_ns[grepl("legaldocml", all_ns)])[1L]
  ns      <- if (is.na(akn_uri)) {
    rlang::abort("Document is not Akoma Ntoso (no legaldocml namespace found)",
                 class = "oireachtas_invalid_param")
  } else {
    c(akn = akn_uri)
  }

  # Real documents use `eId`; older/simplified ones use `id`.
  id_attr <- function(node) {
    v <- xml2::xml_attr(node, "eId")
    if (is.na(v)) xml2::xml_attr(node, "id") else v
  }

  # 2. Speaker lookup from <meta>/<references>/<TLCPerson>
  ref_nodes <- xml2::xml_find_all(xml_doc, ".//akn:references/akn:TLCPerson", ns)
  speaker_lookup <- list()
  if (length(ref_nodes) > 0L) {
    ids <- vapply(ref_nodes, id_attr, character(1))
    speaker_lookup <- stats::setNames(
      purrr::map2(xml2::xml_attr(ref_nodes, "href"),
                  xml2::xml_attr(ref_nodes, "showAs"),
                  ~list(uri = .x, name = .y)),
      ids
    )
  }

  # 3. Utterance types
  utterance_types <- c("speech", "question", "answer")
  if (include_narrative) utterance_types <- c(utterance_types, "summary", "narrative")

  # 4. Walk sections. Only immediate children are inspected so nested
  #    sections are not double-counted (each is visited on its own).
  all_sections   <- xml2::xml_find_all(xml_doc, ".//akn:debateSection", ns)
  speech_counter <- 0L
  rows <- list()

  for (section in all_sections) {
    section_id   <- id_attr(section)
    heading_node <- xml2::xml_find_first(section, "./akn:heading", ns)

    # Strip the timestamp text often found inside headings
    section_heading <- if (!inherits(heading_node, "xml_missing")) {
      trimws(sub("\\d{2}:\\d{2}:\\d{2}.*$", "", xml2::xml_text(heading_node)))
    } else NA_character_

    for (child in xml2::xml_children(section)) {
      child_type <- xml2::xml_name(child)
      if (!child_type %in% utterance_types) next

      speech_counter <- speech_counter + 1L

      by_raw     <- xml2::xml_attr(child, "by")
      ref_key    <- sub("^#", "", by_raw)            # NA stays NA
      speaker_lu <- if (is.na(ref_key)) NULL else speaker_lookup[[ref_key]]

      # <from> text takes priority over the <references> lookup
      from_node <- xml2::xml_find_first(child, "./akn:from", ns)
      speaker_name <- if (!inherits(from_node, "xml_missing")) {
        trimws(sub(":+\\s*$", "", xml2::xml_text(from_node)))
      } else {
        speaker_lu$name %||% NA_character_
      }

      # Paragraphs (fall back to the element itself for block-level text)
      para_nodes <- xml2::xml_find_all(child, "./akn:p", ns)
      para_text  <- if (length(para_nodes) == 0L) {
        trimws(xml2::xml_text(child))
      } else {
        trimws(xml2::xml_text(para_nodes))
      }

      if (by_para) {
        n <- length(para_text)
        rows[[length(rows) + 1L]] <- list(
          section_id = rep(section_id, n), section_heading = rep(section_heading, n),
          speech_no = rep(speech_counter, n), speech_type = rep(child_type, n),
          speaker_ref = rep(ref_key, n),
          speaker_uri = rep(speaker_lu$uri %||% NA_character_, n),
          speaker_name = rep(speaker_name, n),
          para_no = seq_len(n), text = para_text
        )
      } else {
        rows[[length(rows) + 1L]] <- list(
          section_id = section_id, section_heading = section_heading,
          speech_no = speech_counter, speech_type = child_type,
          speaker_ref = ref_key, speaker_uri = speaker_lu$uri %||% NA_character_,
          speaker_name = speaker_name, para_no = NA_integer_,
          text = paste(para_text, collapse = "\n")
        )
      }
    }
  }

  if (length(rows) == 0L) {
    return(tibble::tibble(
      section_id = character(), section_heading = character(),
      speech_no = integer(), speech_type = character(),
      speaker_ref = character(), speaker_uri = character(),
      speaker_name = character(), para_no = integer(), text = character()
    ))
  }

  # One tibble built from column vectors (much faster than a tibble per row)
  cols <- c("section_id", "section_heading", "speech_no", "speech_type",
            "speaker_ref", "speaker_uri", "speaker_name", "para_no", "text")
  out <- stats::setNames(
    lapply(cols, function(col) unlist(lapply(rows, `[[`, col), use.names = FALSE)),
    cols
  )
  out$speech_no <- as.integer(out$speech_no)
  out$para_no   <- as.integer(out$para_no)
  tibble::as_tibble(out)
}
