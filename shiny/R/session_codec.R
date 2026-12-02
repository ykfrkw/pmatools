# session_codec.R - turning R values into JSON-safe data and back, for the
# saved-session file
#
# A saved session is a file the reviewer downloads, keeps, edits if they like,
# and uploads again - possibly into a newer app. So it carries DATA only:
# atomic vectors, data frames, and lists of those. Nothing here ever writes or
# reads a function, an environment, a call or a formula, and nothing here
# evaluates anything it reads. That is the reason R's own serialize() / RDS is
# not used: unserializing an uploaded file is a code-execution surface, and a
# shinyapps.io instance is shared infrastructure.
#
# Reads: any R value the session builder hands it (R/session_io.R).
# Produces: nested lists that jsonlite::toJSON() writes losslessly, and the R
# value back from what jsonlite::fromJSON(simplifyVector = FALSE) returns.
#
# Every packed node is tagged, so decoding never guesses a type:
#   {"t":"null"}
#   {"t":"vec","type":"double","v":[...],"names":[...],"na":[...]}
#   {"t":"factor","levels":[...],"v":[...]}
#   {"t":"df","cols":{"<name>":<vec node>,...},"order":[...],"nrow":n}
#   {"t":"list","v":[<node>,...],"names":[...]}
# NA positions travel in "na" rather than as JSON null, so an NA_character_
# and the string "NA" can never be confused, and so the vector keeps its type.
#
# THE ADMISSION RULE: a helper belongs here when it converts between R values
# and the tagged form, or limits what an uploaded file may contain. Anything
# that knows what a session IS (which inputs, which state fields, the schema
# version) belongs in R/session_io.R.

PMA_SESSION_ATOMIC_TYPES <- c("character", "double", "integer", "logical")
# Nesting deeper than this in an uploaded file is not something the app ever
# writes, so it is refused rather than walked.
PMA_SESSION_MAX_DEPTH <- 12L

pma_session_pack <- function(x) {
  if (is.null(x)) return(list(t = "null"))
  if (is.factor(x)) {
    return(list(t = "factor", levels = as.list(levels(x)),
                v = .pma_session_vec(as.integer(x))))
  }
  if (inherits(x, "POSIXct")) x <- format(x, "%Y-%m-%dT%H:%M:%S%z")
  if (inherits(x, "Date")) x <- format(x, "%Y-%m-%d")
  if (is.data.frame(x)) {
    cols <- list()
    for (nm in names(x)) cols[[nm]] <- pma_session_pack(x[[nm]])
    return(list(t = "df", cols = cols, order = as.list(names(x)),
                nrow = nrow(x), tibble = inherits(x, "tbl_df")))
  }
  if (is.atomic(x) && typeof(x) %in% PMA_SESSION_ATOMIC_TYPES) {
    return(.pma_session_vec(x))
  }
  if (is.list(x)) {
    out <- list(t = "list", v = lapply(unname(x), pma_session_pack))
    if (!is.null(names(x))) out$names <- as.list(names(x))
    return(out)
  }
  stop(sprintf("a value of type '%s' cannot be saved in a session file",
               typeof(x)), call. = FALSE)
}

# Like pma_session_pack(), but a value that cannot be packed comes back as
# NULL with ok = FALSE, so a builder can save what it can.
pma_session_pack_safely <- function(x) {
  tryCatch(list(value = pma_session_pack(x), ok = TRUE),
           error = function(e) list(value = NULL, ok = FALSE,
                                    message = conditionMessage(e)))
}

.pma_session_vec <- function(x) {
  na <- which(is.na(x))
  v <- as.list(unname(x))
  if (length(na)) v[na] <- list(NULL)
  # Inf / NaN have no JSON spelling; they are carried as strings.
  if (is.double(x)) {
    special <- which(!is.na(x) & !is.finite(x))
    for (i in special) v[[i]] <- as.character(x[[i]])
  }
  out <- list(t = "vec", type = typeof(x), v = v)
  if (length(na)) out$na <- as.list(na)
  if (!is.null(names(x))) out$names <- as.list(names(x))
  out
}

pma_session_unpack <- function(node, depth = 0L) {
  if (depth > PMA_SESSION_MAX_DEPTH) {
    stop("the session file is nested more deeply than the app writes",
         call. = FALSE)
  }
  if (!is.list(node) || !is.character(node$t) || length(node$t) != 1L) {
    stop("the session file contains a value without a type tag", call. = FALSE)
  }
  switch(node$t,
    null = NULL,
    vec = .pma_session_unvec(node),
    factor = {
      levels <- vapply(node$levels %||% list(), as.character, character(1))
      codes <- .pma_session_unvec(node$v)
      factor(levels[codes], levels = levels)
    },
    df = {
      order <- vapply(node$order %||% list(), as.character, character(1))
      nrow <- as.integer(node$nrow %||% 0L)
      cols <- lapply(order, function(nm) {
        pma_session_unpack(node$cols[[nm]], depth + 1L)
      })
      names(cols) <- order
      lens <- vapply(cols, length, integer(1))
      if (any(lens != nrow)) {
        stop("a table in the session file has columns of unequal length",
             call. = FALSE)
      }
      df <- if (length(cols)) {
        as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE,
                      optional = TRUE)
      } else {
        data.frame()[seq_len(nrow), , drop = FALSE]
      }
      rownames(df) <- NULL
      # ingest_data() returns a tibble, and code downstream may index it the
      # tibble way; the only class a file can ask for is that one.
      if (isTRUE(node[["tibble"]])) {
        class(df) <- c("tbl_df", "tbl", "data.frame")
      }
      df
    },
    list = {
      out <- lapply(node$v %||% list(), pma_session_unpack, depth = depth + 1L)
      if (!is.null(node$names)) {
        names(out) <- vapply(node$names, as.character, character(1))
      }
      out
    },
    stop(sprintf("the session file contains an unknown value type '%s'",
                 node$t), call. = FALSE)
  )
}

.pma_session_unvec <- function(node) {
  type <- node$type
  if (!is.character(type) || !type %in% PMA_SESSION_ATOMIC_TYPES) {
    stop("the session file contains a vector of an unsupported type",
         call. = FALSE)
  }
  # [[ ]], never $: `node$na` partial-matches `names` when "na" is absent.
  raw <- node[["v"]] %||% list()
  na <- as.integer(unlist(node[["na"]] %||% list()))
  # Element by element, so one element of the wrong shape is an error rather
  # than a silent coercion of the whole vector.
  one <- function(e, empty, cast) {
    if (is.null(e)) return(empty)
    if (length(e) != 1L || is.list(e)) {
      stop("a vector in the session file could not be read", call. = FALSE)
    }
    cast(e)
  }
  out <- switch(type,
    character = vapply(raw, one, character(1), NA_character_, as.character),
    double = vapply(raw, one, double(1), NA_real_, function(e) {
      suppressWarnings(as.double(e))
    }),
    integer = vapply(raw, one, integer(1), NA_integer_, as.integer),
    logical = vapply(raw, one, logical(1), NA, as.logical))
  if (length(na)) out[na[na >= 1L & na <= length(out)]] <- NA
  if (!is.null(node$names)) {
    names(out) <- vapply(node$names, as.character, character(1))
  }
  out
}

# A restored state field must have the shape the app writes: one string (or
# one integer for outcome_gen / step); sof_primary is a character vector.
pma_session_valid_state <- function(state) {
  ok <- vapply(names(state), function(f) {
    v <- state[[f]]
    if (is.null(v)) return(TRUE)
    if (f == "sof_primary") return(is.character(v) && length(v) <= 500L)
    if (!is.atomic(v) || length(v) != 1L || is.na(v)) return(FALSE)
    if (f %in% c("outcome_gen", "step")) {
      return(is.numeric(v) && v == round(v) && v >= 1 && v <= 1e6)
    }
    is.character(v) && nchar(v) <= 2000L
  }, logical(1))
  out <- state[ok]
  for (f in intersect(c("outcome_gen", "step"), names(out))) {
    out[[f]] <- as.integer(out[[f]])
  }
  attr(out, "rejected") <- names(state)[!ok]
  out
}
