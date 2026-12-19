#' Read an ADIF (.adi) amateur radio log file
#'
#' Parses an Amateur Data Interchange Format (`.adi`) file into a tibble with
#' one row per QSO. Field values are read strictly by their declared character
#' length so embedded `"<"` characters and line breaks are preserved. The result
#' is designed to drop straight into `dplyr` / `ggplot2` pipelines.
#'
#' @param path Path to an `.adi` file.
#'
#' @return A tibble with one row per QSO and lowercase column names. All
#'   fields present in the file (including application-specific fields such as
#'   `APP_WSJTX_*`) are retained; missing fields in a record are `NA`. When
#'   present, `freq` is converted to numeric (MHz), `call`, `band`, and `mode`
#'   are upper-cased, and a `qso_datetime` column (`POSIXct`, UTC) is added from
#'   `qso_date` (`YYYYMMDD`) and `time_on` (`HHMM` or `HHMMSS`). Any parsed
#'   header fields are attached as a named list in the `"adif_header"`
#'   attribute.
#'
#' @export
#'
#' @examples
#' log <- sample_log()
#' head(log[, c("call", "band", "mode", "freq", "gridsquare", "qso_datetime")])
#' attr(log, "adif_header")
read_adif <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("`path` must be a single non-NA character string.", call. = FALSE)
  }
  if (!file.exists(path) || dir.exists(path)) {
    stop(sprintf("File not found: '%s'", path), call. = FALSE)
  }

  size <- file.info(path)$size
  if (is.na(size) || size == 0) {
    return(structure(.as_tidy(data.frame()), adif_header = list()))
  }

  raw_bytes <- readBin(path, what = "raw", n = size)
  text <- rawToChar(raw_bytes)
  Encoding(text) <- "UTF-8"

  if (substr(text, 1L, 1L) == "\ufeff") {
    text <- substring(text, 2L)
  }

  n <- nchar(text, type = "chars")
  if (n == 0L) {
    return(structure(.as_tidy(data.frame()), adif_header = list()))
  }

  in_header <- substr(text, 1L, 1L) != "<"
  header_fields <- list()
  records <- list()
  current <- list()

  lt_pos <- gregexpr("<", text, fixed = TRUE)[[1L]]
  gt_pos <- gregexpr(">", text, fixed = TRUE)[[1L]]
  if (length(lt_pos) == 1L && lt_pos[1L] == -1L) {
    lt_pos <- integer(0L)
  }
  if (length(gt_pos) == 1L && gt_pos[1L] == -1L) {
    gt_pos <- integer(0L)
  }

  n_lt <- length(lt_pos)
  n_gt <- length(gt_pos)
  i_lt <- 1L
  i_gt <- 1L
  pos <- 1L

  while (i_lt <= n_lt) {
    while (i_lt <= n_lt && lt_pos[i_lt] < pos) {
      i_lt <- i_lt + 1L
    }
    if (i_lt > n_lt) {
      break
    }

    open_pos <- lt_pos[i_lt]
    while (i_gt <= n_gt && gt_pos[i_gt] <= open_pos) {
      i_gt <- i_gt + 1L
    }
    if (i_gt > n_gt) {
      warning(
        sprintf("Malformed ADIF tag: unclosed '<' at character %d.", open_pos),
        call. = FALSE
      )
      break
    }

    close_pos <- gt_pos[i_gt]
    tag_raw <- substr(text, open_pos + 1L, close_pos - 1L)
    tag_lower <- tolower(tag_raw)

    if (tag_lower == "eoh") {
      if (in_header) {
        in_header <- FALSE
      } else {
        warning(
          sprintf("Unexpected <EOH> tag outside header at character %d.", open_pos),
          call. = FALSE
        )
      }
      pos <- close_pos + 1L
      next
    }

    if (tag_lower == "eor") {
      if (in_header) {
        warning(
          sprintf("Unexpected <EOR> tag inside header at character %d.", open_pos),
          call. = FALSE
        )
      } else if (length(current) > 0L) {
        records[[length(records) + 1L]] <- current
        current <- list()
      }
      pos <- close_pos + 1L
      next
    }

    if (grepl("<", tag_raw, fixed = TRUE)) {
      warning(
        sprintf("Malformed ADIF tag starting at character %d: '<%s>'.", open_pos, tag_raw),
        call. = FALSE
      )
      pos <- open_pos + 1L
      next
    }

    m <- regexec("^([A-Za-z0-9_]+):([0-9]+)(?::[A-Za-z0-9_]*)?$", tag_raw, perl = TRUE)
    parts <- regmatches(tag_raw, m)[[1L]]
    if (length(parts) == 0L) {
      warning(
        sprintf("Malformed ADIF tag at character %d: '<%s>'.", open_pos, tag_raw),
        call. = FALSE
      )
      pos <- close_pos + 1L
      next
    }

    field_name <- tolower(parts[2L])
    field_len <- as.integer(parts[3L])

    if (is.na(field_len)) {
      warning(
        sprintf("Malformed ADIF tag length at character %d: '<%s>'.", open_pos, tag_raw),
        call. = FALSE
      )
      pos <- close_pos + 1L
      next
    }

    if (field_len == 0L) {
      val <- ""
      pos <- close_pos + 1L
    } else {
      val_start <- close_pos + 1L
      val_end <- close_pos + field_len
      if (val_end > n) {
        warning(
          sprintf(
            "Truncated ADIF field '%s' at character %d: expected %d character(s), found %d.",
            field_name, open_pos, field_len, max(0L, n - close_pos)
          ),
          call. = FALSE
        )
        val_end <- n
      }
      val <- if (val_start <= val_end) substr(text, val_start, val_end) else ""
      val <- gsub("\r\n?", "\n", val)
      pos <- val_end + 1L
    }

    if (in_header) {
      header_fields[[field_name]] <- val
    } else {
      current[[field_name]] <- val
    }
  }

  if (in_header) {
    warning("ADIF header started without a closing <EOH> tag.", call. = FALSE)
  }

  if (length(current) > 0L) {
    warning("Trailing ADIF record missing <EOR>; skipping.", call. = FALSE)
  }

  n_rec <- length(records)
  if (n_rec == 0L) {
    return(structure(.as_tidy(data.frame()), adif_header = header_fields))
  }

  all_cols <- unique(unlist(lapply(records, names), use.names = FALSE))
  cols <- lapply(all_cols, function(col) {
    out <- rep(NA_character_, n_rec)
    for (i in seq_len(n_rec)) {
      val <- records[[i]][[col]]
      if (!is.null(val)) {
        out[i] <- val
      }
    }
    out
  })
  names(cols) <- all_cols

  df <- as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)

  if ("freq" %in% names(df)) {
    freq_trim <- trimws(df$freq)
    freq_num <- suppressWarnings(as.numeric(freq_trim))
    bad_freq <- !is.na(freq_trim) & nzchar(freq_trim) & is.na(freq_num)
    if (any(bad_freq)) {
      warning(
        sprintf("Could not parse %d non-numeric `freq` value(s); set to NA.", sum(bad_freq)),
        call. = FALSE
      )
    }
    df$freq <- freq_num
  }

  for (col in intersect(c("call", "band", "mode"), names(df))) {
    df[[col]] <- toupper(trimws(df[[col]]))
  }

  if (all(c("qso_date", "time_on") %in% names(df))) {
    df$qso_datetime <- .parse_qso_datetime(df$qso_date, df$time_on)
  }

  df <- .as_tidy(df)
  attr(df, "adif_header") <- header_fields
  df
}

.parse_qso_datetime <- function(qso_date, time_on) {
  d <- trimws(qso_date)
  t <- trimws(time_on)

  is_hhmm <- !is.na(t) & grepl("^[0-9]{4}$", t)
  t[is_hhmm] <- paste0(t[is_hhmm], "00")

  out <- as.POSIXct(rep(NA_real_, length(d)), origin = "1970-01-01", tz = "UTC")
  ok <- !is.na(d) & !is.na(t) &
    grepl("^[0-9]{8}$", d) & grepl("^[0-9]{6}$", t)

  if (any(ok)) {
    out[ok] <- as.POSIXct(
      paste0(d[ok], t[ok]),
      format = "%Y%m%d%H%M%S",
      tz = "UTC"
    )
  }

  out
}

#' Load the bundled sample ADIF log
#'
#' Reads the fictitious 25-QSO sample log shipped with the package. Useful for
#' examples, tests, and trying the tidy workflow without a personal log file.
#'
#' @return A tibble as returned by [read_adif()].
#'
#' @export
#'
#' @examples
#' sample_log()
sample_log <- function() {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  if (!nzchar(path) || !file.exists(path)) {
    stop("Bundled sample ADIF log is missing.", call. = FALSE)
  }
  read_adif(path)
}
