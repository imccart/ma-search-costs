# ------------------------------------------------------------------
# Title:        Read SAS
# Description:  Read a table from the project SAS library
# Author:       Ian McCarthy
# Date Created: 11/2/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

clean_sas <- function(dt) {
  dt <- as.data.table(zap_labels(zap_formats(dt)))
  for (v in names(dt)[vapply(dt, is.character, logical(1))]) {
    dt[, (v) := type.convert(na_if(trimws(get(v)), ""), as.is = TRUE)]
  }
  dt
}

read_sas_table <- function(name, select = NULL, keep_ids = NULL, chunk = 2e6) {
  path <- paste0("/sas/vrdc/data/dua/dua_027710/files/Users/imc969/libs/", tolower(name), ".sas7bdat")
  if (is.null(keep_ids)) return(clean_sas(read_sas(path, col_select = if (is.null(select)) everything() else all_of(select))))

  # Read in chunks and keep only the listed beneficiaries
  pieces <- list()
  start <- 0
  repeat {
    piece <- read_sas(path, col_select = if (is.null(select)) everything() else all_of(select),
                      skip = start, n_max = chunk)
    if (nrow(piece) == 0) break
    piece <- clean_sas(piece)
    pieces[[length(pieces) + 1L]] <- piece[BENE_ID %in% keep_ids]
    start <- start + chunk
    cat(sprintf("%s: %.0f rows read\n", name, start))
    flush.console()
  }
  rbindlist(pieces)
}
