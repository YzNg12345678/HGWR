# Generic NOMIS file readers, adapted from paper1_burglary_mixeduse_london's
# scripts/build_census_terms.R (read_nomis_block), which verified this format
# empirically against these same export files. Reused here rather than
# reinvented, since the parsing logic -- not the derived output -- is what
# transfers cleanly across a ward-vintage/geography-scope change.

suppressMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

# Flat (non-stacked) NOMIS ward export: title line, 4-5 metadata lines, blank,
# header row, data rows, optional trailing disclosure-control footnote.
# `skip` is the exact number of lines before the header row.
read_nomis_flat <- function(path, skip) {
  read_csv(path, skip = skip, show_col_types = FALSE, progress = FALSE) |>
    rename(ward_code = mnemonic) |>
    filter(str_starts(ward_code, "E05") | ward_code == "E09000001")
}

# Stacked cross-tab: the full header block repeats once per category of the
# file's blocking dimension (e.g. RM140 stacks once per tenure category).
read_nomis_block <- function(path, dimension_value) {
  lines <- read_lines(path)
  title <- lines[2]
  starts <- which(lines == title)
  dim_lines <- lines[starts + 5]
  dim_values <- str_match(dim_lines, ",\"([^\"]*)\"$")[, 2]
  target_idx <- which(dim_values == dimension_value)
  if (length(target_idx) != 1) {
    stop("read_nomis_block(", path, "): expected exactly 1 match for '",
         dimension_value, "', found ", length(target_idx),
         ". Available: ", paste(dim_values, collapse = " | "))
  }
  s <- starts[target_idx]
  header_line <- lines[s + 7]
  data_start <- s + 9
  next_start <- if (target_idx < length(starts)) starts[target_idx + 1] else length(lines) + 1
  data_end <- min(next_start - 2, length(lines))
  data_lines <- lines[data_start:data_end]
  data_lines <- data_lines[nzchar(data_lines) & !str_starts(data_lines, fixed("\"\","))]
  read_csv(paste(c(header_line, data_lines), collapse = "\n"), show_col_types = FALSE, progress = FALSE) |>
    rename(ward_code = mnemonic) |>
    filter(str_starts(ward_code, "E05") | ward_code == "E09000001")
}
