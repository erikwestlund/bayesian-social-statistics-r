# Format the project's R code with Air, including the R chunks in .qmd files.
#
#   Rscript tools/format.R          rewrite files in place
#   Rscript tools/format.R --check  list files that need formatting; exit 1 if any
#
# Air runs through uvx, so the only requirement is uv. air.toml sets the style.

air <- c("--from", "air-formatter==0.13.0", "air")
check <- "--check" %in% commandArgs(trailingOnly = TRUE)

run_air <- function(args, input = NULL) {
  output <- suppressWarnings(system2(
    "uvx",
    c(air, args),
    stdout = TRUE,
    stderr = TRUE,
    input = input
  ))
  status <- attr(output, "status") %||% 0
  list(output = output, status = status)
}

# Plain R files: Air reads and writes them itself
r_files <- system2("git", c("ls-files", shQuote("*.R")), stdout = TRUE)
result <- run_air(c("format", if (check) "--check", r_files))
# Air lists the files it would change as "- path"
needs_format <- sub("^\\s*- ", "", grep("^\\s*- .*\\.R$", result$output, value = TRUE))

# Quarto files: send each R chunk through Air, keeping its #| options
format_chunk <- function(lines) {
  options <- grepl("^#\\|", lines)
  body <- lines[!options]
  if (!any(nzchar(trimws(body)))) {
    return(lines)
  }
  result <- run_air(c("format", "--stdin-file-path", "chunk.R"), input = body)
  if (result$status != 0) {
    stop(paste(result$output, collapse = "\n"), call. = FALSE)
  }
  formatted <- result$output
  while (length(formatted) && !nzchar(formatted[length(formatted)])) {
    formatted <- formatted[-length(formatted)]
  }
  # Keep a blank line between the options and the code, as written
  leading <- if (any(options) && !nzchar(body[1])) "" else character()
  c(lines[options], leading, formatted)
}

format_qmd <- function(path) {
  lines <- readLines(path, warn = FALSE)
  starts <- grep("^```\\{r[ ,}]", lines)
  out <- character()
  position <- 1
  for (start in starts) {
    if (start < position) next
    end <- start + match(TRUE, grepl("^```\\s*$", lines[-(1:start)]))
    out <- c(
      out,
      lines[position:start],
      format_chunk(lines[(start + 1):(end - 1)])
    )
    position <- end
  }
  if (position <= length(lines)) {
    out <- c(out, lines[position:length(lines)])
  }
  if (identical(out, lines)) {
    return(FALSE)
  }
  if (!check) {
    writeLines(out, path)
  }
  TRUE
}

qmd_files <- system2("git", c("ls-files", shQuote("*.qmd")), stdout = TRUE)
changed_qmd <- qmd_files[vapply(qmd_files, format_qmd, logical(1))]

if (check) {
  needs_format <- c(needs_format, changed_qmd)
  if (length(needs_format)) {
    cat("Needs formatting:", needs_format, sep = "\n  ")
    cat("\nRun Rscript tools/format.R\n")
    quit(status = 1)
  }
  cat("All R code is formatted.\n")
} else {
  if (length(result$output)) cat(result$output, sep = "\n")
  if (length(changed_qmd)) cat("Formatted", changed_qmd, sep = "\n  ")
}
