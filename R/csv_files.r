# Reading and writing the CSV files that the stages exchange. The Stata, Python,
# and Julia packages read and write the same files.

#' @keywords internal
#' Reads a CSV file with every value as text, so that names such as "01" or
#' "1.50" and dates such as "01021990" stay as they are. Empty values, `NA`, and
#' the `missing` of Julia become `NA`, except in the column `silo_name`. Empty
#' rows and columns without a name, which spreadsheet programs can add, are left
#' out.
.read_csv <- function(path) {
  if (!file.exists(path)) {
    stop(paste("The file", path, "could not be found."))
  }
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(lines) == 0) {
    stop(paste("The file", path, "is empty."))
  }
  if (!all(validUTF8(lines))) {
    stop(paste("The file", path, "is not saved as UTF-8, so its accents cannot",
               "be read. In Excel, save it as \"CSV UTF-8\"."))
  }
  lines[1] <- sub("^\ufeff", "", lines[1])
  if (grepl(";", lines[1]) && !grepl(",", lines[1])) {
    stop(paste("The file", path, "has semicolons between the values instead",
               "of commas. Save it as a CSV file with commas."))
  }
  df <- read.csv(text = lines, encoding = "UTF-8", colClasses = "character",
                 na.strings = character(), strip.white = TRUE,
                 check.names = FALSE)
  names(df) <- trimws(names(df))
  df <- df[names(df) != ""]
  df[] <- lapply(df, function(column) enc2utf8(trimws(column)))
  empty <- rowSums(df != "") == 0
  df <- df[!empty, , drop = FALSE]
  rownames(df) <- NULL
  for (column in setdiff(names(df), "silo_name")) {
    df[[column]][df[[column]] %in% c("", "NA", "NaN", "missing")] <- NA
  }
  return(df)
}

#' @keywords internal
#' Writes a CSV file. Only names and values with a comma, a quote, or a line
#' break are in quotes, as in the files of the other packages.
.write_csv <- function(df, path) {
  quote <- function(text) {
    special <- grepl("[\",\r\n]", text)
    text[special] <- paste0("\"", gsub("\"", "\"\"", text[special]), "\"")
    return(text)
  }
  for (column in names(df)) {
    if (is.character(df[[column]]) || is.factor(df[[column]])) {
      df[[column]] <- quote(as.character(df[[column]]))
    }
  }
  names(df) <- quote(names(df))
  write.csv(df, path, row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8")
}

#' @keywords internal
#' Converts columns of text to numbers
.as_numbers <- function(df, columns) {
  for (column in intersect(columns, names(df))) {
    text <- df[[column]]
    df[[column]] <- suppressWarnings(as.numeric(text))
    wrong <- text[is.na(df[[column]]) & !is.na(text)]
    if (length(wrong) > 0) {
      stop(paste0("The column ", column, " has a value that is not a number: ",
                  wrong[1]))
    }
  }
  return(df)
}

#' @keywords internal
#' Stops if a file does not have the columns that it needs
.check_columns <- function(df, columns, path, kind) {
  absent <- setdiff(columns, names(df))
  if (length(absent) > 0) {
    stop(paste0(path, " is not a ", kind, " CSV file: it has no column ",
                paste(absent, collapse = ", "), "."))
  }
}

#' @keywords internal
#' Stops if a silo is in more than one of the files that are combined, such as a
#' file and a second download of it
.check_repeated_silos <- function(data_frames, files) {
  silos <- lapply(data_frames, function(df) unique(df$silo_name))
  file <- rep(basename(files), lengths(silos))
  silos <- unlist(silos)
  repeated <- silos[duplicated(silos)]
  if (length(repeated) > 0) {
    stop(paste0("The silo ", repeated[1], " is in more than one CSV file: ",
                paste(file[silos == repeated[1]], collapse = ", "),
                ". Keep only one of them in the folder."))
  }
}
