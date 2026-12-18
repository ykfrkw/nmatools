# Purpose: Read uploads and explain how to recover from common input errors.
# Inputs: Shiny upload metadata, mapped columns or a reader's error message.
# Outputs: A data frame, an error list or a plain-text message.
# Depends: readr, readxl.

read_upload <- function(upload) {
  tryCatch({
    path <- upload$datapath
    if (!file.exists(path)) stop("Cannot open file")
    if (file.size(path) == 0) stop("Empty file")
    extension <- tolower(tools::file_ext(upload$name))
    if (extension == "csv") {
      data <- readr::read_csv(path, show_col_types = FALSE)
      if (nrow(readr::problems(data))) stop("Wrong format")
    } else if (extension %in% c("xlsx", "xls")) {
      data <- readxl::read_excel(path)
    } else stop("Unsupported file type")
    if (!nrow(data)) stop("Empty file")
    if (ncol(data) < 2) stop("Wrong format")
    if (!all(validUTF8(names(data))) ||
        any(vapply(data, function(column) is.character(column) && !all(validUTF8(column)),
                   logical(1)))) stop("Invalid encoding")
    names(data) <- tolower(trimws(names(data)))
    data
  }, error = function(error) list(error = conditionMessage(error)))
}

# Blank outcomes are allowed for studies included only in the systematic review.
check_numeric_columns <- function(data, mapping) {
  numeric_fields <- c("n", "event", "mean", "sd", "y", "se")
  for (column in intersect(unlist(mapping[names(mapping) %in% numeric_fields]), names(data))) {
    values <- trimws(as.character(data[[column]]))
    present <- !is.na(values) & nzchar(values)
    if (any(!is.finite(suppressWarnings(as.numeric(values[present])))))
      stop("Non-numeric values in column: ", column)
  }
}

file_error_message <- function(reason) {
  matches <- function(pattern) grepl(pattern, reason, ignore.case = TRUE)
  if (matches("^Missing columns?:")) {
    columns <- strsplit(sub("^[^:]+: *", "", reason), ", *")[[1]]
    if (length(columns) == 1) {
      return(sprintf("Column `%s` is missing. Rename the column or choose a different format.", columns))
    }
    subject <- sprintf("Columns `%s` are", paste(columns, collapse = "`, `"))
    return(paste(subject, "missing. Rename the columns or choose a different format."))
  }
  if (matches("required columns|Study ID column|column .*not found"))
    return("Required columns are missing. Choose Change to map the columns or select another format.")
  if (matches("empty|zero rows|no rows|no lines|0 bytes"))
    return("The file has no data rows. Add a header and at least one row of data.")
  if (matches("unsupported file|wrong format|invalid format|delimiter"))
    return("The file format is not recognised. Save it as a comma-separated CSV or Excel workbook.")
  if (matches("non.numeric|not numeric|must be numeric|coercion|expected a double"))
    return(paste(if (matches("^Non-numeric values in column:"))
      sprintf("Column `%s` contains non-numeric values.", sub("^[^:]+: ", "", reason)) else
      "A numeric column contains text.", "Enter numbers or leave missing values blank."))
  if (matches("encoding|UTF-8|multibyte|invalid.*string|cannot open|failed to open|unreadable|zip|libxls|binary|embedded nul"))
    return("The file could not be opened. Save a new copy as UTF-8 CSV or an unlocked Excel workbook.")
  if (matches("wide format"))
    return("No complete arms were found. Choose Change to check the format and column mapping.")
  if (matches("No study has outcome|No row has outcome"))
    return("No complete comparison was found. Check the format and map the outcome columns under Change.")
  paste0("Could not read the file: ", sub("[.]+$", "", reason),
         ". Check that it is a CSV or Excel file with one row per arm.")
}
