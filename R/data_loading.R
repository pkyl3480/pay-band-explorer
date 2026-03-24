# Data Loading — CSV/XLSX loader

load_data <- function(path) {
  ext <- tolower(tools::file_ext(path))
  df <- switch(ext,
    csv  = read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    xlsx = as.data.frame(readxl::read_xlsx(path)),
    xls  = readxl::read_xls(path),
    stop("Unsupported file type: ", ext)
  )
  df
}
