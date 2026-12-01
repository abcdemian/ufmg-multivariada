# Download Credit Card Dataset from Kaggle (no account required)
library(here)


here::i_am("R/00_download_data.R")

raw_dir <- here("data", "raw")
csv_path <- file.path(raw_dir, "CC GENERAL.csv")
zip_path <- file.path(raw_dir, "ccdata.zip")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(csv_path)) {
  message("Downloading ccdata from Kaggle...")

  download.file(
    url = "https://www.kaggle.com/api/v1/datasets/download/arjunbhasin2013/ccdata",
    destfile = zip_path,
    mode = "wb"
  )

  unzip(zip_path, exdir = raw_dir)
  unlink(zip_path)

  message("Saved dataset to: ", csv_path)
} else {
  message("Dataset already exists at: ", csv_path)
}
