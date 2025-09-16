## run_analysis.R
suppressPackageStartupMessages({ library(dplyr) })

run_analysis <- function(data_dir = "UCI HAR Dataset") {
  zip_url  <- "https://d396qusza40orc.cloudfront.net/getdata%2Fprojectfiles%2FUCI%20HAR%20Dataset.zip"
  zip_file <- "UCI_HAR_Dataset.zip"

  if (!dir.exists(data_dir)) {
    message("Dataset not found. Downloading...")
    download.file(zip_url, zip_file, mode = "wb", quiet = TRUE)
    unzip(zip_file)
    unlink(zip_file)
  }

  features   <- read.table(file.path(data_dir, "features.txt"), col.names = c("index","name"))
  activities <- read.table(file.path(data_dir, "activity_labels.txt"), col.names = c("id","activity"))
  wanted <- grepl("-(mean|std)\\(\\)", features$name)

  read_split <- function(split = c("train","test")) {
    split <- match.arg(split)
    X <- read.table(file.path(data_dir, split, paste0("X_", split, ".txt")))
    y <- read.table(file.path(data_dir, split, paste0("y_", split, ".txt")), col.names = "activity")
    sub <- read.table(file.path(data_dir, split, paste0("subject_", split, ".txt")), col.names = "subject")
    colnames(X) <- features$name
    X <- X[, wanted, drop = FALSE]
    cbind(sub, y, X)
  }

  train <- read_split("train"); test <- read_split("test")
  all_data <- bind_rows(train, test)

  all_data$activity <- factor(all_data$activity, levels = activities$id, labels = activities$activity)

  clean_names <- function(nm) {
    nm <- gsub("\\(\\)", "", nm); nm <- gsub("-", "_", nm)
    nm <- gsub("^t", "time_", nm); nm <- gsub("^f", "freq_", nm)
    nm <- gsub("BodyBody", "Body", nm); nm <- gsub("Mag", "Magnitude", nm)
    nm
  }
  names(all_data) <- clean_names(names(all_data))

  tidy_summary <- all_data %>%
    group_by(subject, activity) %>%
    summarise(across(where(is.numeric), mean), .groups = "drop") %>%
    arrange(subject, activity)

  write.table(tidy_summary, file = "tidy.txt", row.names = FALSE)
  write.table(tidy_summary, file = "tidy_data.txt", row.names = FALSE)
  message("Done. Files written: tidy.txt, tidy_data.txt")
  invisible(tidy_summary)
}

if (sys.nframe() == 0) run_analysis()
