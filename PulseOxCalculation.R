library(readr)
library(dplyr)
library(lubridate)

folder1 <- "D:/ACE_reanalysis/pulseOx1"
csv_folder2 <- "D:/ACE_reanalysis/pulseOx2"
csv_files1 <- list.files(csv_folder1, pattern = "(?i)pulseox.*\\.csv$", full.names = TRUE)
asc_files <- list.files(folder1, pattern = "(?i)pulseox.*\\.asc$", full.names = TRUE)
csv_files2 <- list.files(csv_folder2, pattern = "(?i)pulseox.*\\.csv$", full.names = TRUE)
excel <- c(csv_files1, csv_files2)

pulseox_raw <- do.call(rbind, lapply(excel, function(file) {
  read.csv(file, as.is = TRUE, skip = 17, header = FALSE)
}))

names(pulseox_raw) <- c("subject_id", "year", "month", "day", "hour", "minute", "second", "pulse", "spo2")

pulseox_raw <- pulseox_raw %>%
  mutate(
    timestamp = make_datetime(year, month, day, hour, minute, second)
  )

subject_list <- split(pulseox_raw, pulseox_raw$subject_id)
summarize_chunks <- function(df) {
  n <- nrow(df)
  chunk_indices <- split(seq_len(n), ceiling(seq_len(n) / 15))
  
  do.call(rbind, lapply(chunk_indices, function(idx) {
    chunk <- df[idx, ]
    data.frame(
      subject_id = chunk$subject_id[1],
      start_time = chunk$timestamp[1],
      mean_pulse = mean(chunk$pulse, na.rm = TRUE)
    )
  }))
}

pulseox_summary <- do.call(rbind, lapply(subject_list, summarize_chunks))

View(pulseox_summary)

