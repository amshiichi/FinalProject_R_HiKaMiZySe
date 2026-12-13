library(dplyr)
library(ggplot2)

if (!dir.exists("data")) {
  dir.create("data")
}
if (!dir.exists("plots")) {
  dir.create("plots")
}

csv_file <- "data/student_records.csv"
passing_grade <- 75

create_empty_records <- function() {
  data.frame(
    StudentNo = character(0),
    LastName = character(0),
    FirstName = character(0),
    Program = character(0),
    YearLevel = numeric(0),
    Midterm = numeric(0),
    Final = numeric(0),
    FinalAverage = numeric(0),
    Remarks = character(0),
    AttendanceRate = numeric(0),
    stringsAsFactors = FALSE
  )
}

student_records <- create_empty_records()

compute_final_average <- function(midterm, final) {
  round((midterm + final) / 2, 2)
}

get_remarks <- function(final_average) {
  if (final_average >= passing_grade) {
    return("Passed")
  } else {
    return("Failed")
  }
}

save_to_csv <- function(records) {
  write.csv(records, csv_file, row.names = FALSE)
}

load_from_csv <- function() {
  if (file.exists(csv_file)) {
    return(read.csv(csv_file, stringsAsFactors = FALSE))
  } else {
    return(create_empty_records())
  }
}

view_exported_csv <- function() {
  if (file.exists(csv_file)) {
    print(read.csv(csv_file, stringsAsFactors = FALSE))
  }
}

add_student <- function(records) {
  # put your codes or parts here or ewan, basta dito
  return(records)
}

view_all_students <- function(records) {
  # put your codes or parts here or ewan, basta dito
}

search_filter_students <- function(records) {
  # put your codes or parts here or ewan, basta dito
}

update_student <- function(records) {
  # put your codes or parts here or ewan, basta dito
  return(records)
}

delete_student <- function(records) {
  # put your codes or parts here or ewan, basta dito
  return(records)
}

show_statistics <- function(records) {
  # put your codes or parts here or ewan, basta dito
}

make_charts <- function(records) {
  # put your codes or parts here or ewan, basta dito
}

options_list <- c("Add", "View", "Search/Filter", "Update", "Delete",
                  "Statistics", "Charts", "Save CSV", "Load CSV", "View CSV")
running <- TRUE

while (running) {
  choice <- menu(options_list)

  if (choice == 1) {
    student_records <- add_student(student_records)
  } else if (choice == 2) {
    view_all_students(student_records)
  } else if (choice == 3) {
    search_filter_students(student_records)
  } else if (choice == 4) {
    student_records <- update_student(student_records)
  } else if (choice == 5) {
    student_records <- delete_student(student_records)
  } else if (choice == 6) {
    show_statistics(student_records)
  } else if (choice == 7) {
    make_charts(student_records)
  } else if (choice == 8) {
    save_to_csv(student_records)
  } else if (choice == 9) {
    student_records <- load_from_csv()
  } else if (choice == 10) {
    view_exported_csv()
  } else {
    running <- FALSE
  }
}
