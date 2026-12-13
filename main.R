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

get_valid_text <- function(prompt_msg) {
  while (TRUE) {
    val <- trimws(readline(prompt = prompt_msg))
    if (nzchar(val)) {
      return(val)
    }
    cat("Input cannot be empty. Please try again.\n")
  }
}

get_valid_year <- function(prompt_msg) {
  while (TRUE) {
    raw_val <- trimws(readline(prompt = prompt_msg))
    num_val <- suppressWarnings(as.numeric(raw_val))
    if (!is.na(num_val) && num_val %% 1 == 0 && num_val >= 1 && num_val <= 5) {
      return(num_val)
    }
    cat("Invalid year level. Please enter a whole number from 1 to 5.\n")
  }
}

get_valid_grade <- function(prompt_msg) {
  while (TRUE) {
    raw_val <- trimws(readline(prompt = prompt_msg))
    num_val <- suppressWarnings(as.numeric(raw_val))
    if (!is.na(num_val) && num_val >= 0 && num_val <= 100) {
      return(num_val)
    }
    cat("Invalid input. Please enter a number between 0 and 100.\n")
  }
}

add_student <- function(records) {
  while (TRUE) {
    student_no <- get_valid_text("Enter Student No: ")
    if (!(student_no %in% records$StudentNo)) {
      break
    }
    cat("Student No already exists. Please enter a unique Student No.\n")
  }

  last_name <- get_valid_text("Enter Last Name: ")
  first_name <- get_valid_text("Enter First Name: ")
  program <- get_valid_text("Enter Program: ")
  year_level <- get_valid_year("Enter Year Level (1-5): ")
  midterm <- get_valid_grade("Enter Midterm Grade (0-100): ")
  final <- get_valid_grade("Enter Final Grade (0-100): ")
  attendance_rate <- get_valid_grade("Enter Attendance Rate (0-100): ")

  final_average <- compute_final_average(midterm, final)
  remarks <- get_remarks(final_average)

  new_row <- data.frame(
    StudentNo = student_no,
    LastName = last_name,
    FirstName = first_name,
    Program = program,
    YearLevel = year_level,
    Midterm = midterm,
    Final = final,
    FinalAverage = final_average,
    Remarks = remarks,
    AttendanceRate = attendance_rate,
    stringsAsFactors = FALSE
  )

  records <- rbind(records, new_row)
  cat("Student record added successfully!\n")
  return(records)
}

view_all_students <- function(records) {
  if (nrow(records) == 0) {
    cat("No student records found.\n")
  } else {
    print(records, row.names = FALSE)
  }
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