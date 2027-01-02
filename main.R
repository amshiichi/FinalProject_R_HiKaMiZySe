library(dplyr)
library(ggplot2)

# Student Performance and Academic Analytics System

if (!dir.exists("data")) {
  dir.create("data")
}

if (!dir.exists("plots")) {
  dir.create("plots")
}


csv_file <- "data/student_records.csv"
passing_grade <- 75
midterm_weight <- 0.40
final_weight <- 0.60
first_student_id <- 2026001L

required_cols <- c(
  "StudentId", "FullName", "Program", "YearLevel",
  "MidtermGrade", "FinalExamGrade", "AttendanceRate",
  "FinalAverage", "Remarks", "DateRecorded"
)


# Data Model Specifications

create_empty_records <- function() {
  data.frame(
    StudentId = integer(0),
    FullName = character(0),
    Program = character(0),
    YearLevel = integer(0),
    MidtermGrade = numeric(0),
    FinalExamGrade = numeric(0),
    AttendanceRate = numeric(0),
    FinalAverage = numeric(0),
    Remarks = character(0),
    DateRecorded = as.Date(character(0)),
    stringsAsFactors = FALSE
  )
}


student_records <- create_empty_records()


# R Functions
compute_final_average <- function(midterm, final) {
  round((midterm * midterm_weight)  + (final * final_weight), 2)
}

get_remarks <- function(final_average) {
  if (final_average >= passing_grade) {
    return("Passed")
  } else {
    return("Failed")
  }
}

next_student_id <- function(records) {
  if (nrow(records) == 0) {
    return(first_student_id)
  }
  as.integer(max(records$StudentId) + 1L)
}


# CSV Persistence

save_to_csv <- function(records) {
  if (!dir.exists("data")) {
    dir.create("data")
  }
  write.csv(records, csv_file, row.names = FALSE)
  cat("Saved", nrow(records), "record(s) to", csv_file, "\n")
}

load_from_csv <- function(student_records) {
  if (!file.exists(csv_file)) {
    cat("No saved CSV file found at", csv_file, "- records unchanged.\n")
    return(current_records)
  }
  
  records <- read.csv(csv_file, stringsAsFactors = FALSE)
  
  
  # Convert csv text to the right types
  records <- records[, required_cols]
  records$StudentId <- as.integer(records$StudentId)
  records$YearLevel <- as.integer(records$YearLevel)
  records$MidtermGrade <- as.numeric(records$MidtermGrade)
  records$FinalExamGrade <- as.numeric(records$FinalExamGrade)
  records$AttendanceRate <- as.numeric(records$AttendanceRate)
  records$FinalAverage <- as.numeric(records$FinalAverage)
  records$DateRecorded <- as.Date(records$DateRecorded)
  
  cat("Loaded", nrow(records), "record(s) from", csv_file, "\n")
  return(records)
}


view_exported_csv <- function() {
  if (file.exists(csv_file)) {
    print(read.csv(csv_file, stringsAsFactors = FALSE), 
          row.names = FALSE)
  } else {
    cat("No saved CSV file found. Use 'Save CSV' first.\n")
  }
}


# Input Validation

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
    if (!is.na(num_val) && num_val %% 1 == 0 && num_val >= 1 && num_val <= 4) {
      return(as.integer(num_val))
    }
    cat("Invalid year level. Please enter a whole number from 1 to 4.\n")
  }
}

get_valid_grade <- function(prompt_msg) {
  while (TRUE) {
    raw_val <- trimws(readline(prompt = prompt_msg))
    num_val <- suppressWarnings(as.numeric(raw_val))
    if (!is.na(num_val) && num_val >= 0 && num_val <= 100) {
      return(round(num_val, 2))
    }
    cat("Invalid input. Please enter a number between 0 and 100.\n")
  }
}

get_optional_grade <- function(prompt_msg, current_value) {
  while (TRUE) {
    raw_val <- trimws(readline(prompt = prompt_msg))
    if (!nzchar(raw_val)) {
      return(current_value)
    }
    num_val <- suppressWarnings(as.numeric(raw_val))
    if (!is.na(num_val) && num_val >= 0 && num_val <= 100) {
      return(round(num_val, 2))
    }
    cat("Invalid input. Enter a number between 0 and 100, or press Enter to keep it.\n")
  }
}

find_student_index <- function(records, action_label) {
  if (nrow(records) == 0) {
    cat("No student records found.\n")
    return(NA_integer_)
  }
  
  raw_id <- trimws(readline(prompt = paste0("Enter Student ID to ", action_label, ": ")))
  student_id <- suppressWarnings(as.integer(raw_id))
  if (is.na(student_id)) {
    cat("Invalid Student ID. Please enter numbers only (e.g., 2026001).\n")
    return(NA_integer_)
  }
  idx <- which(records$StudentId == student_id)
  if (length(idx) == 0) {
    cat("No student found with Student ID ", student_id, ".\n", sep = "")
    return(NA_integer_)
  }
  idx[1]
}


# CRUD

add_student <- function(records) {
  student_id <- next_student_id(records)
  cat("Assigned Student ID:", student_id, "\n")

  full_name <- get_valid_text("Enter Full Name: ")
  program <- get_valid_text("Enter Degree Program (e.g., BSCS): ")
  year_level <- get_valid_year("Enter Year Level (1-4): ")
  midterm <- get_valid_grade("Enter Midterm Grade (0-100): ")
  final <- get_valid_grade("Enter Final Grade (0-100): ")
  attendance_rate <- get_valid_grade("Enter Attendance Rate (0-100): ")

  final_average <- compute_final_average(midterm, final)
  remarks <- get_remarks(final_average)

  new_row <- data.frame(
    StudentId = student_id,
    FullName = full_name,
    Program = program,
    YearLevel = year_level,
    MidtermGrade = midterm,
    FinalExamGrade = final,
    AttendanceRate = attendance_rate,
    FinalAverage = final_average,
    Remarks = remarks,
    DateRecorded = Sys.Date(),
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
  if (nrow(records) == 0) {
    cat("No student records found.\n")
    return(invisible(NULL))
  }

  filter_choice <- menu(c("Program", "Remarks (Passed/Failed)"),
                        title = "Search/Filter by:")

  if (filter_choice == 1) {
    keyword <- get_valid_text("Enter Program (full or partial, not case-sensitive): ")
    results <- records %>%
      dplyr::filter(grepl(tolower(keyword), tolower(Program), fixed = TRUE))
  } else if (filter_choice == 2) {
    remark_choice <- menu(c("Passed", "Failed"), title = "Show students who:")
    if (remark_choice == 0) {
      return(invisible(NULL))
    }
    wanted_remark <- c("Passed", "Failed")[remark_choice]
    results <- records %>%
      dplyr::filter(Remarks == wanted_remark)
  } else {
    return(invisible(NULL))
  }

  if (nrow(results) == 0) {
    cat("No matching records found.\n")
  } else {
    cat(nrow(results), "matching record(s):\n")
    print(results, row.names = FALSE)
  }
  invisible(results)
}

update_student <- function(records) {
  idx <- find_student_index(records, "update")
  if (is.na(idx)) {
    return(records)
  }

  cat("\nCurrent record:\n")
  print(records[idx, ], row.names = FALSE)
  cat("\nPress Enter to keep the current grade.\n")

  new_midterm <- get_optional_grade(
    paste0("New Midterm Grade (current: ", records$MidtermGrade[idx], "): "),
    records$MidtermGrade[idx])
  new_final <- get_optional_grade(
    paste0("New Final Grade (current: ", records$FinalExamGrade[idx], "): "),
    records$FinalExamGrade[idx])

  records$MidtermGrade[idx] <- new_midterm
  records$FinalExamGrade[idx] <- new_final
  records$FinalAverage[idx] <- compute_final_average(new_midterm, new_final)
  records$Remarks[idx] <- get_remarks(records$FinalAverage[idx])

  cat("\nRecord updated! FinalAverage and Remarks were recalculated:\n")
  print(records[idx, ], row.names = FALSE)
  return(records)
}

delete_student <- function(records) {
  idx <- find_student_index(records, "delete")
  if (is.na(idx)) {
    return(records)
  }

  target_id <- records$StudentId[idx]
  cat("\nRecord to delete:\n")
  print(records[idx, ], row.names = FALSE)

  confirm <- tolower(trimws(readline(prompt = "Are you sure you want to delete this record? (y/n): ")))
  if (confirm == "y" || confirm == "yes") {
    records <- records %>%
      dplyr::filter(StudentId != target_id)
    cat("Record deleted successfully.\n")
  } else {
    cat("Deletion cancelled.\n")
  }
  return(records)
}


# Statistical Summary Module

show_statistics <- function(records) {
  if (nrow(records) < 2) {
    cat("Need at least 2 records to compute statistics.\n")
    return(invisible(NULL))
  }
  
  # OVERALL Statistics on FinalAverage
  overall <- records %>%
    summarise(
      Count       = n(),
      Mean        = round(mean(FinalAverage), 2),
      Median      = round(median(FinalAverage), 2),
      SD          = round(sd(FinalAverage), 2),
      Highest     = max(FinalAverage),
      Lowest      = min(FinalAverage),
      PassingRate = round(sum(Remarks == "Passed") / n() * 100, 2)
    )
  
  cat("\n===== OVERALL STATISTICS (FinalAverage) =====\n")
  print(as.data.frame(overall), row.names = FALSE)
  
  
  # Statistics PER PROGRAM
  per_program <- records %>%
    group_by(Program) %>%
    summarise(
      Count       = n(),
      Mean        = round(mean(FinalAverage), 2),
      Median      = round(median(FinalAverage), 2),
      SD          = round(sd(FinalAverage), 2),
      Highest     = max(FinalAverage),
      Lowest      = min(FinalAverage),
      PassingRate = round(sum(Remarks == "Passed") / n() * 100, 2),
      .groups = "drop"
    )
  
  cat("\n===== PER-PROGRAM STATISTICS =====\n")
  print(as.data.frame(per_program), row.names = FALSE)
  
  invisible(list(overall = overall, per_program = per_program))
  
}


# Data Visualization

make_charts <- function(records) {
  if (nrow(records) < 3) {
    cat("Need at least 3 records to make charts.\n")
    return(invisible(NULL))
  }
  
  if (!dir.exists("plots")) {
    dir.create("plots")
  }
  
  # Plot 1 (Bar Chart): Passed vs Failed counts grouped by Program
  p1 <- ggplot(records, aes(x = Program, fill = Remarks)) +
    geom_bar(position = "dodge") +
    scale_fill_manual(values = c("Passed" = "#2E8B57", "Failed" = "#C0392B")) +
    labs(title = "Passed vs. Failed Students by Program",
         x = "Program", y = "Number of Students", fill = "Remarks") +
    theme_minimal()
  
  ggsave("plots/bar_passed_failed_by_program.png", p1, width = 7, height = 5)
  print(p1)
  
  # Plot 2 (Scatter Plot): AttendanceRate vs FinalAverage with regression trendline
  r <- round(cor(records$AttendanceRate, records$FinalAverage), 3)
  
  p2 <- ggplot(records, aes(x = AttendanceRate, y = FinalAverage)) +
    geom_point(color = "#2C6FBB", size = 2.5, alpha = 0.7) +
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "#C0392B") +
    labs(title = "Attendance Rate vs. Final Average",
         subtitle = paste("Correlation (r) =", r),
         x = "Attendance Rate (%)", y = "Final Average") +
    theme_minimal()
  
  ggsave("plots/scatter_attendance_vs_average.png", p2, width = 7, height = 5)
  print(p2)
  
  cat("Plots saved in the 'plots' folder. Correlation r =", r, "\n")
  invisible(NULL)
}

options_list <- c("Add", "View", "Search/Filter", "Update", "Delete",
                  "Statistics", "Charts", 
                  "Save CSV", "Load CSV", "View CSV",
                  "Exit")
running <- TRUE

while (running) {
  choice <- menu(options_list,
                 title = "\n===== STUDENT PERFORMANCE & ACADEMIC ANALYTICS SYSTEM =====\n
                 Please select an option from the menu:")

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
    student_records <- load_from_csv(student_records)
  } else if (choice == 10) {
    view_exported_csv()
  } else if (choice == 11) {
    running <- FALSE
    cat("\nThank you for using the Student Performance & Academic Analytics System!\n")
    cat("Exiting program...\n")
  }
}