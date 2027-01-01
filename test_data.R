# Generate 50 student data based on the given data model specifications
# Run once, then use "Load CSV" in main.R.

set.seed(123)
n <- 50

first_names <- c("Juan", "Maria", "Jose", "Ana", "Miguel", "Sofia", "Carlo", "Bea",
                 "Paolo", "Isabel", "Rafael", "Lea", "Marco", "Nina", "Luis")

last_names  <- c("Santos", "Reyes", "Cruz", "Bautista", "Garcia", "Mendoza",
                 "Torres", "Flores", "Ramos", "Aquino", "Dela Cruz", "Villanueva")

programs   <- sample(c("BSIT", "BSCS", "BSIS"), n, replace = TRUE)
attendance <- round(runif(n, 55, 100), 1)

# grades loosely depend on attendance so the scatter plot shows a trend
midterm    <- round(pmin(100, pmax(40, 38 + attendance * 0.48 + rnorm(n, 0, 7))), 2)
final_exam <- round(pmin(100, pmax(40, 38 + attendance * 0.48 + rnorm(n, 0, 7))), 2)
final_avg  <- round(midterm * 0.40 + final_exam * 0.60, 2)

test_data <- data.frame(
  StudentId = as.integer(2026000 + 1:n),
  FullName = paste(sample(first_names, n, replace = TRUE),
                   sample(last_names, n, replace = TRUE)),
  Program = programs,
  YearLevel = sample(1:4, n, replace = TRUE),
  MidtermGrade = midterm,
  FinalExamGrade = final_exam,
  AttendanceRate = attendance,
  FinalAverage = final_avg,
  Remarks = ifelse(final_avg >= 75, "Passed", "Failed"),
  DateRecorded = Sys.Date(),
  stringsAsFactors = FALSE
)

if (!dir.exists("data")) dir.create("data")
write.csv(test_data, "data/student_records.csv", row.names = FALSE)
cat("Created", nrow(test_data), "test records.\n")
