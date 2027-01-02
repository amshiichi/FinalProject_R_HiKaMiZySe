# Student Performance & Academic Analytics System - Specific to Descriptive Statistics Module & ggplot2 Visualizations

### Required R Packages

Install the required packages by running the following commands in the RStudio Console:

```r
install.packages("dplyr")
install.packages("ggplot2")
```

Load the packages in your R environment:

```r
library(dplyr)
library(ggplot2)
```

## Installation and Setup

1. Clone or download this repository from GitHub.
2. Open the project folder in RStudio.
3. Set the project folder as your working directory.
4. Ensure that the required packages are installed.
5. Open `main.R` to access the main system.


## Description of Files

The project contains the following main files:

| File | Description |
|---|---|
| `main.R` | Main application containing the menu, CRUD operations, statistical analysis, and visualization functions. |
| `test_data.R` | Generates 50 sample student records for testing purposes. |


## Running the Application

### Option A: Using Sample Data

To test the system with 50 generated student records:

1. Open `test_data.R` in RStudio.
2. Select all and click **Source** to execute the script.
3. The script generates 50 sample student records and saves them to `data/student_records.csv`.
4. Open `main.R` and click **Source**.
5. Once the menu appears in the Console, select **Option 9 – Load CSV** to load the generated records.

### Option B: Starting with an Empty Dataset

To start with no predefined student records:

1. Open `main.R` in RStudio.
2. Click **Source**.
3. The system initializes an empty `student_records` data.frame.
4. Select **Option 1 – Add** to begin encoding student records.

**Note:** The application starts with an empty in-memory dataset whenever `main.R` is sourced. Previously saved records can be restored using the Load CSV option.

## System Navigation

The application provides the following interactive menu options:

| Option | Function | Description |
|---|---|---|
| 1 | Add | Adds a new student record with automatically generated Student ID, computed FinalAverage, and Remarks. |
| 2 | View | Displays all student records. |
| 3 | Search/Filter | Filters student records by Program or Remarks (Passed/Failed). |
| 4 | Update | Updates a student's midterm and final exam grades and automatically recalculates FinalAverage and Remarks. |
| 5 | Delete | Deletes an existing student record after confirmation. |
| 6 | Statistics | Displays overall and per-program descriptive statistical summaries. |
| 7 | Charts | Generates and saves the required data visualizations. |
| 8 | Save CSV | Saves the current student records to a local CSV file. |
| 9 | Load CSV | Loads previously saved student records from the CSV file. |
| 10 | View CSV | Displays the contents of the saved CSV file. |
| 11 | Exit | Terminates the application. |

To navigate, enter the corresponding option number in the RStudio Console.

## Descriptive Statistical Analysis

The Statistical Summary module provides overall and per-program analysis based on students' `FinalAverage`.

The following statistical measures are calculated:

- **Mean:** Average final grade.
- **Median:** Middle value of the final grades.
- **Standard Deviation:** Measures the variation in final grades.
- **Highest:** Highest recorded final average.
- **Lowest:** Lowest recorded final average.
- **Passing Rate:** Percentage of students with a passing remark.

The results are grouped into:
- Overall student performance.
- Student performance by degree program (BSIT, BSCS, and BSIS).

##  Data Visualization

The system generates two visualizations using `ggplot2`:

### Plot 1: Passed vs. Failed Students by Program

A grouped bar chart displaying the number of Passed and Failed students across different degree programs.

- X-axis: Program
- Y-axis: Number of Students
- Green bars: Passed
- Red bars: Failed

### Plot 2: Attendance Rate vs. Final Average

A scatter plot illustrating the relationship between students' attendance rates and final averages.

- X-axis: Attendance Rate (%)
- Y-axis: Final Average
- Blue points: Individual student records
- Red line: Linear regression trendline

The correlation coefficient is also displayed to indicate the strength and direction of the relationship between the two variables.

### Generated Plot Files

After selecting Option 7, both visualizations are saved in the `plots/` directory:

```text
plots/
├── bar_passed_failed_by_program.png
└── scatter_attendance_vs_average.png
```

##  Data Storage

The system uses a local CSV file to persist student records.

```text
data/
└── student_records.csv
```

- Select **Option 8 – Save CSV** to save the current records.
- Select **Option 9 – Load CSV** to restore previously saved records.
- Select **Option 10 – View CSV** to inspect the saved data.

The `data/` and `plots/` directories are created automatically when needed. Generated CSV and PNG files are excluded from Git tracking through `.gitignore`.

## Recent Updates

The following improvements and functionalities were introduced:

### Descriptive Statistical Analysis
- Implemented overall and per-program statistical summaries.

### Data Visualization
- Added a grouped bar chart for Passed and Failed student counts by program.
- Added a scatter plot comparing AttendanceRate and FinalAverage.
- Incorporated a linear regression trendline and correlation coefficient.
- Implemented automatic saving of generated visualizations as PNG files.

### Data Model Revisions
- Revised the `student_records` data.frame to comply with the required 10-column data model.
- Applied the specified R data types for each attribute.

### Testing Support
- Added `test_data.R` to generate 50 sample student records.
- Used the generated dataset to test the descriptive statistics and visualization modules.

---

**Note:** The sample records generated by `test_data.R` are synthetic data intended for testing and demonstration purposes.
