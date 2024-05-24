# Moodle Exam Tool

Moodle Exam Tool is a utility designed to process Moodle exam data, generating individual PDF results, an overview, and a CSV file. This tool works with the German version of Moodle and reads Moodle "Antworten" (answers) and "Bewertungen" (evaluations) files from a Moodle-Test and performs several operations to compile and present the exam results.

## Features

* Reads Moodle *Antworten* and *Bewertungen* files.
* Generates individual PDF results for each student.
* Creates an overview of the exam results.
* Produces a CSV file for statistical analysis.
* Handles questions with special conditions and manual adjustments.

## Requirements

* R (version 3.6.0 or higher)
* R packages: rmarkdown, knitr, kableExtra, tidyverse

## Installation

1. Clone the repository:
```
git clone https://github.com/SGrehl/moodle-exam-tool.git
cd moodle-exam-tool
```
2. Install the required R packages:
```
install.packages(c("rmarkdown", "knitr", "kableExtra", "tidyverse"))
```
## Usage

Prepare your exam configuration in the main script. Update the following parameters as needed:

* title: The title of the exam.
* title_short: A short version of the title.
* author: The author or institution.
* file_answers: The path to the Antworten CSV file.
* file_evaluation: The path to the Bewertungen CSV file.
* folder: The folder where the PDFs and CSV will be saved.
* questions_points_max: Maximum points for each question.
* questions_without_evaluation: Questions that do not require evaluation.
* questions_special: Questions with special treatment.
* questions_special_text: Text to describe special questions.
* questions_MC: Multiple choice questions (if any). If no MC questions are included set it 'c()'
* questions_fields: Number of fields in the questions data.

### Example Configuration
```
exam <- list(
  title       = "Klausur nur mit MC-Fragen - SoSe 23", 
  title_short = "2023_Klausur1",
  author      = "Prüfungsstelle XYZ",
  file_answers    = "ExampleDataSet-1-Antworten.csv",
  file_evaluation = "ExampleDataSet-1-Bewertungen.csv",
  folder = "reports",
  questions_points_max = c(0,rep(1,22),0,rep(1,18)),
  questions_without_evaluation = c(1),
  questions_special = c(24),
  questions_special_text = "Nicht bewertet",
  questions_MC = c(),
  questions_fields = 4
)
```
### Run the main script

```
source("mext_example.R")
```

## Functions

### load_exam_files(exam)   

Loads and prepares the exam data from the Antworten and Bewertungen files.

### add_results(exam, results)

Transforms the results, calculates additional data, and updates the exam list.

### generate_csv(exam)

Generates a CSV file for statistical analysis.

### generate_overview(exam)

Creates an overview of the exam results.

### generate_review(exam, student_id)

Generates a review PDF for a specific student.

### generate_all_reviews(exam)

Generates PDF results for all students.

## Manual Adjustments

Somtimes some manual adjustments might be needed. For example, if question 24 is removed from the exam, ensure that no points are awarded for that question:

```
results <- results %>% 
  mutate(`Punkte 24` = 0)
```
# Contributing

If you have any suggestions or improvements, please feel free to submit a pull request or open an issue.

# License

This project is licensed under the GPL-3.0 license - see the LICENSE file for details.

# Author

Sascha Grehl - sascha.grehl@uni-leipzig.de
