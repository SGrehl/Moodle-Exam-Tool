library(readr)
library(tidyverse)
library(readxl)
library(openxlsx)

#====================================================
# USER INPUT
#====================================================

# Enter the file names or full paths below.
# The results (.csv) file can be found in the "report" folder.
# The exam (.xlsx) files can be found in the "listen" folder.

results_file_path <- "reports/<<exam-name>>_ergebnisse.csv"

first_exam_path  <- "listen/<<first-exam>>.xlsx"
repeat_exam_path <- "listen/<<repetition-exam>>.xlsx"

#====================================================
# Read files
#====================================================

results_file <- read_csv(results_file_path)

# These are only used for matching
first_exam <- read_excel(first_exam_path, skip = 3, col_names = FALSE)
repeat_exam <- read_excel(repeat_exam_path, skip = 3, col_names = FALSE)

# lookup table
grade_lookup <- setNames(results_file[[6]], results_file[[2]])

#====================================================
# Function to update one exam workbook
#====================================================

update_exam <- function(file_path, grade_lookup){
  
  wb <- loadWorkbook(file_path)
  
  exam <- readWorkbook(
    wb,
    sheet = 1,
    startRow = 4,
    colNames = FALSE
  )
  
  ids <- exam[[2]]
  grades <- grade_lookup[as.character(ids)]
  
  redStyle <- createStyle(fgFill = "#FFC7CE")
  
  for(i in seq_along(ids)){
    
    excel_row <- i + 3
    
    # Identifier in the exam file
    id <- as.character(ids[i])
    
    # Ignore header rows or other non-student rows
    if(id == "Matrikelnummer" || is.na(id) || id == "") {
      next
    }
    
    if(is.na(grades[i])){
      
      # No match found -> highlight row in red
      addStyle(
        wb,
        sheet = 1,
        style = redStyle,
        rows = excel_row,
        cols = 1:ncol(exam),
        gridExpand = TRUE,
        stack = TRUE
      )
      
    } else {
      
      # Match found -> write grade
      writeData(
        wb,
        sheet = 1,
        x = grades[i],
        startCol = 5,
        startRow = excel_row,
        colNames = FALSE
      )
    }
  }
  
  #--------------------------------------------------
  # Save updated copy
  #--------------------------------------------------
  
  output_file <- sub("\\.xlsx$", "_filled.xlsx", file_path)
  
  # overwrite the original file
  saveWorkbook(
    wb, 
    output_file, 
    overwrite = TRUE)
}

#====================================================
# Process both exam files
#====================================================

update_exam(first_exam_path, grade_lookup)
update_exam(repeat_exam_path, grade_lookup)

cat("Finished! Updated files have been saved with '_filled' added to their names.\n")