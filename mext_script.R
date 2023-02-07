###################################################################
# reads moodle "Antworten" and "Bewertungen" and generates        #
# individual results pdfs, an overview and a csv                    #
#                                                                 #
# Antworten-file needs columns "Frage", Antwort", and             #
# "Richtige Antwort". "Antwort 1" is the Matrikelnummer           #
# --------------------------------------------------------------- #
# version 1.2                                                     #
# by Sascha Grehl (sascha.grehl@uni-leipzig.de)                   #
###################################################################

rm(list = ls())

library(rmarkdown)
library(knitr)
library(kableExtra)
library(tidyverse)

source("mext_functions.R")

exam <- list(title       = "Grundzüge der Soziologie I - WiSe 22/23", 
             title_short = "2022_23_GZI",
             author      = "Prüfungsstelle Soziologie",
             file_answers    = "Grundzüge1_VL_2223-Klausur Grundzüge der Soziologie - 31.01.2023-Antworten.csv",
             file_evaluation = "Grundzüge1_VL_2223-Klausur Grundzüge der Soziologie - 31.01.2023-Bewertungen.csv",
             folder = "reports",                                 # folder where to save the pdfs/csv
             questions_points_max = c(0,rep(1,22),0,rep(1,18)),  # first and 24th question each count 0 points, all others 1 point
             questions_without_evaluation = c(1),                # select questions without evaluation, in our case question 1 ask about the 'matrikelnummer'
             questions_special = c(24),                          # select questions with 'special' treatment (u are free to choose what this mean), normally c()
             questions_special_text = "Nicht bewertet",          # also common "Bonus"
             questions_MC = c(),                                 # if all questions are MC or if there are no MC questions let it empty 
             questions_fields = 4                                # question, right answer, answer, points (do not change!)
)

results <- load_exam_files(exam)

#### manual changes ####

#since question 24 is removed (special) from the exam, no points could be gained
results <- results %>% 
  mutate(`Punkte 24` = 0)

#### transform results, calc additional data, and add all to exam ####
exam <- add_results(exam, results) 

#### generate all files ####

# generate csv for statistics #
generate_csv(exam)

# generate overview
generate_overview(exam)

#test first exam
generate_review(exam, 1)

# generate all results pdf
generate_all_reviews(exam)