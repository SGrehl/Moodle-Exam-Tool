###################################################################
# reads moodle "Antworten" and "Bewertungen" and generates        #
# individual exams pdfs, an overview and a csv                    #
#                                                                 #
# Antworten-file needs columns "Frage", Antwort", and             #
# "Richtige Antwort". "Antwort 1" is the Matrikelnummer           #
# --------------------------------------------------------------- #
# version 1.1                                                     #
# by Sascha Grehl (sascha.grehl@uni-leipzig.de)                   #
###################################################################

# install.packages('rmarkdown')
# install.packages('tinytex')
# install.packages('knitr')
# install.packages("kableExtra")

rm(list = ls())

library(rmarkdown)
library(knitr)
library(kableExtra)
library(tidyverse)

source("moodle_evaluation_functions.R")

infos <- list(title       = "Grundzüge der Soziologie I - WiSe 22/23", 
              title_short = "2022_23_GZI",
              author      = "Prüfungsstelle Soziologie",
              file_answers    = "Grundzüge1_VL_2223-Klausur Grundzüge der Soziologie - 31.01.2023-Antworten.csv",
              file_evaluation = "Grundzüge1_VL_2223-Klausur Grundzüge der Soziologie - 31.01.2023-Bewertungen.csv",
              folder = "reports",                                 # folder where to save the pdfs/csv
              questions_points_max = c(0,rep(1,22),0,rep(1,18)),  # normally c(0,rep(1,41))
              questions_without_evaluation = c(1),                # select questions without evaluation, in our case question 1 ask about the 'matrikelnummer'
              questions_special = c(24),                          # select questions with 'special' treatment (u are free to choose what this mean), normally c()
              questions_special_text = "Nicht bewertet",          # also common "Bonus"
              questions_MC = c(),                                 # if all questions are MC or if there are no MC questions let it empty 
              questions_fields = 4                                # question, right answer, answer, points (do not change!)
)

# read cvs
answers    <- read_csv(infos$file_answers) %>% 
  rename("Gesamtpunktzahl" = 7) %>% 
  add_column(" "     = "Erläuterung", 
             "  "    = "Alles richtig", 
             "   "   = "Teilweise richtig", 
             "    "  = "Falsch", 
             .before = "Frage 1")

evaluation <- read_csv(infos$file_evaluation)  %>%
  slice(1:(n() - 1)) %>%                       # drop mean
  mutate_all(~ ifelse(. == "-", 0, .)) %>%     # replace "-" (NA) with 0 points # TO BE REPLACED BY mutate(across(everything(), ....))
  mutate(across(starts_with("F"), as.numeric)) # change all points to numeric

# rename points
for(.i in 1:length(infos$questions_points_max)) {
  evaluation <- evaluation %>% 
    rename( !!paste0("Punkte ",.i) := 7+.i)
}

# add points
answers <- full_join(answers, 
                     evaluation %>% 
                       select(Nachname, Vorname,`Begonnen am`, starts_with("Punkte")))

# relocate point columns
for(.i in 1:length(infos$questions_points_max)) {
  answers <- answers %>% relocate(paste0("Punkte ",.i), .after = paste0("Richtige Antwort ",.i))
}

#### manual changes ####

answers <- answers %>% 
  mutate(`Punkte 24` = 0)


# recalculate points
infos <- infos %>% add_exams(answers) 

# define designelements 

# Create design, select "special" questions and questions "without" evaluation
designs <- rbind(data.frame(row.names = "without"  , color = "white" , rows= I(list(c()))                                        ), 
                 data.frame(row.names = "correct"  , color = "lime"  , rows= I(list(c(which(colnames(infos$exams) == "  "))))    ),
                 data.frame(row.names = "partially", color = "yellow", rows= I(list(c(which(colnames(infos$exams) == "   "))))   ),
                 data.frame(row.names = "wrong"    , color = "pink"  , rows= I(list(c(which(colnames(infos$exams) == "    "))))  ),
                 data.frame(row.names = "special"  , color = "cyan"  , rows= I(list(c(which(colnames(infos$exams) == "     ")))) )) 

#### generate csv for statistics ####

write.csv( infos$exams %>% 
             select(Nachname, Vorname, `Antwort 1`, Gesamtpunktzahl, Note, starts_with("Punkte ")) %>% 
             rename(Matrikelnummer = `Antwort 1`),
           paste0(infos$folder, gsub("[:/*?\"<>|.]", "", infos$title_short),"_ergebnisse.csv"))

#### generate all exams pdf ####
generate_all_exams(infos,designs)

generate_overview(infos)

#test first exam
#generate_exam(infos, designs, 1)