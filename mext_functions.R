# required by the "generate_excel" method
library(openxlsx)

# generates a pdf for a single case
generate_review <- function(exam, nr) {
  case   <- t(t(t(exam$results[nr,])))
  design <- get_design(exam)

  # check (in this order) whether the question: is without evaluation, is special, is completely wrong, completely correct, partially correct
  for (j in 1:length(exam$questions_points_max)) {
    if (j %in% exam$questions_without_evaluation) {
      design[["without","rows"]] = c(design[["without","rows"]], which(rownames(case) == paste0("Punkte ",j)))
    } else {
      if (j %in% exam$questions_special) {
        design[["special","rows"]] = c(design[["special","rows"]], which(rownames(case) == paste0("Punkte ",j)) )
      } else {
        if (is.na(case[paste0("Punkte ",j),1]) || case[paste0("Punkte ",j),1] == 0) {
          design[["wrong","rows"]]  = c(design[["wrong","rows"]] , which(rownames(case) == paste0("Punkte ",j)) )
        } else {
          if (case[paste0("Punkte ",j),1] == exam$questions_points_max[j]) {
            design[["correct","rows"]]   = c(design[["correct","rows"]] , which(rownames(case) == paste0("Punkte ",j)) )
          } else {
            design[["partially","rows"]]  = c(design[["partially","rows"]] , which(rownames(case) == paste0("Punkte ",j)) )
          }
        }
      }
    }    
  }
  
  # if rows of a type of design is empty 
  for(j in 1:nrow(design)) {
    if (is.null(design[[j,"rows"]])) {
      design[[j,"rows"]]  = c(0)
      design[j,"color"] = "white"
    }
  }
  
  # generate and clear names 
  output_file = paste0(gsub("[:/*?\"<>|.]", "", paste0(exam$title_short, "_", case["Nachname",1], "_", case["Antwort 1",1])), ".pdf")

  # generate the document
  rmarkdown::render(input = "mext_review.Rmd", 
                    output_format = "pdf_document",
                    output_file = output_file,
                    output_dir = exam$folder,
                    encoding="UTF-8-BOM")
}

generate_all_reviews <- function(exam) {
  for(nr in 1:nrow(exam$results)) {
    print(nr)
    generate_review(exam, nr)
  }
}

generate_overview <- function(exam) {
  
  output_file = paste0(gsub("[:/*?\"<>|.]", "", exam$title_short), "_Übersicht.pdf")
  
  if (length(exam$questions_MC) == 0) {
    
    rmarkdown::render(input = "mext_overview.Rmd", 
                      output_format = "pdf_document",
                      output_file = output_file,
                      output_dir = exam$folder,
                      encoding="UTF-8-BOM")
  } else {  
    rmarkdown::render(input = "mext_overview_mc_offen.Rmd", 
                      output_format = "pdf_document",
                      output_file = output_file,
                      output_dir = exam$folder,
                      encoding="UTF-8-BOM")
  }
}

generate_csv <- function(exam) {
  write.csv( exam$results %>% 
               select(`Antwort 1`, Vorname, Nachname, Gesamtpunktzahl, Note, starts_with("Punkte ")) %>% 
               rename(Matrikelnummer = `Antwort 1`),
             paste0(exam$folder, "/", gsub("[:/*?\"<>|.]", "", exam$title_short),"_ergebnisse.csv"))
}

generate_excel <- function(exam) {
  df <- exam$results %>% 
    select(`Antwort 1`, Vorname, Nachname, Gesamtpunktzahl, Note, starts_with("Punkte ")) %>% 
    rename(Matrikelnummer = `Antwort 1`)
  
  wb <- createWorkbook()
  addWorksheet(wb, "Ergebnisse")
  
  # Echte Excel-Tabelle mit Filter-Dropdowns
  writeDataTable(wb, "Ergebnisse", df,
                 tableStyle = "TableStyleMedium2",
                 withFilter = TRUE)
  
  # Spaltenbreiten automatisch, Kopfzeile fixieren
  setColWidths(wb, "Ergebnisse", cols = 1:ncol(df), widths = "auto")
  freezePane(wb, "Ergebnisse", firstRow = TRUE)
  
  saveWorkbook(wb,
               paste0(exam$folder, "/", gsub("[:/*?\"<>|.]", "", exam$title_short), "_ergebnisse.xlsx"),
               overwrite = TRUE)
}

get_design <- function(exam) {
  # Create design, select "special" questions and questions "without" evaluation
  designs <- rbind(data.frame(row.names = "without"  , color = "white" , rows= I(list(c()))                                        ), 
                   data.frame(row.names = "correct"  , color = "lime"  , rows= I(list(c(which(colnames(exam$results) == "  "))))    ),
                   data.frame(row.names = "partially", color = "yellow", rows= I(list(c(which(colnames(exam$results) == "   "))))   ),
                   data.frame(row.names = "wrong"    , color = "pink"  , rows= I(list(c(which(colnames(exam$results) == "    "))))  ),
                   data.frame(row.names = "special"  , color = "cyan"  , rows= I(list(c(which(colnames(exam$results) == "     ")))) )) 
  return(designs)
}

get_grade <- function(points, grading_scale) {
  grade = c(rep(5,length(points)))
  for(i in 10:1){
    grade[points >= grading_scale$scale[i,2+grading_scale$hartefall]] = grading_scale$scale[i,1]
  }
  return(grade)
}  

get_grading_scale <- function(exam, select.MC = TRUE) {
  
  # select questions
  if (length(exam$questions_MC)==0) {
    selection = c(rep(TRUE,length(exam$questions_points_max)))
  } else {
    selection = c(rep(!select.MC,length(exam$questions_points_max)))
    selection[exam$questions_MC] = select.MC
  }
  
  # maximal points
  mp = sum(exam$questions_points_max[selection])
  # passing_threshold_normal
  tn = mp / 2 
  # passing_threshold_hartefall
  th = sum(exam$results$Gesamtpunktzahl)/nrow(exam$results) *(1-0.22) 
  # grading_scale according to 'Prüfungsordnung'
  scale = data.frame(grade = c(1.0, 1.3, 1.7, 2.0, 2.3, 2.7, 3.0, 3.3, 3.7, 4.0, 5.0),
                     points_normal    = c(tn+tn*(20/24), tn+tn*(18/24), tn+tn*(16/24), tn+tn*(14/24), tn+tn*(12/24), tn+tn*(10/24), tn+tn*(8/24), tn+tn*(6/24), tn+tn*(3/24), tn, 0),
                     points_hartefall = c(th+(mp-th)*(20/24), th+(mp-th)*(18/24), th+(mp-th)*(16/24), th+(mp-th)*(14/24), th+(mp-th)*(12/24), th+(mp-th)*(10/24), th+(mp-th)*(8/24), th+(mp-th)*(6/24), th+(mp-th)*(3/24), th, 0))
  if (th < tn) hartefall = TRUE else hartefall = FALSE
  
  grading_scale <- list(scale = scale, mp = mp, hartefall = hartefall)
  
  return(grading_scale)
}

add_results <- function(exam, results) {
  #update sum of points
  exam$results <- results %>% 
    mutate( Gesamtpunktzahl = rowSums(across(starts_with("Punkte")), na.rm = T) ) %>% 
    add_column("Note" = NA, .after  = "Gesamtpunktzahl")

  if (length(exam$questions_MC) == 0) {
    exam$grading_scale = get_grading_scale(exam)
    exam$results <- exam$results %>% 
      mutate(Note = get_grade(Gesamtpunktzahl, exam$grading_scale))
  } else {
    exam$grading_scaleMC = get_grading_scale(exam, select.MC = TRUE)
    exam$grading_scaleOF = get_grading_scale(exam, select.MC = FALSE)
    
    selection = c(rep(FALSE,length(exam$questions_points_max)))
    selection[exam$questions_MC] = TRUE
    
    exam$results <- exam$results %>% 
      add_column(`Punktzahl MC`    = NA, 
                 `Note MC`         = NA,
                 `Punktzahl offen` = NA,
                 `Note offen`      = NA,
                 .before = "Gesamtpunktzahl") %>% 
      mutate(`Punktzahl MC`    =  select(., ends_with(c(paste0("Punkte ",c(1:length(exam$questions_points_max))[ selection])))) %>% rowSums(),
             `Punktzahl offen` =  select(., ends_with(c(paste0("Punkte ",c(1:length(exam$questions_points_max))[!selection])))) %>% rowSums()) %>% 
      mutate(`Note MC`    = get_grade(`Punktzahl MC`   , exam$grading_scaleMC),
             `Note offen` = get_grade(`Punktzahl offen`, exam$grading_scaleOF)) %>% 
      mutate( Note = if_else(`Note MC` + `Note offen` > 8, 
                             5.0, # if the average grade is greater than 4.0 it results in a straight 5.0 
                             floor((`Note MC` + `Note offen`) * 5) / 10)) %>%
      mutate( `Punktzahl MC`    = paste0(`Punktzahl MC`   ," von ", exam$grading_scaleMC$mp),
              `Punktzahl offen` = paste0(`Punktzahl offen`," von ", exam$grading_scaleMC$mp),)
  }
  
  exam$results <- exam$results %>% 
    mutate( Gesamtpunktzahl = paste0(Gesamtpunktzahl," von ", sum(exam$questions_points_max)))
 
  # add special field if necessary
  if (length(exam$questions_special) > 0) {
    exam$results    <- exam$results %>% 
    add_column("     " = exam$questions_special_text, 
               .before = "Frage 1")
  }  
  
  # add lines 
  exam$lines <- c(which(colnames(exam$results) == "Note"),which(colnames(exam$results) == "Note")+1, which(colnames(exam$results) == "Frage 1")-1+(0:length(exam$questions_points_max))*exam$questions_fields)
 

  return(exam)
}

load_exam_files <- function(exam) {
  
  # read cvs
  answers    <- read_csv(exam$file_answers) 
  
  column_number <- grep("^Bewertung", names(answers))
  
  answers    <- answers %>% 
    rename("Gesamtpunktzahl" = column_number) %>% 
    add_column(" "     = "Erläuterung", 
               "  "    = "Alles richtig", 
               "   "   = "Teilweise richtig", 
               "    "  = "Falsch", 
               .before = "Frage 1")
  
  evaluation <- read_csv(exam$file_evaluation)  %>%
    slice(1:(n() - 1)) %>%                       # drop mean
    mutate_all(~ ifelse(. == "-", 0, .)) %>%     # replace "-" (NA) with 0 points # TO BE REPLACED BY mutate(across(everything(), ....))
    mutate(across(starts_with("F"), as.numeric)) # change all points to numeric
  
  column_number <- grep("^Bewertung", names(evaluation))
  
  # rename points
  for(.i in 1:length(exam$questions_points_max)) {
    evaluation <- evaluation %>% 
      rename( !!paste0("Punkte ",.i) := column_number+.i)
  }
  
  # add points
  answers <- full_join(answers, 
                       evaluation %>% 
                         select(Nachname, Vorname,`Begonnen`, starts_with("Punkte")))
  
  # relocate point columns
  for(.i in 1:length(exam$questions_points_max)) {
    answers <- answers %>% relocate(paste0("Punkte ",.i), .after = paste0("Richtige Antwort ",.i))
  }
  
  return(answers)
}
