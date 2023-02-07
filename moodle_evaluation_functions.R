# generates a pdf for a single exam
generate_exam <- function(infos, designs, nr) {
  exam   <- t(t(t(infos$exams[nr,])))
  design <- designs

  # check (in this order) whether the question: is without evaluation, is special, is completely wrong, completely correct, partially correct
  for (j in 1:length(infos$questions_points_max)) {
    if (j %in% infos$questions_without_evaluation) {
      design[["without","rows"]] = c(design[["without","rows"]], which(rownames(exam) == paste0("Punkte ",j)))
    } else {
      if (j %in% infos$questions_special) {
        design[["special","rows"]] = c(design[["special","rows"]], which(rownames(exam) == paste0("Punkte ",j)) )
      } else {
        if (is.na(exam[paste0("Punkte ",j),1]) || exam[paste0("Punkte ",j),1] == 0) {
          design[["wrong","rows"]]  = c(design[["wrong","rows"]] , which(rownames(exam) == paste0("Punkte ",j)) )
        } else {
          if (exam[paste0("Punkte ",j),1] == infos$questions_points_max[j]) {
            design[["correct","rows"]]   = c(design[["correct","rows"]] , which(rownames(exam) == paste0("Punkte ",j)) )
          } else {
            design[["partially","rows"]]  = c(design[["partially","rows"]] , which(rownames(exam) == paste0("Punkte ",j)) )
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
  output_file = paste0(gsub("[:/*?\"<>|.]", "", paste0(infos$title_short, "_", exam["Nachname",1], "_", exam["Antwort 1",1])), ".pdf")

  # generate the document
  rmarkdown::render(input = "moodle_evaluation_exam.Rmd", 
                    output_format = "pdf_document",
                    output_file = output_file,
                    output_dir = infos$folder,
                    encoding="UTF-8-BOM")
}

generate_all_exams <- function(infos, designs) {
  for(nr in 1:nrow(infos$exams)) {
    print(nr)
    generate_exam(infos, designs, nr)
  }
}

get_grade <- function(points, grading_scale) {
  grade = c(rep(5,length(points)))
  for(i in 10:1){
    grade[points >= grading_scale$scale[i,2+grading_scale$hartefall]] = grading_scale$scale[i,1]
  }
  return(grade)
}  

get_grading_scale <- function(infos, select.MC = TRUE) {
  
  # select questions
  if (length(infos$questions_MC)==0) {
    selection = c(rep(TRUE,length(infos$questions_points_max)))
  } else {
    selection = c(rep(!select.MC,length(infos$questions_points_max)))
    selection[infos$questions_MC] = select.MC
  }
  
  # maximal points
  mp = sum(infos$questions_points_max[selection])
  # passing_threshold_normal
  tn = mp / 2 
  # passing_threshold_hartefall
  th = sum(infos$exams$Gesamtpunktzahl)/nrow(infos$exams) *(1-0.22) 
  # grading_scale according to 'Prüfungsordnung'
  scale = data.frame(grade = c(1.0, 1.3, 1.7, 2.0, 2.3, 2.7, 3.0, 3.3, 3.7, 4.0, 5.0),
                     points_normal    = c(tn+tn*(20/24), tn+tn*(18/24), tn+tn*(16/24), tn+tn*(14/24), tn+tn*(12/24), tn+tn*(10/24), tn+tn*(8/24), tn+tn*(6/24), tn+tn*(3/24), tn, 0),
                     points_hartefall = c(th+(mp-th)*(20/24), th+(mp-th)*(18/24), th+(mp-th)*(16/24), th+(mp-th)*(14/24), th+(mp-th)*(12/24), th+(mp-th)*(10/24), th+(mp-th)*(8/24), th+(mp-th)*(6/24), th+(mp-th)*(3/24), th, 0))
  if (th < tn) hartefall = TRUE else hartefall = FALSE
  
  grading_scale <- list(scale = scale, mp = mp, hartefall = hartefall)
  
  return(grading_scale)
}

add_exams <- function(infos, answers) {
  #update sum of points
  infos$exams <- answers %>% 
    mutate( Gesamtpunktzahl = rowSums(across(starts_with("Punkte")), na.rm = T) ) %>% 
    add_column("Note" = NA, .after  = "Gesamtpunktzahl")

  if (length(infos$questions_MC) == 0) {
    infos$grading_scale = get_grading_scale(infos)
    infos$exams <- infos$exams %>% 
      mutate(Note = get_grade(Gesamtpunktzahl, infos$grading_scale))
  } else {
    infos$grading_scaleMC = get_grading_scale(infos, select.MC = TRUE)
    infos$grading_scaleOF = get_grading_scale(infos, select.MC = FALSE)
    
    selection = c(rep(FALSE,length(infos$questions_points_max)))
    selection[infos$questions_MC] = TRUE
    
    infos$exams <- infos$exams %>% 
      add_column(`Punktzahl MC`    = NA, 
                 `Note MC`         = NA,
                 `Punktzahl offen` = NA,
                 `Note offen`      = NA,
                 .before = "Gesamtpunktzahl") %>% 
      mutate(`Punktzahl MC`    =  select(., ends_with(c(paste0("Punkte ",c(1:length(infos$questions_points_max))[ selection])))) %>% rowSums(),
             `Punktzahl offen` =  select(., ends_with(c(paste0("Punkte ",c(1:length(infos$questions_points_max))[!selection])))) %>% rowSums()) %>% 
      mutate(`Note MC`    = get_grade(`Punktzahl MC`   , infos$grading_scaleMC),
             `Note offen` = get_grade(`Punktzahl offen`, infos$grading_scaleOF)) %>% 
      mutate( Note = if_else(`Note MC` + `Note offen` > 8, 
                             5.0, # if the average grade is greater than 4.0 it results in a straight 5.0 
                             floor((`Note MC` + `Note offen`) * 5) / 10)) %>%
      mutate( `Punktzahl MC`    = paste0(`Punktzahl MC`   ," von ", infos$grading_scaleMC$mp),
              `Punktzahl offen` = paste0(`Punktzahl offen`," von ", infos$grading_scaleMC$mp),)
  }
  
  infos$exams <- infos$exams %>% 
    mutate( Gesamtpunktzahl = paste0(Gesamtpunktzahl," von ", sum(infos$questions_points_max)))
 
  # add special field if necessary
  if (length(infos$questions_special) > 0) {
    infos$exams    <- infos$exams %>% 
    add_column("     " = infos$questions_special_text, 
               .before = "Frage 1")
  }  
  
  # add lines 
  infos$lines <- c(which(colnames(infos$exams) == "Note"),which(colnames(infos$exams) == "Note")+1, which(colnames(infos$exams) == "Frage 1")-1+(0:length(infos$questions_points_max))*infos$questions_fields)
 

  return(infos)
}

generate_overview <- function(infos) {
  
  output_file = paste0(gsub("[:/*?\"<>|.]", "", infos$title_short), "_Übersicht.pdf")
  
  if (length(infos$questions_MC) == 0) {
    
    rmarkdown::render(input = "moodle_evaluation_overview.Rmd", 
                      output_format = "pdf_document",
                      output_file = output_file,
                      output_dir = infos$folder,
                      encoding="UTF-8-BOM")
  } else {  
    rmarkdown::render(input = "moodle_evaluation_overview_mc_offen.Rmd", 
                      output_format = "pdf_document",
                      output_file = output_file,
                      output_dir = infos$folder,
                      encoding="UTF-8-BOM")
  }
}
