### pre-preprocessing based on section 2.3 of the paper

library(tidyverse)

diabetes.dat <- read.csv("diabetic_data.csv", header= TRUE)

unique.patient.dat <- diabetes.dat |> 
  
  # Get one unique encounter per patient 
  # Should grab the earliest encounter id (will check this later!)
  
  distinct(patient_nbr, .keep_all = TRUE) |>
  
  # Remove irrelevant columns with missingness
  
  select(-payer_code, -weight) |> 
  
  # Add 'Missing' coding to 'medical_specialty' column 
  # And 'Unknown' coding to 'race' column
  
  mutate(
    medical_specialty = if_else(
      medical_specialty == "?",
      "Missing",
      medical_specialty
      ),
    race = if_else(
      race == "?",
      "Unknown",
      race
    )
  ) |> 
  
  # Filter to encounters that did not end in death or hospice
  # "discharge_disposition_id" != 11, 13, 14, 19, 20, 21
  
  filter(!discharge_disposition_id %in% c(11, 13, 14, 19, 20, 21)) |>

  # Mutate to create binary variable indicating if a patient was
  # readmitted in 30 days or not.

  mutate(readmitted_30 = ifelse(readmitted == "<30", 1, 0)) |>
  
  # Mutate to create a "diagnosis_group" variable that groups 
  # the primary diagnosis variable (diag_1) into broader diagnostic
  # categories
  
  mutate(diag_1_numeric = suppressWarnings(as.numeric(as.character(diag_1))),
         diagnosis_group = case_when(between(diag_1_numeric, 390, 459.999) |
                                       diag_1_numeric == 785 ~ "Circulatory",
                                     
                                     between(diag_1_numeric, 460, 519.999) |
                                       diag_1_numeric == 786 ~ "Respiratory",
                                     
                                     between(diag_1_numeric, 520, 579.999) |
                                       diag_1_numeric == 787 ~ "Digestive",
                                     
                                     between(diag_1_numeric, 250, 250.999) ~ "Diabetes",
                                     
                                     between(diag_1_numeric, 800, 999.999) ~ "Injury",
                                     
                                     between(diag_1_numeric, 710, 739.999) ~ "Musculoskelatal",
                                     
                                     between(diag_1_numeric, 580, 629.999) |
                                       diag_1_numeric == 788 ~ "Genitourinary",
                                     
                                     between(diag_1_numeric, 140, 239.999) ~ "Neoplasms",
                                     
                                     is.na(diag_1) | diag_1 == "?" ~ "Missing",
                                     
                                     TRUE ~ "Other"),
         
         diagnosis_group = factor(diagnosis_group)) %>%
  select(-diag_1_numeric) |> 
  
  # Mutate to create A1c test column
  
  mutate(
    A1Ctest = if_else(
      A1Cresult == "None",
      "No",
      "Yes"
    )
  )

  # yields 69973 observations (slightly less than reported by the paper...)

  
write_csv(unique.patient.dat, file = "clean_diabetic_data.csv")
