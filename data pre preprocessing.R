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
  
  mutate(medical_specialty = if_else(
    medical_specialty == "?",
    "Missing",
    medical_specialty)
    ) |> 
  
  # Filter to encounters that did not end in death or hospice
  # "discharge_disposition_id" != 11, 13, 14, 19, 20, 21
  
  filter(!discharge_disposition_id %in% c(11, 13, 14, 19, 20, 21))

  # yields 69973 observations (slightly less than reported by the paper...)