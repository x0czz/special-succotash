# Cargar librerías necesarias
library(tidyverse)

# 1. Cargar datos
data <- final_data_0914
library(tidyverse)
library(haven)
library(stringr)

############################################################
## CATEGORIZING MOTHERHOOD – DATA CLEANING (R VERSION)
## FULL SCRIPT – FIXED WITH BACKTICKS
############################################################

library(tidyverse)
library(haven)
library(stringr)

## 1. Load data

## 2. Drop unfinished responses
data <- data %>%
  filter(!is.na(`time_prof_2_Page Submit`))

## 3. Rename variables (pre-reshape)
data <- data %>%
  rename(
    image_1 = `F-1-1`,
    image_2 = `F-1-2`,
    image_3 = `F-1-3`,
    image_4 = `F-1-4`,
    image_5 = `F-1-5`,
    nevnever = `F-1-6`,
    
    conditions_1 = `F-1-1-1`,
    conditions_2 = `F-1-1-2`,
    conditions_3 = `F-1-1-3`,
    conditions_4 = `F-1-1-4`,
    conditions_5 = `F-1-1-5`,
    conditions_6 = `F-1-1-6`
  )
## 4. Reshape to long format
data_long <- data %>%
  pivot_longer(
    cols = matches("^(parent_|potential_|blm_|feminist_|conditions_|image_)"),
    names_to = c(".value", "profile"),
    names_pattern = "(.*)_(\\d+)"
  )

## 5. Lowercase conditions
data_long <- data_long %>%
  mutate(conditions_lower = str_to_lower(conditions))

## 6. Code name, job, education, marital status, city, age, template
data_long <- data_long %>%
  mutate(
    name = case_when(
      str_detect(conditions_lower, "tanisha") ~ "tanisha",
      str_detect(conditions_lower, "keyana") ~ "keyana",
      str_detect(conditions_lower, "tionna") ~ "tionna",
      str_detect(conditions_lower, "ebony") ~ "ebony",
      str_detect(conditions_lower, "shanice") ~ "shanice",
      str_detect(conditions_lower, "keisha") ~ "keisha",
      str_detect(conditions_lower, "allison") ~ "allison",
      str_detect(conditions_lower, "laurie") ~ "laurie",
      str_detect(conditions_lower, "stephanie") ~ "stephanie",
      str_detect(conditions_lower, "kristen") ~ "kristen",
      str_detect(conditions_lower, "carrie") ~ "carrie",
      str_detect(conditions_lower, "katie") ~ "katie",
      str_detect(conditions_lower, "mariana") ~ "mariana",
      str_detect(conditions_lower, "alejandra") ~ "alejandra",
      str_detect(conditions_lower, "guadalupe") ~ "guadalupe",
      str_detect(conditions_lower, "esmeralda") ~ "esmeralda",
      str_detect(conditions_lower, "juanita") ~ "juanita",
      str_detect(conditions_lower, "valentina") ~ "valentina",
      TRUE ~ NA_character_
    ),
    job = case_when(
      str_detect(conditions_lower, "web developer") ~ "swe",
      str_detect(conditions_lower, "financial manager") ~ "finance",
      str_detect(conditions_lower, "marketing manager") ~ "marketing",
      str_detect(conditions_lower, "lawyer") ~ "lawyer",
      str_detect(conditions_lower, "accountant") ~ "acc",
      str_detect(conditions_lower, "food preparer") ~ "food",
      str_detect(conditions_lower, "cashier") ~ "cashier",
      str_detect(conditions_lower, "counter clerk") ~ "clerk",
      str_detect(conditions_lower, "call-center") ~ "call",
      str_detect(conditions_lower, "bus driver") ~ "bus",
      TRUE ~ ""
    ),
    educ = case_when(
      str_detect(conditions_lower, "virginia") ~ "uva",
      str_detect(conditions_lower, "michigan") ~ "umich",
      str_detect(conditions_lower, "north carolina") ~ "unc",
      str_detect(conditions_lower, "georgia") ~ "gtech",
      str_detect(conditions_lower, "thomas jefferson") ~ "tjhs",
      str_detect(conditions_lower, "westview") ~ "whs",
      str_detect(conditions_lower, "east mountain") ~ "emhs",
      str_detect(conditions_lower, "weddington") ~ "wdhs",
      TRUE ~ ""
    ),
    married = case_when(
      str_detect(conditions_lower, "single") ~ 0,
      str_detect(conditions_lower, "married") ~ 1,
      TRUE ~ NA_real_
    ),
    city = case_when(
      str_detect(conditions_lower, "new york") ~ "nyc",
      str_detect(conditions_lower, "san francisco") ~ "sfo",
      str_detect(conditions_lower, "chicago") ~ "chicago",
      TRUE ~ ""
    ),
    age = case_when(
      str_detect(conditions_lower, "1975") ~ 45,
      str_detect(conditions_lower, "1980") ~ 40,
      str_detect(conditions_lower, "1985") ~ 35,
      str_detect(conditions_lower, "1990") ~ 30,
      str_detect(conditions_lower, "1996") ~ 25,
      TRUE ~ NA_real_
    ),
    template = case_when(
      str_detect(conditions_lower, "t1") ~ 1,
      str_detect(conditions_lower, "t2") ~ 2,
      str_detect(conditions_lower, "t3") ~ 3,
      str_detect(conditions_lower, "t4") ~ 4,
      str_detect(conditions_lower, "t5") ~ 5,
      str_detect(conditions_lower, "t6") ~ 6,
      TRUE ~ NA_real_
    )
  )

## 7. Analysis variables
data_long <- data_long %>%
  mutate(
    race = case_when(
      name %in% c("keyana","tanisha","tionna","ebony","shanice","keisha") ~ 1,
      name %in% c("alejandra","mariana","guadalupe","esmeralda","juanita","valentina") ~ 2,
      TRUE ~ 0
    ),
    college = if_else(educ %in% c("uva","umich","unc","gtech"), 1, 0),
    prof = if_else(job %in% c("swe","marketing","lawyer","finance","acc"), 1, 0)
  )

## 8. Fertility timing and risk
data_long <- data_long %>%
  mutate(
    parent = if_else(parent == 2, 0, parent),
    potential_nyears = case_when(
      potential == 5 ~ 2,
      potential == 4 ~ 3,
      potential == 3 ~ 4,
      potential == 2 ~ 7,
      potential == 1 ~ 10,
      TRUE ~ NA_real_
    ),
    any_future_baby = if_else(potential == 0, 0, 1),
    age_at_future = age + potential_nyears,
    vshort_term = if_else(potential %in% c(4,5), 1, 0),
    short_term = if_else(potential >= 3 & !is.na(potential), 1, 0)
  )

## 9. Risk groups
data_long <- data_long %>%
  mutate(
    risk4_group = case_when(
      parent == 0 & short_term == 0 ~ 1,
      parent == 0 & short_term == 1 ~ 2,
      parent == 1 & short_term == 0 ~ 3,
      parent == 1 & short_term == 1 ~ 4
    ),
    
    risk3_group = case_when(
      parent == 0 & vshort_term == 0 ~ 1,
      parent == 0 & vshort_term == 1 ~ 2,
      parent == 1 & vshort_term == 0 ~ 3,
      parent == 1 & vshort_term == 1 ~ 4
    )
  )


## 10. Convert labelled variables to factors (Stata-style labels)

data_long <- data_long %>%
  mutate(
    ## Parenthood
    parent = factor(
      parent,
      levels = c(0, 1),
      labels = c("Childless", "Mother")
    ),
    
    ## Fertility intentions
    potential = factor(
      potential,
      levels = c(0, 1, 2, 3, 4, 5),
      labels = c(
        "Never",
        "Next 10 years or more",
        "Next 5–9 years",
        "Next 4 years",
        "Next 3 years",
        "Next 2 years"
      )
    ),
    
    ## Profile race
    race = factor(
      race,
      levels = c(0, 1, 2),
      labels = c("White", "Black", "Latina")
    ),
    
    ## Education
    college = factor(
      college,
      levels = c(0, 1),
      labels = c("High school degree", "College degree")
    ),
    
    ## Occupation
    prof = factor(
      prof,
      levels = c(0, 1),
      labels = c("Working class occupation", "Professional occupation")
    ),
    
    ## Marital status
    married = factor(
      married,
      levels = c(0, 1),
      labels = c("Single", "Married")
    ),
    
    ## Risk groups (4 years)
    risk4_group = factor(
      risk4_group,
      levels = c(1, 2, 3, 4),
      labels = c(
        "Childless, no future",
        "Childless, yes future",
        "Mother, no future",
        "Mother, yes future"
      )
    ),
    
    ## Risk groups (3 years)
    risk3_group = factor(
      risk3_group,
      levels = c(1, 2, 3, 4),
      labels = c(
        "Childless, no future",
        "Childless, yes future",
        "Mother, no future",
        "Mother, yes future"
      )
    )
  )

saveRDS(data_long, "survey_data_labelled.rds")


mapeo_prof <- data_final %>% 
  dplyr::select(categoria_excluyente, categoria_excluyentedic)


data_long <- cbind(data_long, mapeo_prof)

vars_to_factor <- c("age", "married", "prof", "race", "resp_female", 
                    "resp_race_c", "resp_hispanic", "resp_parent", "profile")

# Aplicamos la conversión a todas a la vez
data_final <- data_final %>%
  mutate(across(all_of(vars_to_factor), as.factor))



                            
                            
                            
          
