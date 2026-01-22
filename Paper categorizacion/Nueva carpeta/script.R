library(haven)
library(tidyverse)
library(sjPlot)
library(MASS)
library(modelsummary)
#select1----------------
data_temp <- survey_data %>% dplyr::select(responseid, profile,
                               parent_, potential_, blm_, feminist_,
                               how_current, how_future, attention_check,
                               
                               resp_emp_status, resp_educ, resp_hire_exp,
                               resp_social_1, resp_social_2, resp_social_3, resp_social_4,
                               resp_gender, resp_age, resp_race, resp_eth, resp_parent, resp_political, prof,
                               
                               image_, conditions_, conditions_lower,
                               name, job, educ, married, city, age, template,
                               race, college, prof, city_e, potential_,
                               
                               potential_nyears, any_future_baby, age_at_future,
                               vshort_term, short_term,
                               
                               mother_and_soon, mother_not_soon, childless_and_soon, childless_not_soon,
                               mother_and_4year, mother_not_4year, childless_and_4year, childless_not_4year,
                               
                               risk4_group, risk3_group,
                               three_types, risk_mothers, risk_childless,
                               vsrisk_mothers, vsrisk_childless)

#select2-----------------
# Identificadores
data <- survey_data_cleaned %>% dplyr::select(ResponseId,
prolific,
profile,

# Variables de la Condición Experimental (Perfil)
name,
race,
age,
married,
job,
educ_type,
city,     # La respuesta del participante sobre el perfil
potential,   # La respuesta sobre futuro hijo
blm,
feminist,

# Características del Respondente (Tú)
resp_age,
resp_female,
resp_race_c,
resp_hispanic,
resp_parent,
resp_educ,
resp_hire_exp,
resp_political,

# Metadatos de Qualtrics (con espacios/paréntesis requieren ` `)
`Duration (in seconds)`,
StartDate,
RecordedDate,
Finished,

# Variables de control de tiempo (si las necesitas)
`time_prof_1_Page Submit`, 
`time_prof_1_Click Count`,
attention_check
)





factor_vars <- c("age", "married", "prof", "race", "resp_gender", "resp_race", "resp_eth", "resp_parent", "profile")

# Convertir las variables a factor en el dataframe
data[factor_vars] <- lapply(data[factor_vars], as.factor)



######MODELO BINARIO (REPLICAR RESULTADOS ANTERIORES)--------------------

modelo <- glm(parent_ ~ age + married + prof + race + 
                resp_gender + resp_race + resp_eth + resp_parent + profile,
              data = data_temp, 
              family = binomial(link = "logit"))

summary(modelo)


#MODELO ORDINAL------------------

modelo_ord <- polr(potential ~ age + married + prof + race + 
                     resp_female + resp_race + resp_eth + resp_parent + profile,
                   data = data,
                   method = "logistic")

modelo_ord <- clm( potential_ord~ age + married + prof + race +
                    resp_gender + resp_race + resp_eth + resp_parent + profile,
                  data = data_long,
                  link = "logit")
summary(modelo_ord)

modelo_ord_solomaternidad <- clm( potential~ age + married + prof + race + parent+
                     resp_gender + resp_race + resp_eth + resp_parent + profile,
                   data = data_long_nonnever,
                   link = "logit")

summary(modelo_ord_solomaternidad)



data_long_nonnever <- data_long %>%
  filter(potential != "Never") %>%
  mutate(potential = droplevels(potential))
table(data_long_nonnever$potential)

data_long_nonnever$potential <- factor(
  data_long_nonnever$potential,
  levels = rev(levels(data_long_nonnever$potential)),
  ordered = TRUE
)


summary(modelo_ordpart)


summary(modelo_ord)
data_long$potential_ord <-  data_long$potential %>% ordered()
data_long$potential_ord <- factor(
  data_long$potential_ord,
  levels = rev(levels(data_long$potential_ord)),
  ordered = TRUE
)

#MODELO MULTINOMIAL

modelo_multinom <- multinom(
  potential ~ age + married + prof + race +
    resp_gender + resp_race + resp_eth + resp_parent + profile,
  data = data_long
)

summary(modelo_multinom)

# Resumen del modelo
s <- summary(modelo_multinom)

# Estadísticos z
z <- s$coefficients / s$standard.errors

# p-values (Wald test)
p_values <- 2 * (1 - pnorm(abs(z)))

p_values


summary(glm(mother_and_soon ~ age + married + prof + race + parent +
              resp_gender + resp_race + resp_eth + resp_parent + profile,
            data = data_final, 
            family = binomial(link = "logit")))

summary(glm(mother_and_soon ~ age + married + prof + race + parent_ +
              resp_gender + resp_race + resp_eth + resp_parent + profile,
            data = data_temp, 
            family = binomial(link = "logit")))

options(scipen = 999)

data_final$category8 <- with(data_final,
                     ifelse(mother_and_soon == 1, 1,
                            ifelse(mother_not_soon == 1, 2,
                                   ifelse(childless_and_soon == 1, 3,
                                          ifelse(childless_not_soon == 1, 4,
                                                 ifelse(mother_and_4year == 1, 5,
                                                        ifelse(mother_not_4year == 1, 6,
                                                               ifelse(childless_and_4year == 1, 7,
                                                                      ifelse(childless_not_4year == 1, 8, NA)))))))))
data_final$category8 <- factor(data_final$category8,
                       levels = 1:8,
                       labels = c(
                         "mother_and_soon",
                         "mother_not_soon",
                         "childless_and_soon",
                         "childless_not_soon",
                         "mother_and_4year",
                         "mother_not_4year",
                         "childless_and_4year",
                         "childless_not_4year"
                       )
)

data_final <- data_final %>%
  mutate(
    categoria_excluyentedic = case_when(
      mother_and_soon == 1 & mother_and_4year == 1 ~ "mother_and_soon_and_4year", #quedo vacia, revisar codificacion de stata
      mother_and_soon == 1 & mother_not_4year == 1 ~ "mother_and_soon_and_not_4year", #quedo vacia, revisar codificacion de stata
      mother_not_soon == 1 & mother_and_4year == 1 ~ "mother_and_not_soon_and_4year",#
      mother_not_soon == 1 & mother_not_4year == 1 ~ "mother_and_not_soon_and_not_4year",#
      childless_and_soon == 1 & childless_and_4year == 1 ~ "childless_and_soon_and_4year",#
      childless_and_soon == 1 & childless_not_4year == 1 ~ "childless_and_soon_and_not_4year",#
      childless_not_soon == 1 & childless_and_4year == 1 ~ "childless_and_not_soon_and_4year", #
      childless_not_soon == 1 & childless_not_4year == 1 ~ "childless_and_not_soon_and_not_4year",#
      TRUE ~ NA_character_  # por si no encaja en ninguna categoría
    )
  )

data_final <- data_final %>%
  mutate(
    categoria_excluyente = case_when(
      # MADRES (Usando la etiqueta del Factor)
      parent == "Mother" & vshort_term == 1 ~ "mother_high_risk",
      parent == "Mother" & short_term == 1  ~ "mother_med_risk", 
      parent == "Mother" & short_term == 0  ~ "mother_low_risk",
      
      # SIN HIJOS
      parent == "Childless" & vshort_term == 1 ~ "childless_high_risk",
      parent == "Childless" & short_term == 1  ~ "childless_med_risk",
      parent == "Childless" & short_term == 0  ~ "childless_low_risk",
      
      TRUE ~ NA_character_
    )
  )

table(data_final$categoria_excluyentedic)

write_dta(data_final, "data_final_procesada.dta")

multinom_exploratorio <- multinom(
  categoria_excluyente ~ age + married * race + prof * race + 
    married * prof + resp_gender * prof + 
    resp_race + resp_eth + resp_parent + profile, 
  data = data_long_def
)
summary(multinom_exploratorio)


marginal_effects(modelo_multinom)







modelsummary(
  modelo_multinom,
  shape = term ~ response,             # Esto pone las categorías en columnas
  estimate = "{estimate}{stars}",      # Coeficiente + Estrellas
  statistic = "({std.error})",         # Error estándar debajo y con paréntesis
  stars = TRUE,
  coef_map = nombres_filtrados,        # Filtra y renombra tus variables
  gof_omit = '.*',                     # Omite estadísticos extra para limpiar como la imagen
  output = "kableExtra"
) %>%
  kable_classic(
    full_width = FALSE, 
    html_font = "Times New Roman"      # Fuente tipográfica de la imagen
  ) %>%
  # Añade la nota al pie con la función correcta
  footnote(
    general = "Note: Standard errors in parentheses. Significance levels: * p < 0.05, ** p < 0.01, *** p < 0.001",
    general_title = ""
  ) %>%
  # Añade la línea gruesa superior e inferior típica de la Tabla 2
  row_spec(0, extra_css = "border-top: 2px solid black; border-bottom: 1px solid black;")
