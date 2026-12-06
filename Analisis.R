# 1. Instalación de paquetes
install.packages("mice")
install.packages("ggmice")
install.packages("rio")
install.packages("gtsummary")
install.packages("tidyverse")

# 2. Cargar librerías
library(mice)
library(tidyverse)
library(rio)
library(ggmice)
library(gtsummary)

# 3. Cargar los datos
data_sm <- import("s14_glucosa_circun.csv")

# 4. Vistazo a los datos
head(data_sm)

# 5. Ubicar los valores perdidos
colSums(is.na(data_sm))

# 6. Mapa de calor de datos perdidos
data_sm |>
  select(
    edad,
    sexo,
    circun_cintura,
    imc,
    acido_urico,
    glucosa,
    hdl,
    trigliceridos,
    sindrom_metabolico
  ) |>
  ggmice::plot_pattern(
    square = TRUE,
    rotate = TRUE
  )

# 7. Comparación de participantes con y sin valores perdidos
tabla_glucosa = data_sm |> 
  dplyr::select(
    edad,
    sexo,
    circun_cintura,
    imc,
    acido_urico,
    glucosa,
    hdl,
    trigliceridos,
    sindrom_metabolico
  ) |>
  mutate(missing = factor(
    is.na(glucosa),
    levels = c(FALSE, TRUE),
    labels = c("Sin valores perdidos", "Con valores perdidos")
  )) |> 
  tbl_summary(
    by = missing,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)")
  ) |> 
  modify_header(label = "**Variable**",
                all_stat_cols() ~ "**{level}**<br>N = {n} ({style_percent(p, digits=1)}%)") |> 
  modify_caption("Características de los participantes segun valor perdido") |> 
  bold_labels()

tabla_imc = data_sm |> 
  dplyr::select(
    edad,
    sexo,
    circun_cintura,
    imc,
    acido_urico,
    glucosa,
    hdl,
    trigliceridos,
    sindrom_metabolico
  ) |>
  mutate(missing = factor(
    is.na(imc),
    levels = c(FALSE, TRUE),
    labels = c("Sin valores perdidos", "Con valores perdidos")
  )) |> 
  tbl_summary(
    by = missing,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)")
  ) |> 
  modify_header(label = "**Variable**",
                all_stat_cols() ~ "**{level}**<br>N = {n} ({style_percent(p, digits=1)}%)") |> 
  modify_caption("Características de los participantes segun valor perdido") |> 
  bold_labels()

tabla <- tbl_merge(
  tbls = list(tabla_glucosa, tabla_imc),
  tab_spanner = c("**Glucosa**", "**IMC**")
)

tabla

# 8. Seleccionar variables y convertir a factor
input_data =
  data_sm |>
  dplyr::select(
    edad,
    sexo,
    circun_cintura,
    imc,
    acido_urico,
    glucosa,
    hdl,
    trigliceridos,
    sindrom_metabolico
  ) |> 
  mutate(sindrom_metabolico = as.factor(sindrom_metabolico))

# 9. Ver el orden de las variables
names(input_data)

# 10. Imputación múltiple con mice()
data_imputada =
  mice(
    input_data,
    m = 20,
    method = c(
      "",
      "",
      "",
      "pmm",
      "",
      "pmm",
      "",
      "",
      "logreg"),
    maxit = 20,
    seed = 3,
    print = F
  )

data_imputada

# 11. Boxplot de glucosa (observado vs. imputado)
ggmice(data_imputada, aes(x = .imp, y = glucosa)) +
  geom_jitter(height = 0, width = 0.25) +
  geom_boxplot(width = 0.5, size = 1, alpha = 0.55, outlier.shape = NA) +
  labs(x = "Imputation number")

# 12. Boxplot de IMC (observado vs. imputado)
ggmice(data_imputada, aes(x = .imp, y = imc)) +
  geom_jitter(height = 0, width = 0.25) +
  geom_boxplot(width = 0.5, size = 1, alpha = 0.55, outlier.shape = NA) +
  labs(x = "Imputation number")

# 13. Versión "long" de los datos imputados
data_imputada_l <- complete(data_imputada, "long", include = TRUE)

# 14. Tabla de proporciones (síndrome metabólico observado vs. imputado)
data_imputada_l <- data_imputada_l %>% 
  mutate(imputed = .imp > 0,
         imputed = factor(imputed,
                          levels = c(F,T),
                          labels = c("Observado", "Imputado")))

prop.table(table(data_imputada_l$sindrom_metabolico,
                 data_imputada_l$imputed),
           margin = 2)

# 15. Regresión logística multivariada con datos imputados
tabla_multi <-
  data_imputada |> 
  with(glm(sindrom_metabolico ~ edad + sexo + circun_cintura + 
             imc + acido_urico + glucosa + hdl + trigliceridos,
           family = binomial(link = "logit"))) |> 
  tbl_regression(exponentiate = TRUE,
                 label = list(
                   sexo ~ "Sexo",
                   circun_cintura ~ "Circunferencia de cintura (cm)",
                   imc ~ "Índice de Masa Corporal",
                   acido_urico ~ "Ácido Úrico",
                   glucosa ~ "Glucosa (mg/dL)",
                   hdl ~ "HDL (mg/dL)",
                   trigliceridos ~ "Triglicéridos (mg/dL)")) |>
  bold_p(t = 0.05) |>
  modify_header(estimate = "**OR ajustado**", p.value = "**p valor** ")

tabla_multi
