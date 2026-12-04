library(tidyverse)

# 01. IMPORTACION Y REVISION DE DATOS

datos <- read_csv ("C:/Users/Soporte/Downloads/anemia_dur_embarazo.csv", show_col_types = FALSE)

library(tidyverse)
dim(datos)
names(datos)
head(datos)
glimpse(datos)
summary(datos)

# Duplicados y faltantes
sum(duplicated(datos))
sum(duplicated(datos$id))
colSums(is.na(datos))

# ==========================================
# 02. LIMPIEZA Y PREPARACION DE DATOS
# ==========================================

# Corregir espacios y mayusculas
datos <- datos %>%
  mutate(across(where(is.character), ~ str_to_lower(str_squish(.x))))

# Unificar respuestas Si/No ("sí" = "si" con tilde)
sino <- function(x) {
  case_when(
    x %in% c("si", "sí", "s") ~ "si",
    x == "no" ~ "no",
    TRUE ~ NA_character_
  )
}

d <- datos %>%
  transmute(
    # Variable respuesta
    hemoglobina = nivel_de_hemoglobina,
    
    # Sociodemograficas
    edad = edad_a,
    rural = sino(procedencia_rural),
    ingreso = factor(ingreso_economico, levels = c("bajo", "medio", "alto")),
    
    # "secun" tambien captura el error de escritura "secundaira"
    instruccion = case_when(
      str_detect(grado_de_instruccion, "ninguno|primaria") ~ "primaria o menos",
      str_detect(grado_de_instruccion, "secun") ~ "secundaria",
      str_detect(grado_de_instruccion, "t.cnic") ~ "tecnico",
      str_detect(grado_de_instruccion, "superior") ~ "superior",
      TRUE ~ NA_character_
    ),
    
    # Obstetricas
    control_prenatal = sino(control_prenatal),
    aborto_previo = sino(antecedentes_de_aborto),
    periodo_inter = case_when(
      str_detect(periodo_intergenesico, "≤") ~ "menor_igual_2",
      str_detect(periodo_intergenesico, "≥") ~ "mayor_igual_2",
      TRUE ~ NA_character_
    ),
    
    # Preventivas
    consejeria = sino(consejeria_nutricional),
    hierro = sino(suplemento_de_hierro),
    
    # Clinicas
    parasitosis = case_when(
      parasitosis == "positivo" ~ "positivo",
      parasitosis == "negativo" ~ "negativo",
      TRUE ~ NA_character_
    ),
    comorbilidad = case_when(
      str_detect(comorbilidad, "^presente") ~ "presente",
      comorbilidad == "ausente" ~ "ausente",
      TRUE ~ NA_character_
    ),
    its = case_when(
      historial_de_its == "presente" ~ "presente",
      historial_de_its == "ausente" ~ "ausente",
      TRUE ~ NA_character_
    ),
    
    # Solo descriptiva (no entra al modelo porque sale de la hemoglobina)
    anemia = factor(
      anemia,
      levels = c("sin anemia", "anemia leve", "anemia moderada"),
      ordered = TRUE
    )
  ) %>%
  mutate(across(where(is.character), as.factor))

# Valor imposible: hemoglobina de 24 g/dL (error de digitacion, id 151)
d %>% filter(hemoglobina > 18)
d <- d %>% filter(hemoglobina <= 18)

glimpse(d)
summary(d)
colSums(is.na(d))
table(d$anemia, useNA = "ifany")

saveRDS(d, "resultados/datos_limpios.rds")

# ==========================================
# 03. ANALISIS EXPLORATORIO
# ==========================================

estadisticos <- d %>%
  summarise(
    n = sum(!is.na(hemoglobina)),
    media = mean(hemoglobina, na.rm = TRUE),
    mediana = median(hemoglobina, na.rm = TRUE),
    desviacion_estandar = sd(hemoglobina, na.rm = TRUE),
    minimo = min(hemoglobina, na.rm = TRUE),
    maximo = max(hemoglobina, na.rm = TRUE)
  )
print(estadisticos)
write.csv(estadisticos, "resultados/estadisticos_descriptivos.csv", row.names = FALSE)

# Histograma
grafico_histograma <- ggplot(d, aes(x = hemoglobina)) +
  geom_histogram(bins = 15, fill = "skyblue", color = "black") +
  labs(title = "Distribucion del nivel de hemoglobina",
       x = "Hemoglobina (g/dL)", y = "Frecuencia") +
  theme_minimal()
print(grafico_histograma)
ggsave("resultados/histograma_hemoglobina.png", grafico_histograma, width = 8, height = 5)

# Edad vs hemoglobina
grafico_edad <- ggplot(d, aes(x = edad, y = hemoglobina)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Edad y nivel de hemoglobina",
       x = "Edad materna (anios)", y = "Hemoglobina (g/dL)") +
  theme_minimal()
print(grafico_edad)
ggsave("resultados/edad_hemoglobina.png", grafico_edad, width = 8, height = 5)

# Hemoglobina segun ingreso
grafico_ingreso <- ggplot(d, aes(x = ingreso, y = hemoglobina)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Hemoglobina segun ingreso economico",
       x = "Ingreso economico", y = "Hemoglobina (g/dL)") +
  theme_minimal()
print(grafico_ingreso)
ggsave("resultados/hemoglobina_ingreso.png", grafico_ingreso, width = 8, height = 5)

# Hemoglobina segun suplemento de hierro
grafico_hierro <- ggplot(d, aes(x = hierro, y = hemoglobina)) +
  geom_boxplot(fill = "salmon") +
  labs(title = "Hemoglobina segun suplemento de hierro",
       x = "Suplemento de hierro", y = "Hemoglobina (g/dL)") +
  theme_minimal()
print(grafico_hierro)
ggsave("resultados/hemoglobina_hierro.png", grafico_hierro, width = 8, height = 5)

# ==========================================
# 04. AJUSTE Y COMPARACION DE MODELOS
# ==========================================

datos_modelo <- d %>%
  select(hemoglobina, edad, rural, instruccion, ingreso, control_prenatal,
         periodo_inter, aborto_previo, parasitosis, consejeria, hierro,
         comorbilidad, its) %>%
  drop_na() %>%
  droplevels()

dim(datos_modelo)
summary(datos_modelo)

# Modelo completo
modelo_completo <- lm(
  hemoglobina ~ edad + rural + instruccion + ingreso + control_prenatal +
    periodo_inter + aborto_previo + parasitosis + consejeria + hierro +
    comorbilidad + its,
  data = datos_modelo
)
summary(modelo_completo)

# Modelo final por AIC (seleccion paso a paso)
modelo_final <- step(modelo_completo, direction = "both", trace = 0)
summary(modelo_final)

# Comparacion de modelos
comparacion <- data.frame(
  Modelo = c("Completo", "Final (AIC)"),
  R2_ajustado = c(summary(modelo_completo)$adj.r.squared,
                  summary(modelo_final)$adj.r.squared),
  AIC = c(AIC(modelo_completo), AIC(modelo_final)),
  BIC = c(BIC(modelo_completo), BIC(modelo_final))
)
print(comparacion)
write.csv(comparacion, "resultados/comparacion_modelos.csv", row.names = FALSE)

saveRDS(modelo_final, "resultados/modelo_final.rds")
saveRDS(datos_modelo, "resultados/datos_modelo.rds")

# ==========================================
# 05. RESULTADOS Y DIAGNOSTICO DEL MODELO
# ==========================================

# Coeficientes
coeficientes <- as.data.frame(summary(modelo_final)$coefficients)
coeficientes$Variable <- rownames(coeficientes)
print(coeficientes)
write.csv(coeficientes, "resultados/coeficientes_modelo.csv", row.names = FALSE)

# Intervalos de confianza
intervalos <- as.data.frame(confint(modelo_final))
intervalos$Variable <- rownames(intervalos)
print(intervalos)
write.csv(intervalos, "resultados/intervalos_confianza.csv", row.names = FALSE)

# R cuadrado
cat("R cuadrado:", summary(modelo_final)$r.squared, "\n")
cat("R cuadrado ajustado:", summary(modelo_final)$adj.r.squared, "\n")

# ANOVA
print(anova(modelo_final))

# Diagnostico de residuos
par(mfrow = c(2, 2))
plot(modelo_final)
par(mfrow = c(1, 1))

# Normalidad de residuos (p > 0.05 sugiere normalidad)
shapiro.test(residuals(modelo_final))

# Observados vs predichos
resultados_prediccion <- data.frame(
  Observado = datos_modelo$hemoglobina,
  Predicho = fitted(modelo_final)
)

grafico_prediccion <- ggplot(resultados_prediccion, aes(x = Observado, y = Predicho)) +
  geom_point(alpha = 0.6) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  labs(title = "Valores observados frente a valores predichos",
       x = "Hemoglobina observada", y = "Hemoglobina predicha") +
  theme_minimal()
print(grafico_prediccion)
ggsave("resultados/observados_predichos.png", grafico_prediccion, width = 8, height = 5)

# Guardar resumen del modelo
writeLines(capture.output(summary(modelo_final)),
           "resultados/resumen_modelo_final.txt")

# ==========================================
# 06. INFORMACION DE LA SESION
# ==========================================

writeLines(capture.output(sessionInfo()),
           "resultados/informacion_sesion.txt")
