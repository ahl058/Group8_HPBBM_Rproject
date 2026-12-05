library(dplyr)
library(ggplot2)
library(tidyr)
library(RColorBrewer)
library(minpack.lm)

# Creo la carpeta results para guardar las figuras del proyecto
dir.create("results", showWarnings = FALSE)

#===TASK 1: Data pre-processing ===

# La función require una carpeta de datos organizados de tal manera que tengas la misma cantidad de replicados para las dos condiciones. 
# La primera condición la guardará como data1 y la segunda condición como data2, de manera que se pueda llamar con la sintaxis $data1. 
#  Parametros:
#   - path: el path relativo de la carpeta data donde se encuentran los datos.
#===TASK 1: Data pre-processing ===

# 1. Buscar todos los archivos de la carpeta "data"
archivos <- sort(list.files("data", full.names = TRUE))

# 2. Función que lee los archivos y les añade su número de réplica
leer_archivos <- function(lista_archivos) {
  tablas <- lapply(1:length(lista_archivos), function(i) {
    df <- read.table(lista_archivos[i], sep = "\t", header = TRUE)
    df$replica <- i
    return(df)
  })
  bind_rows(tablas)
}

# 3. Leer todo y separar en las dos condiciones (cuando hay la misma cantidad de archivos de cada condición)
datos_todos <- leer_archivos(archivos)

replicas_unicas <- unique(datos_todos$replica)

rep_sin_ara <- replicas_unicas[1:(length(replicas_unicas) / 2)]
rep_con_ara <- replicas_unicas[((length(replicas_unicas) / 2 + 1)):length(replicas_unicas)]

data_no_ara <- subset(datos_todos, replica %in% rep_sin_ara)
data_no_ara$Condition <- "Without Arabinose"

data_Ara <- subset(datos_todos, replica %in% rep_con_ara)
data_Ara$Condition <- "With Arabinose"

# Uno ambas condiciones en una sola tabla ya con Condition y replica bien asignadas
gr_all_long <- bind_rows(data_no_ara, data_Ara)

# Revisión de NA/duplicados y resumen con aggregate()
print(sum(is.na(gr_all_long$OD600)))
print(sum(duplicated(gr_all_long[, c("Condition", "Cepa", "replica", "Tiempo")])))

# Hacemos la media de los datos duplicados
gr_all_long <- aggregate(
  OD600 ~ Condition + Cepa + replica + Tiempo,
  data = gr_all_long,
  FUN = mean
)


# Defino el orden explícito del factor Cepa para las gráficas y las comparaciones estadísticas
gr_all_long$Cepa <- factor(
  gr_all_long$Cepa,
  levels = c("WT", "ΔpiPolB", "ΔpiPolB+piPolB")
)

# Ordeno por condición, cepa, réplica y tiempo de menor a mayor
gr_all_long <- gr_all_long %>%
  arrange(Condition, Cepa, replica, Tiempo)

# Separamos en dos tablas para los gráficos
gr_long     <- subset(gr_all_long, Condition == "Without Arabinose")
gr_long_Ara <- subset(gr_all_long, Condition == "With Arabinose")
gr_long$replica <- factor(gr_long$replica)
gr_long_Ara$replica <- factor(gr_long_Ara$replica)
# Reviso cuántas filas y réplicas hay por condición y cepa
table(gr_all_long$Condition, gr_all_long$Cepa, gr_all_long$replica)

#===TASK2: Data visualization===

# The following column plot represent all the replicates, all in one plot (the first)
# and separately. Also in the separate ones there are represented the points. Maybe
# it'll help to identificate the outliers. 
gr_curves <- gr_long %>%
  group_by(Cepa, Tiempo) %>%
  summarise(
    OD600_mean = mean(OD600, na.rm = TRUE),
    OD600_sd   = sd(OD600, na.rm = TRUE),
    .groups = "drop") %>%
  as.data.frame()

gr_curves_Ara <- gr_long_Ara %>%
  group_by(Cepa, Tiempo) %>%
  summarise(
    OD600_mean = mean(OD600, na.rm = TRUE),
    OD600_sd   = sd(OD600, na.rm = TRUE),
    .groups = "drop")%>%
  as.data.frame()

# --- SIN ARABINOSA ---

lines_no_Ara <- ggplot(gr_long, aes(x = Tiempo, y=OD600, group = replica, col = replica))+
  geom_point()+
  geom_line()+
  facet_wrap(.~Cepa)
print(lines_no_Ara)

p_sin_ara <- ggplot(gr_long, aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col()+
  facet_wrap(.~Cepa)
print(p_sin_ara)
ggsave("results/growth_curves_without_arabinose.png", plot = p_sin_ara, width = 8, height = 4.5)

p_wt_sin_ara <- ggplot(subset(gr_long, Cepa == 'WT'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
   facet_wrap(.~Cepa)
print(p_wt_sin_ara)
ggsave("results/curves_WT_without_arabinose.png", plot = p_wt_sin_ara, width = 6, height = 4)

p_mut_sin_ara <- ggplot(subset(gr_long, Cepa == 'ΔpiPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
   facet_wrap(.~Cepa)
print(p_mut_sin_ara)
ggsave("results/curves_mut_without_arabinose.png", plot = p_mut_sin_ara, width = 6, height = 4)


p_comp_sin_ara <- ggplot(subset(gr_long, Cepa == 'ΔpiPolB+piPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
   facet_wrap(.~Cepa)
print(p_comp_sin_ara)
ggsave("results/curves_comp_without_arabinose.png", plot = p_comp_sin_ara, width = 6, height = 4)


# This plot it to see the groth tendency with the error bar represented. 
p_sum_sin_ara <- ggplot(gr_curves, aes(x=Tiempo, y=OD600_mean, color = Cepa))+
  geom_line()+
  geom_point()+
  geom_errorbar(aes(ymin = OD600_mean - OD600_sd, 
                ymax = OD600_mean + OD600_sd))+
  facet_wrap(~Cepa)+
  labs(title = 'E. coli growth over time between mutants and WT (WITHOUT ARABINOSE)', 
        y = 'OD600 mean', x = 'Time')+
  scale_color_manual(values = c('WT' = "#E5989B", 
                                'ΔpiPolB+piPolB' = "#acf170",
                                'ΔpiPolB' = "#4ce7ec"))+
  theme_bw()
print(p_sum_sin_ara)
ggsave("results/summary_without_arabinose.png", plot = p_sum_sin_ara, width = 8, height = 4.5)


# --- CON ARABINOSA ---  
#Now we have to plot the Arabinose data. First of all, we have to adapt our data to a "long" dataframe useful in ggplot.

p_con_ara <- ggplot(gr_long_Ara, aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col()+
  facet_wrap(.~Cepa)
print(p_con_ara)
ggsave("results/growth_curves_with_arabinose.png", plot = p_con_ara, width = 8, height = 4.5)

#Now plot individually each phenotype and its replicates:

p_wt_con_ara <- ggplot(subset(gr_long_Ara, Cepa == 'WT'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
  facet_wrap(.~Cepa)
print(p_wt_con_ara)
ggsave("results/curves_WT_with_arabinose.png", plot = p_wt_con_ara, width = 6, height = 4)

p_mut_con_ara <- ggplot(subset(gr_long_Ara, Cepa == 'ΔpiPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
  facet_wrap(.~Cepa)
print(p_mut_con_ara)
ggsave("results/curves_mut_with_arabinose.png", plot = p_mut_con_ara, width = 6, height = 4)

p_comp_con_ara <- ggplot(subset(gr_long_Ara, Cepa == 'ΔpiPolB+piPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
  facet_wrap(.~Cepa)
print(p_comp_con_ara)
ggsave("results/curves_comp_with_arabinose.png", plot = p_comp_con_ara, width = 6, height = 4)

#Now the last plot
p_sum_con_ara <- ggplot(gr_curves_Ara, aes(x=Tiempo, y=OD600_mean, color = Cepa))+
  geom_line()+
  geom_point()+
  geom_errorbar(aes(ymin = OD600_mean - OD600_sd, 
                    ymax = OD600_mean + OD600_sd))+
  facet_wrap(~Cepa)+
  labs(title = 'E. coli growth over time between mutants and WT (WITH ARABINOSE)', 
       y = 'OD600 mean', x = 'Time')+
  scale_color_manual(values = c('WT' = "#E5989B", 
                                'ΔpiPolB+piPolB' = "#acf170",
                                'ΔpiPolB' = "#4ce7ec"))+
  theme_bw()
print(p_sum_con_ara)
ggsave("results/summary_with_arabinose.png", plot = p_sum_con_ara, width = 8, height = 4.5)

# --- COMPARACIÓN DE AMBAS CONDICIONES ---
#First, create the data frame ggplot function needs as argument:
gr_compare<-bind_rows(
  gr_curves %>% select(Tiempo, Cepa, OD600_mean, OD600_sd) %>% mutate(Condition="Whithout Arabinose"),
  gr_curves_Ara %>% select(Tiempo, Cepa, OD600_mean, OD600_sd)%>% mutate(Condition='With Arabinose'))

p_compare <- ggplot(gr_compare, aes(x=Tiempo, y=OD600_mean, color = Cepa))+
  geom_line(linewidth=0.8)+
  geom_point(size=2)+
  geom_errorbar(aes(ymin = OD600_mean - OD600_sd, 
                    ymax = OD600_mean + OD600_sd),width=0.2)+
  facet_grid(Condition~Cepa)+
  labs(title = 'E. coli growth curves: testing Arabinose iPolB induction and phenotype rescue', 
       y = 'OD600 mean', x = 'Time')+
  scale_color_manual(values = c('WT' = "#E5989B", 
                                'ΔpiPolB+piPolB' = "#acf170",
                                'ΔpiPolB' = "#4ce7ec"))+
  theme_bw()
print(p_compare)
ggsave("results/growth_curves_comparison.png", plot = p_compare, width = 9, height = 5.5)

#===TASK3:Curve modelling and parametrization===
# We are going to fit and compare two growth models
#Our data follow a sigmoid behaviour so a simple exponential model doesn´t fit the curve.
#Gompertz is a better model for it. It include a parameter (K) for the maximum growth of bacteria.
# Uso nlsLM() de minpack.lm para ajustar modelos no lineales con mayor estabilidad

# Ajusto el modelo de Gompertz por separado para cada combinación de condición, cepa y réplica
gompertz_fits <- gr_all_long %>%
  group_by(Condition, Cepa, replica) %>%
  summarise(
    model = list({
      # Me quedo con los datos del subgrupo actual (una condición, una cepa y una réplica)
      df_sub <- pick(Tiempo, OD600)
      
      # Calculo valores iniciales razonables a partir de los datos para ayudar a la convergencia
      k_start   <- max(df_sub$OD600, na.rm = TRUE) * 1.05
      mu_start  <- max(diff(df_sub$OD600) / diff(df_sub$Tiempo), na.rm = TRUE)
      mu_start  <- ifelse(is.finite(mu_start) && mu_start > 0, mu_start, 0.2)
      lam_start <- median(df_sub$Tiempo, na.rm = TRUE) * 0.4
      
      # Ajusto la ecuación de Gompertz mediante mínimos cuadrados no lineales (Levenberg-Marquardt)
      nlsLM(
        OD600 ~ K * exp(-exp((mu_max * exp(1) / K) * (lambda_lag - Tiempo) + 1)),
        data = df_sub,
        start = list(K = k_start, mu_max = mu_start, lambda_lag = lam_start),
        lower = c(K = 0, mu_max = 0, lambda_lag = -Inf),
        control = nls.lm.control(maxiter = 500)
      )
    }),
    .groups = "drop"
  ) %>%
  mutate(
    # Extraigo los parámetros estimados y dos métricas para evaluar el ajuste (AIC y RMSE)
    K          = sapply(model, function(m) coef(m)[["K"]]),
    mu_max     = sapply(model, function(m) coef(m)[["mu_max"]]),
    lambda_lag = sapply(model, function(m) coef(m)[["lambda_lag"]]),
    aic        = sapply(model, AIC),
    rmse       = sapply(model, function(m) sqrt(mean(residuals(m)^2)))
  )

# Creo una tabla limpia solo con los parámetros y métricas de ajuste de cada réplica
gompertz_params <- gompertz_fits %>%
  select(Condition, Cepa, replica, K, mu_max, lambda_lag, aic, rmse)

print(gompertz_params)

# Genero predicciones en una rejilla fina de tiempos para dibujar curvas suaves del modelo
gompertz_preds <- gompertz_fits %>%
  rowwise() %>%
  mutate(
    pred_df = list({
      t_grid <- seq(min(gr_all_long$Tiempo), max(gr_all_long$Tiempo), length.out = 100)
      data.frame(
        Tiempo = t_grid,
        OD600_pred = predict(model, newdata = data.frame(Tiempo = t_grid))
      )
    })
  ) %>%
  ungroup() %>%
  select(Condition, Cepa, replica, pred_df) %>%
  unnest(pred_df)

# Represento los puntos observados junto con la curva ajustada por Gompertz en cada panel
p_gompertz_fit <- ggplot(gr_all_long, aes(x = Tiempo, y = OD600, color = replica)) +
  geom_point(size = 1.8, alpha = 0.8) +
  geom_line(data = gompertz_preds, aes(y = OD600_pred), linewidth = 0.8) +
  facet_grid(Condition ~ Cepa) +
  labs(
    title = "Gompertz model fit across strains, conditions, and replicates",
    x = "Time",
    y = "OD600"
  ) +
  theme_bw()

print(p_gompertz_fit)
ggsave("results/gompertz_model_fit.png", plot = p_gompertz_fit, width = 9, height = 5.5)

# Extraigo los valores ajustados y los residuos de cada modelo para comprobar si hay sesgos
gompertz_resids <- gompertz_fits %>%
  rowwise() %>%
  mutate(
    res_df = list(data.frame(
      fitted = fitted(model),
      resid  = residuals(model)
    ))
  ) %>%
  ungroup() %>%
  select(Condition, Cepa, replica, res_df) %>%
  unnest(res_df)

# Grafico residuos frente a valores ajustados; lo ideal es que se repartan en torno a 0 sin patrón claro
p_gompertz_resids <- ggplot(gompertz_resids, aes(x = fitted, y = resid)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_point(alpha = 0.7) +
  facet_grid(Condition ~ Cepa) +
  labs(
    title = "Gompertz model residuals vs. fitted values",
    x = "Fitted OD600",
    y = "Residuals"
  ) +
  theme_bw()

print(p_gompertz_resids)
ggsave("results/gompertz_residuals.png", plot = p_gompertz_resids, width = 9, height = 5.5)

# Segundo modelo: ajusto un modelo logístico con nlsLM() para tener otra alternativa
# sigmoidea frente a Gompertz. A diferencia de Gompertz (asimétrico), la curva logística
# es simétrica respecto a su punto de inflexión (xmid), donde alcanza la mitad de Asym.
logistic_fits <- gr_all_long %>%
  group_by(Condition, Cepa, replica) %>%
  summarise(
    model = list({
      # Me quedo con los datos del subgrupo actual usando pick() (sintaxis actual de dplyr)
      df_sub <- pick(Tiempo, OD600)
      
      # Calculo valores iniciales razonables a partir de los datos para facilitar la convergencia
      asym_start <- max(df_sub$OD600, na.rm = TRUE) * 1.05
      half_od    <- asym_start / 2
      xmid_start <- df_sub$Tiempo[which.min(abs(df_sub$OD600 - half_od))]
      if (length(xmid_start) == 0 || is.na(xmid_start)) {
        xmid_start <- median(df_sub$Tiempo, na.rm = TRUE)
      }
      scal_start <- 0.5
      
      # Ajusto la curva logística por mínimos cuadrados no lineales con Levenberg-Marquardt
      nlsLM(
        OD600 ~ Asym / (1 + exp((xmid - Tiempo) / scal)),
        data = df_sub,
        start = list(Asym = asym_start, xmid = xmid_start, scal = scal_start),
        lower = c(Asym = 0, xmid = -Inf, scal = 1e-4),
        control = nls.lm.control(maxiter = 500)
      )
    }),
    .groups = "drop"
  ) %>%
  mutate(
    # Extraigo los parámetros estimados y las métricas AIC y RMSE de cada réplica
    Asym = sapply(model, function(m) coef(m)[["Asym"]]),
    xmid = sapply(model, function(m) coef(m)[["xmid"]]),
    scal = sapply(model, function(m) coef(m)[["scal"]]),
    aic  = sapply(model, AIC),
    rmse = sapply(model, function(m) sqrt(mean(residuals(m)^2)))
  )

# Creo una tabla limpia con los parámetros y métricas del modelo logístico
logistic_params <- logistic_fits %>%
  select(Condition, Cepa, replica, Asym, xmid, scal, aic, rmse)

print(logistic_params)

# Genero predicciones en una rejilla fina de tiempos para dibujar curvas suaves
logistic_preds <- logistic_fits %>%
  rowwise() %>%
  mutate(
    pred_df = list({
      t_grid <- seq(min(gr_all_long$Tiempo), max(gr_all_long$Tiempo), length.out = 100)
      data.frame(
        Tiempo = t_grid,
        OD600_pred = predict(model, newdata = data.frame(Tiempo = t_grid))
      )
    })
  ) %>%
  ungroup() %>%
  select(Condition, Cepa, replica, pred_df) %>%
  unnest(pred_df)

# Represento los puntos observados junto con las curvas ajustadas del modelo logístico
p_logistic_fit <- ggplot(gr_all_long, aes(x = Tiempo, y = OD600, color = replica)) +
  geom_point(size = 1.8, alpha = 0.8) +
  geom_line(data = logistic_preds, aes(y = OD600_pred), linewidth = 0.8) +
  facet_grid(Condition ~ Cepa) +
  labs(
    title = "Logistic model fit across strains, conditions, and replicates",
    x = "Time",
    y = "OD600"
  ) +
  theme_bw()

print(p_logistic_fit)
ggsave("results/logistic_model_fit.png", plot = p_logistic_fit, width = 9, height = 5.5)

# Extraigo valores ajustados y residuos del modelo logístico para revisar su ajuste
logistic_resids <- logistic_fits %>%
  rowwise() %>%
  mutate(
    res_df = list(data.frame(
      fitted = fitted(model),
      resid  = residuals(model)
    ))
  ) %>%
  ungroup() %>%
  select(Condition, Cepa, replica, res_df) %>%
  unnest(res_df)

# Grafico residuos frente a valores ajustados para comprobar que no haya sesgos claros
p_logistic_resids <- ggplot(logistic_resids, aes(x = fitted, y = resid)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_point(alpha = 0.7) +
  facet_grid(Condition ~ Cepa) +
  labs(
    title = "Logistic model residuals vs. fitted values",
    x = "Fitted OD600",
    y = "Residuals"
  ) +
  theme_bw()

print(p_logistic_resids)
ggsave("results/logistic_residuals.png", plot = p_logistic_resids, width = 9, height = 5.5)

# Comparo Gompertz y Logístico usando AIC y RMSE medios (valores menores indican mejor ajuste)
model_comparison <- bind_rows(
  gompertz_params %>% mutate(Model = "Gompertz") %>% select(Model, Condition, Cepa, replica, aic, rmse),
  logistic_params %>% mutate(Model = "Logistic") %>% select(Model, Condition, Cepa, replica, aic, rmse)
) %>%
  group_by(Model) %>%
  summarise(
    mean_AIC  = mean(aic, na.rm = TRUE),
    mean_RMSE = mean(rmse, na.rm = TRUE),
    .groups = "drop"
  )

print(model_comparison)

# Nota de decisión: comparo mean_AIC y mean_RMSE entre ambos modelos sigmoideos;
# elijo el que presente menor AIC/RMSE medio (o menor sesgo en residuos) como modelo
# principal para calcular parámetros biológicos en la siguiente fase.

# Tras comparar Gompertz y Logístico, el modelo logístico obtiene un mean_AIC menor
# (-23.4 vs. -17.8) y un mean_RMSE menor (0.0649 vs. 0.0825), por lo que lo elijo
# como modelo de referencia para el análisis posterior de los parámetros de crecimiento.

# Resumen final de la Task 3: calculo media y desviación típica de los parámetros del
# modelo logístico (modelo elegido) por condición y cepa para tenerlos listos para interpretar.
logistic_summary <- logistic_params %>%
  group_by(Condition, Cepa) %>%
  summarise(
    mean_Asym = mean(Asym, na.rm = TRUE),
    sd_Asym   = sd(Asym, na.rm = TRUE),
    mean_xmid = mean(xmid, na.rm = TRUE),
    sd_xmid   = sd(xmid, na.rm = TRUE),
    mean_scal = mean(scal, na.rm = TRUE),
    sd_scal   = sd(scal, na.rm = TRUE),
    .groups = "drop"
  )

print(logistic_summary)

# Conclusiones del modelo logístico:
# - Asym (máximo): WT crece más (~3.21-3.31), ΔpiPolB cae (~2.43-2.46) y ΔpiPolB+piPolB
# se recupera con arabinosa (~3.07) pero no sin ella (~2.50).
# - xmid (tiempo medio): WT es más rápido (~4.50-4.67) que ΔpiPolB (~5.14-5.19);
#   ΔpiPolB+piPolB se acerca a WT con arabinosa (~4.80) y queda cerca de ΔpiPolB sin ella (~5.18).
# - scal (escala): muy estable entre grupos (~0.95-1.11).

#===TASK 4: Model analysis===
# Usando el modelo logístico elegido en la Task 3, calculo el tiempo de duplicación,
# comparo los parámetros entre cepas y condiciones y hago test estadísticos básicos
# para responder a las preguntas del proyecto.

# 1. Cálculo del tiempo de duplicación (doubling time) en cada réplica
# En el modelo logístico, la tasa máxima de crecimiento exponencial es 1 / scal,
# por lo que el tiempo de duplicación es log(2) / (1 / scal) = log(2) * scal.
logistic_analysis <- logistic_params %>%
  mutate(
    mu_max        = 1 / scal,
    doubling_time = log(2) * scal
  )

print(logistic_analysis)

# Calculo la media y desviación típica de los parámetros y del doubling_time por grupo
task4_summary <- logistic_analysis %>%
  group_by(Condition, Cepa) %>%
  summarise(
    mean_Asym = mean(Asym, na.rm = TRUE),
    sd_Asym   = sd(Asym, na.rm = TRUE),
    mean_xmid = mean(xmid, na.rm = TRUE),
    sd_xmid   = sd(xmid, na.rm = TRUE),
    mean_td   = mean(doubling_time, na.rm = TRUE),
    sd_td     = sd(doubling_time, na.rm = TRUE),
    .groups   = "drop"
  )

print(task4_summary)

# 2. Gráficos sencillos para comparar Asym, xmid y doubling_time entre cepas y condiciones

# Gráfico 1: Crecimiento máximo (Asym) por cepa y condición
p_asym_box <- ggplot(logistic_analysis, aes(x = Cepa, y = Asym, fill = Condition)) +
  geom_boxplot() +
  labs(
    title = "Maximum growth (Asym) by strain and condition",
    x = "Strain",
    y = "Asym (OD600)"
  ) +
  theme_bw()

print(p_asym_box)
ggsave("results/boxplot_asym.png", plot = p_asym_box, width = 8, height = 5)

# Gráfico 2: Tiempo al punto medio (xmid) por cepa y condición
p_xmid_box <- ggplot(logistic_analysis, aes(x = Cepa, y = xmid, fill = Condition)) +
  geom_boxplot() +
  labs(
    title = "Midpoint time (xmid) by strain and condition",
    x = "Strain",
    y = "xmid (hours)"
  ) +
  theme_bw()

print(p_xmid_box)
ggsave("results/boxplot_xmid.png", plot = p_xmid_box, width = 8, height = 5)

# Gráfico 3: Tiempo de duplicación (doubling time) por cepa y condición
p_td_box <- ggplot(logistic_analysis, aes(x = Cepa, y = doubling_time, fill = Condition)) +
  geom_boxplot() +
  labs(
    title = "Doubling time by strain and condition",
    x = "Strain",
    y = "Doubling time (hours)"
  ) +
  theme_bw()

print(p_td_box)
ggsave("results/boxplot_doubling_time.png", plot = p_td_box, width = 8, height = 5)

# 3. Comparación estadística entre cepas (WT, ΔpiPolB, ΔpiPolB+piPolB) con ANOVA y Tukey
# Primero separo los datos en dos tablas: sin arabinosa y con arabinosa
sin_ara <- logistic_analysis %>% filter(Condition == "Without Arabinose")
con_ara <- logistic_analysis %>% filter(Condition == "With Arabinose")

# ANOVA y Tukey SIN arabinosa
aov_asym_sin <- aov(Asym ~ Cepa, data = sin_ara)
summary(aov_asym_sin)
TukeyHSD(aov_asym_sin)

aov_xmid_sin <- aov(xmid ~ Cepa, data = sin_ara)
summary(aov_xmid_sin)
TukeyHSD(aov_xmid_sin)

aov_td_sin <- aov(doubling_time ~ Cepa, data = sin_ara)
summary(aov_td_sin)
TukeyHSD(aov_td_sin)

# ANOVA y Tukey CON arabinosa
aov_asym_con <- aov(Asym ~ Cepa, data = con_ara)
summary(aov_asym_con)
TukeyHSD(aov_asym_con)

aov_xmid_con <- aov(xmid ~ Cepa, data = con_ara)
summary(aov_xmid_con)
TukeyHSD(aov_xmid_con)

aov_td_con <- aov(doubling_time ~ Cepa, data = con_ara)
summary(aov_td_con)
TukeyHSD(aov_td_con)

# 4. Efecto de la arabinosa dentro de cada cepa usando t-test (With vs Without Arabinose)
t.test(Asym ~ Condition, data = subset(logistic_analysis, Cepa == "WT"))
t.test(Asym ~ Condition, data = subset(logistic_analysis, Cepa == "ΔpiPolB"))
t.test(Asym ~ Condition, data = subset(logistic_analysis, Cepa == "ΔpiPolB+piPolB"))

t.test(doubling_time ~ Condition, data = subset(logistic_analysis, Cepa == "WT"))
t.test(doubling_time ~ Condition, data = subset(logistic_analysis, Cepa == "ΔpiPolB"))
t.test(doubling_time ~ Condition, data = subset(logistic_analysis, Cepa == "ΔpiPolB+piPolB"))

#=== NOTAS PARA LAS PREGUNTAS (LUEGO REDACTAR BIEN) ===

# 1. Is bacterial growth affected by the absence of piPolB?
# Si, baja bastante el crecimiento maximo (Asym) respecto a WT:
# sin ara: 3.31 vs 2.46 (p = 0.00006)
# con ara: 3.21 vs 2.43 (p = 0.00049)
# Tambien tarda mas en llegar a la mitad (xmid) sin ara: 4.50 h vs 5.19 h (p = 0.0047)

# 2. Does piPolB expression recover previous growth level?
# Si, al poner arabinosa en ΔpiPolB+piPolB sube Asym de 2.50 a 3.07 (t-test p = 0.0123)
# y ya no hay diferencias significativas con WT (3.07 vs 3.21, p = 0.56; xmid: 4.80 vs 4.67, p = 0.88)

# 3. Does the presence of arabinose inducer affect growth levels?
# Por si sola no afecta: en WT (p = 0.467) y en ΔpiPolB (p = 0.768) da igual poner ara o no.
# Solo cambia en ΔpiPolB+piPolB (p = 0.0123) porque activa el plasmido.

# 4. How is doubling time (quantitatively) affected by the loss of piPolB? And by piPolB recovery?
# Practicamente no cambia en ningun grupo (todo entre 0.66 y 0.77 h, unos 40-46 min):
# sin ara: WT = 0.766 h, ΔpiPolB = 0.690 h, ΔpiPolB+piPolB = 0.676 h (ANOVA p = 0.091, ns)
# con ara: WT = 0.756 h, ΔpiPolB = 0.661 h, ΔpiPolB+piPolB = 0.713 h (ANOVA p = 0.156, ns)
# t-test con vs sin ara tampoco sale nada significativo (p > 0.40 en todas)
# O sea, afecta al crecimiento final (Asym) y al retraso (xmid), pero no al doubling time.
