# ============================================================
# MÉMOIRE — KRIGEAGE ET MODÉLISATION DES TAUX DE MORTALITÉ
# Ndeye Ndakhata Dione — UGB Saint-Louis
# Code R complet — Version finale nettoyée
# ============================================================
set.seed(123)

# ============================================================
# SECTION 0 — LIBRAIRIES
# ============================================================

library(dplyr)
library(ggplot2)
library(tidyr)
library(reshape2)
library(forecast)
library(StMoMo)
library(reshape2)
library(DiceKriging)
# ============================================================
# SECTION 1 — CHARGEMENT ET PRÉPARATION DES DONNÉES
# ============================================================

data <- read.table("C:/Users/ndeye/Downloads/Mx_1x1.txt",
                   header = TRUE,
                   skip = 2)
str(data)
head(data)
library(dplyr)

data <- data %>%
  mutate(
    Age = as.numeric(Age),
    Female = as.numeric(Female),
    Male = as.numeric(Male)
  )
str(data)
summary(data)

library(dplyr)

data <- data %>%
  mutate(
    Age = as.numeric(Age),
    Female = as.numeric(Female),
    Male = as.numeric(Male)
  )
# Filtrage : âges 45-90, années 2005-2018, taux valides
data_filtered <- data %>%
  filter(
    !is.na(Age),
    !is.na(Male),
    Age >= 45,
    Age <= 90,
    Year >= 2005,
    Year <= 2018,
    Male > 0,
    Male < 1
  ) %>%
  mutate(
    log_mort = log(Male)
  )

# Vérification
dim(data_filtered)
range(data_filtered$Age)
range(data_filtered$Year)
summary(data_filtered$Male)
summary(data_filtered$log_mort)

# Échantillons train / test
train_data <- data_filtered %>% filter(Year <= 2013)
test_data  <- data_filtered %>% filter(Year >= 2014)
dim(train_data)
dim(test_data)

# ============================================================
# SECTION 2 — ANALYSE EXPLORATOIRE
# ============================================================

# --- tableau de resume  ---
library(dplyr)

table_resume <- data.frame(
  Quantite = c(
    "Population étudiée",
    "Variable modélisée",
    "Âges retenus",
    "Années retenues",
    "Nombre total d'observations",
    "Nombre d'observations d'apprentissage",
    "Nombre d'observations de test",
    "Taux masculin minimal",
    "Taux masculin maximal",
    "Log-mortalité minimale",
    "Log-mortalité maximale"
  ),
  Valeur = c(
    "Hommes",
    "log(Male)",
    paste0(min(data_filtered$Age), " à ", max(data_filtered$Age)),
    paste0(min(data_filtered$Year), " à ", max(data_filtered$Year)),
    nrow(data_filtered),
    nrow(train_data),
    nrow(test_data),
    round(min(data_filtered$Male), 6),
    round(max(data_filtered$Male), 6),
    round(min(data_filtered$log_mort), 3),
    round(max(data_filtered$log_mort), 3)
  )
)

table_resume
write.csv(table_resume,
          "table_resume_donnees.csv",
          row.names = FALSE)
head(data_filtered)
summary(data_filtered)
# =========================================================
# Surface globale observée de log-mortalité
# =========================================================

p_surface <- ggplot(data_filtered,
                    aes(x = Year,
                        y = Age,
                        fill = log_mort)) +
  geom_tile() +
  scale_fill_viridis_c(name = "log-mortalité") +
  labs(
    title = "Surface observée de log-mortalité",
    x = "Année",
    y = "Âge"
  ) +
  theme_minimal(base_size = 14)

p_surface

ggsave("surface_obs.png",
       plot = p_surface,
       width = 10,
       height = 7,
       dpi = 300)


# =========================================================
# Profils temporels de log-mortalité pour quelques âges
# =========================================================

ages_selection <- c(50, 65, 75, 85)

data_age_profiles <- data_filtered %>%
  filter(Age %in% ages_selection)

p_profiles_age <- ggplot(data_age_profiles,
                         aes(x = Year,
                             y = log_mort,
                             color = factor(Age),
                             group = Age)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Profils temporels de log-mortalité selon l'âge",
    x = "Année",
    y = "Log-mortalité",
    color = "Âge"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_profiles_age

ggsave("profils_temporels_age.png",
       plot = p_profiles_age,
       width = 10,
       height = 7,
       dpi = 300)
# =========================================================
# Profils de log-mortalité selon l'âge pour quelques années
# =========================================================

years_selection <- c(2005, 2010, 2014, 2018)

data_year_profiles <- data_filtered %>%
  filter(Year %in% years_selection)

p_profiles_year <- ggplot(data_year_profiles,
                          aes(x = Age,
                              y = log_mort,
                              color = factor(Year),
                              group = Year)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  labs(
    title = "Profils de log-mortalité selon l'âge",
    x = "Âge",
    y = "Log-mortalité",
    color = "Année"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_profiles_year

ggsave("profils_age_annee.png",
       plot = p_profiles_year,
       width = 10,
       height = 7,
       dpi = 300)
# =========================================================
# Analyse de la variabilité de la log-mortalité selon l'âge
# =========================================================


variance_age <- data_filtered %>%
  group_by(Age) %>%
  summarise(
    sd_log_mort = sd(log_mort)
  )

p_variance_age <- ggplot(variance_age,
                         aes(x = Age,
                             y = sd_log_mort)) +
  geom_line(linewidth = 1.2,
            color = "blue") +
  geom_point(size = 2,
             color = "blue") +
  labs(
    title = "Variabilité de la log-mortalité selon l'âge",
    x = "Âge",
    y = "Écart-type de la log-mortalité"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_variance_age

ggsave("variance_age.png",
       plot = p_variance_age,
       width = 10,
       height = 7,
       dpi = 300)


# =========================================================
# Préparation de la matrice Lee-Carter
# =========================================================


lc_matrix <- acast(data_filtered,
                   Age ~ Year,
                   value.var = "log_mort")

dim(lc_matrix)

# =========================================================
# Estimation des composantes Lee-Carter
# =========================================================

ax <- rowMeans(lc_matrix)

lc_centered <- lc_matrix - ax

svd_lc <- svd(lc_centered)

bx_raw <- svd_lc$u[,1]

kt_raw <- svd_lc$d[1] * svd_lc$v[,1]

# =========================================================
# Contraintes d'identifiabilité
# =========================================================

bx <- bx_raw / sum(bx_raw)

kt <- kt_raw * sum(bx_raw)

# =========================================================
# Vérification des dimensions
# =========================================================

length(ax)
length(bx)
length(kt)

# =========================================================
# Composante ax du modèle Lee-Carter
# =========================================================

df_ax <- data.frame(
  Age = sort(unique(data_filtered$Age)),
  ax = ax
)

p_ax <- ggplot(df_ax,
               aes(x = Age,
                   y = ax)) +
  geom_line(linewidth = 1.2,
            color = "blue") +
  labs(
    title = expression(paste("Composante ", a[x])),
    x = "Âge",
    y = expression(a[x])
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_ax

ggsave("ax_lc.png",
       plot = p_ax,
       width = 8,
       height = 6,
       dpi = 300)
# =========================================================
# Composante bx du modèle Lee-Carter
# =========================================================

df_bx <- data.frame(
  Age = sort(unique(data_filtered$Age)),
  bx = bx
)

p_bx <- ggplot(df_bx,
               aes(x = Age,
                   y = bx)) +
  geom_line(linewidth = 1.2,
            color = "red") +
  labs(
    title = expression(paste("Composante ", b[x])),
    x = "Âge",
    y = expression(b[x])
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_bx

ggsave("bx_lc.png",
       plot = p_bx,
       width = 8,
       height = 6,
       dpi = 300)

# =========================================================
# Composante kt du modèle Lee-Carter
# =========================================================

df_kt <- data.frame(
  Year = sort(unique(data_filtered$Year)),
  kt = kt
)

p_kt <- ggplot(df_kt,
               aes(x = Year,
                   y = kt)) +
  geom_line(linewidth = 1.2,
            color = "darkgreen") +
  geom_point(size = 2,
             color = "darkgreen") +
  labs(
    title = expression(paste("Composante ", k[t])),
    x = "Année",
    y = expression(k[t])
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_kt

ggsave("kt_lc.png",
       plot = p_kt,
       width = 8,
       height = 6,
       dpi = 300)

# =========================================================
# Reconstruction de la surface Lee-Carter
# =========================================================

ages <- sort(unique(data_filtered$Age))
years <- sort(unique(data_filtered$Year))

lc_fitted <- matrix(NA,
                    nrow = length(ages),
                    ncol = length(years))

for(i in 1:length(ages)) {
  for(j in 1:length(years)) {
    
    lc_fitted[i,j] <- ax[i] + bx[i] * kt[j]
    
  }
}

rownames(lc_fitted) <- ages
colnames(lc_fitted) <- years
# =========================================================
# Transformation en format data.frame
# =========================================================

df_lc_surface <- expand.grid(
  Age = ages,
  Year = years
)

df_lc_surface$lc_fit <- as.vector(lc_fitted)
# =========================================================
# Surface estimée par Lee-Carter
# =========================================================

p_surface_lc <- ggplot(df_lc_surface,
                       aes(x = Year,
                           y = Age,
                           fill = lc_fit)) +
  geom_tile() +
  scale_fill_viridis_c(name = "LC") +
  labs(
    title = "Surface estimée par Lee-Carter",
    x = "Année",
    y = "Âge"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_surface_lc

ggsave("surface_lc.png",
       plot = p_surface_lc,
       width = 10,
       height = 7,
       dpi = 300)

# =========================================================
# Différence entre surface observée et surface Lee-Carter
# =========================================================

df_compare_lc <- data_filtered %>%
  left_join(df_lc_surface,
            by = c("Age", "Year")) %>%
  mutate(
    residual_lc = log_mort - lc_fit
  )

# Vérification des résidus Lee-Carter
summary(df_compare_lc$residual_lc)
sum(is.na(df_compare_lc$residual_lc))
head(df_compare_lc)
# =========================================================
# Différence observé - Lee-Carter
# =========================================================

df_compare_lc <- data_filtered %>%
  left_join(df_lc_surface, by = c("Age", "Year")) %>%
  mutate(
    residual_lc = log_mort - lc_fit
  )

p_res_lc <- ggplot(df_compare_lc,
                   aes(x = Year,
                       y = Age,
                       fill = residual_lc)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    name = "Obs - LC",
    na.value = "grey80"
  ) +
  labs(
    title = "Différence entre la surface observée et Lee-Carter",
    x = "Année",
    y = "Âge"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_res_lc

ggsave("difference_surface_lc.png",
       plot = p_res_lc,
       width = 10,
       height = 7,
       dpi = 300)
summary(df_lc_surface$lc_fit)
summary(df_compare_lc$residual_lc)
sum(is.na(df_compare_lc$lc_fit))

# =========================================================
# Surface des résidus Lee-Carter
# =========================================================

p_res_lc <- ggplot(df_compare_lc,
                   aes(x = Year,
                       y = Age,
                       fill = residual_lc)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue",
                       mid = "white",
                       high = "red",
                       midpoint = 0,
                       name = "Résidus") +
  labs(
    title = "Résidus du modèle Lee-Carter",
    x = "Année",
    y = "Âge"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_res_lc

ggsave("residus_lc.png",
       plot = p_res_lc,
       width = 10,
       height = 7,
       dpi = 300)


# =========================================================
# Données observées et LC
# =========================================================

df_compare_plot <- data_filtered %>%
  left_join(df_lc_surface,
            by = c("Age", "Year"))

# =========================================================
# Slices temporelles LC vs observé
# =========================================================

ages_selection <- c(50, 65, 75, 85)

df_slices_time <- df_compare_plot %>%
  filter(Age %in% ages_selection)

p_slices_time_lc <- ggplot(df_slices_time,
                           aes(x = Year)) +
  
  geom_line(aes(y = log_mort,
                color = "Observé"),
            linewidth = 1.2) +
  
  geom_line(aes(y = lc_fit,
                color = "Lee-Carter"),
            linewidth = 1.2,
            linetype = "dashed") +
  
  facet_wrap(~Age,
             scales = "free_y") +
  
  labs(
    title = "Profils temporels : observé vs Lee-Carter",
    x = "Année",
    y = "Log-mortalité",
    color = ""
  ) +
  
  theme_minimal(base_size = 14)

p_slices_time_lc

ggsave("slices_temporels_lc.png",
       plot = p_slices_time_lc,
       width = 12,
       height = 8,
       dpi = 300)

# =========================================================
# Slices selon l'âge : observé vs Lee-Carter
# =========================================================

years_selection <- c(2005, 2010, 2014, 2018)

df_slices_age <- df_compare_plot %>%
  filter(Year %in% years_selection)

p_slices_age_lc <- ggplot(df_slices_age,
                          aes(x = Age)) +
  
  geom_line(aes(y = log_mort,
                color = "Observé"),
            linewidth = 1.2) +
  
  geom_line(aes(y = lc_fit,
                color = "Lee-Carter"),
            linewidth = 1.2,
            linetype = "dashed") +
  
  facet_wrap(~Year,
             scales = "free_y") +
  
  labs(
    title = "Profils selon l'âge : observé vs Lee-Carter",
    x = "Âge",
    y = "Log-mortalité",
    color = ""
  ) +
  
  theme_minimal(base_size = 14)

p_slices_age_lc

ggsave("slices_age_lc.png",
       plot = p_slices_age_lc,
       width = 12,
       height = 8,
       dpi = 300)

# =========================================================
# Calcul des métriques Lee-Carter
# =========================================================

rmse_lc <- sqrt(mean(df_compare_lc$residual_lc^2))

mae_lc <- mean(abs(df_compare_lc$residual_lc))

metrics_lc <- data.frame(
  Modele = "Lee-Carter",
  RMSE = rmse_lc,
  MAE = mae_lc
)

metrics_lc
# =========================================================
# Histogramme des résidus Lee-Carter
# =========================================================

p_hist_lc <- ggplot(df_compare_lc,
                    aes(x = residual_lc)) +
  
  geom_histogram(
    bins = 30,
    fill = "skyblue",
    color = "black"
  ) +
  
  labs(
    title = "Histogramme des résidus Lee-Carter",
    x = "Résidus",
    y = "Fréquence"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_hist_lc

ggsave("hist_residus_lc.png",
       plot = p_hist_lc,
       width = 8,
       height = 6,
       dpi = 300)

# =========================================================
# QQ-plot des résidus Lee-Carter
# =========================================================

p_qq_lc <- ggplot(df_compare_lc,
                  aes(sample = residual_lc)) +
  
  stat_qq(color = "darkblue") +
  
  stat_qq_line(color = "red",
               linewidth = 1) +
  
  labs(
    title = "QQ-plot des résidus Lee-Carter"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_qq_lc

ggsave("qqplot_residus_lc.png",
       plot = p_qq_lc,
       width = 8,
       height = 6,
       dpi = 300)

# =========================================================
# Métriques prédictives Lee-Carter sur l'ensemble test
# =========================================================


# Données train et test
train_lc <- data_filtered %>% filter(Year <= 2013)
test_lc  <- data_filtered %>% filter(Year >= 2014)

# Matrice train : Age x Year
lc_train_matrix <- acast(train_lc,
                         Age ~ Year,
                         value.var = "log_mort")

ages_train <- as.numeric(rownames(lc_train_matrix))
years_train <- as.numeric(colnames(lc_train_matrix))

# Estimation LC sur train
ax_train <- rowMeans(lc_train_matrix)

lc_centered_train <- lc_train_matrix - ax_train

svd_train <- svd(lc_centered_train)

bx_raw_train <- svd_train$u[, 1]
kt_raw_train <- svd_train$d[1] * svd_train$v[, 1]

# Contraintes d'identifiabilité
bx_train <- bx_raw_train / sum(bx_raw_train)
kt_train <- kt_raw_train * sum(bx_raw_train)

# Prévision de kt par tendance linéaire
df_kt_train <- data.frame(
  Year = years_train,
  kt = kt_train
)

fit_kt <- lm(kt ~ Year, data = df_kt_train)

years_test <- sort(unique(test_lc$Year))

kt_pred <- predict(fit_kt,
                   newdata = data.frame(Year = years_test))

# Surface prédite LC sur test
df_lc_pred_test <- expand.grid(
  Age = ages_train,
  Year = years_test
)

df_lc_pred_test <- df_lc_pred_test %>%
  mutate(
    ax = ax_train[match(Age, ages_train)],
    bx = bx_train[match(Age, ages_train)],
    kt_pred = kt_pred[match(Year, years_test)],
    pred_lc = ax + bx * kt_pred
  )

# Comparaison observé / prédit sur test
df_lc_test_compare <- test_lc %>%
  left_join(df_lc_pred_test,
            by = c("Age", "Year")) %>%
  mutate(
    residual_lc_test = log_mort - pred_lc
  )

# RMSE et MAE sur test
rmse_lc_test <- sqrt(mean(df_lc_test_compare$residual_lc_test^2))
mae_lc_test  <- mean(abs(df_lc_test_compare$residual_lc_test))

# Variance prédictive approximée à partir des résidus train
df_lc_train_fit <- expand.grid(
  Age = ages_train,
  Year = years_train
) %>%
  mutate(
    ax = ax_train[match(Age, ages_train)],
    bx = bx_train[match(Age, ages_train)],
    kt = kt_train[match(Year, years_train)],
    fitted_lc = ax + bx * kt
  )

df_lc_train_compare <- train_lc %>%
  left_join(df_lc_train_fit,
            by = c("Age", "Year")) %>%
  mutate(
    residual_train = log_mort - fitted_lc
  )

sigma_lc <- sd(df_lc_train_compare$residual_train)

# LogScore gaussien
logscore_lc_test <- mean(
  0.5 * log(2 * pi * sigma_lc^2) +
    (df_lc_test_compare$residual_lc_test^2) / (2 * sigma_lc^2)
)

# CRPS gaussien
crps_norm <- function(y, mu, sigma) {
  z <- (y - mu) / sigma
  sigma * (z * (2 * pnorm(z) - 1) +
             2 * dnorm(z) -
             1 / sqrt(pi))
}

crps_lc_test <- mean(
  crps_norm(
    y = df_lc_test_compare$log_mort,
    mu = df_lc_test_compare$pred_lc,
    sigma = sigma_lc
  )
)

# Tableau final LC
metrics_lc_test <- data.frame(
  Modele = "Lee-Carter",
  RMSE = rmse_lc_test,
  MAE = mae_lc_test,
  LogScore = logscore_lc_test,
  CRPS = crps_lc_test
)

metrics_lc_test

# =========================================================
# Variance expliquée par les composantes SVD
# =========================================================

# Valeurs singulières
singular_values <- svd_lc$d

# Variance expliquée
variance_explained <- singular_values^2 /
  sum(singular_values^2)

# Tableau variance expliquée
df_variance_lc <- data.frame(
  Composante = 1:length(variance_explained),
  Variance = variance_explained,
  Variance_cumulee = cumsum(variance_explained)
)

head(df_variance_lc)

# =========================================================
# Scree plot Lee-Carter
# =========================================================

library(ggplot2)

p_scree_lc <- ggplot(df_variance_lc,
                     aes(x = Composante,
                         y = Variance)) +
  
  geom_line(color = "darkblue",
            linewidth = 1.2) +
  
  geom_point(color = "darkblue",
             size = 2) +
  
  labs(
    title = "Variance expliquée par les composantes SVD",
    x = "Composante",
    y = "Proportion de variance expliquée"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_scree_lc

ggsave("screeplot_lc.png",
       plot = p_scree_lc,
       width = 8,
       height = 6,
       dpi = 300)

# =========================================================
# Variance expliquée par la première composante
# =========================================================

variance_pc1 <- variance_explained[1]

variance_pc1

# =========================================================
# Rolling backtest Lee-Carter : fenêtre 2005-2012
# Test : 2013-2018
# =========================================================

# Sous-échantillon train
train_2012 <- subset(data_filtered,
                     Year <= 2012)

# Sous-échantillon test
test_2012 <- subset(data_filtered,
                    Year >= 2013)

# Matrice LC train
lc_matrix_2012 <- reshape2::acast(
  train_2012,
  Age ~ Year,
  value.var = "log_mort"
)

# SVD
svd_2012 <- svd(
  lc_matrix_2012 -
    rowMeans(lc_matrix_2012)
)

# Composantes LC
ax_2012 <- rowMeans(lc_matrix_2012)

bx_2012 <- svd_2012$u[,1]
kt_2012 <- svd_2012$d[1] * svd_2012$v[,1]

# Contraintes
bx_2012 <- bx_2012 / sum(bx_2012)
kt_2012 <- kt_2012 * sum(bx_2012)

kt_2012 <- kt_2012 - mean(kt_2012)
ax_2012 <- ax_2012 + bx_2012 * mean(kt_2012)

# Projection ARIMA sur kt
library(forecast)

fit_arima_2012 <- auto.arima(kt_2012)

forecast_kt_2012 <- forecast(
  fit_arima_2012,
  h = length(unique(test_2012$Year))
)

kt_future_2012 <- as.numeric(
  forecast_kt_2012$mean
)

# Reconstruction surface prédite
years_test_2012 <- sort(unique(test_2012$Year))
ages_test_2012 <- sort(unique(test_2012$Age))

pred_matrix_2012 <- outer(
  bx_2012,
  kt_future_2012
)

pred_matrix_2012 <- pred_matrix_2012 + ax_2012

# Dataframe prédictions
df_pred_2012 <- expand.grid(
  Age = ages_test_2012,
  Year = years_test_2012
)

df_pred_2012$pred_lc <- as.vector(pred_matrix_2012)

# Fusion avec observations
df_eval_2012 <- merge(
  test_2012,
  df_pred_2012,
  by = c("Age","Year")
)

# Résidus
df_eval_2012$residual <- df_eval_2012$log_mort -
  df_eval_2012$pred_lc

# RMSE
rmse_2012 <- sqrt(
  mean(df_eval_2012$residual^2)
)

# MAE
mae_2012 <- mean(
  abs(df_eval_2012$residual)
)

rmse_2012
mae_2012


# =========================================================
# Rolling backtest Lee-Carter
# Fenêtres demandées par le professeur
# =========================================================

rolling_lc <- function(train_start, train_end, test_start, test_end) {
  
  train_bt <- data_filtered %>%
    filter(Year >= train_start, Year <= train_end)
  
  test_bt <- data_filtered %>%
    filter(Year >= test_start, Year <= test_end)
  
  lc_matrix_bt <- acast(train_bt,
                        Age ~ Year,
                        value.var = "log_mort")
  
  ax_bt <- rowMeans(lc_matrix_bt)
  lc_centered_bt <- lc_matrix_bt - ax_bt
  
  svd_bt <- svd(lc_centered_bt)
  
  bx_bt <- svd_bt$u[, 1]
  kt_bt <- svd_bt$d[1] * svd_bt$v[, 1]
  
  bx_bt <- bx_bt / sum(bx_bt)
  kt_bt <- kt_bt * sum(bx_bt)
  
  fit_kt_bt <- auto.arima(kt_bt)
  
  years_test_bt <- sort(unique(test_bt$Year))
  ages_bt <- as.numeric(rownames(lc_matrix_bt))
  
  kt_future_bt <- as.numeric(
    forecast(fit_kt_bt, h = length(years_test_bt))$mean
  )
  
  pred_matrix_bt <- outer(bx_bt, kt_future_bt)
  pred_matrix_bt <- pred_matrix_bt + ax_bt
  
  df_pred_bt <- expand.grid(
    Age = ages_bt,
    Year = years_test_bt
  )
  
  df_pred_bt$pred_lc <- as.vector(pred_matrix_bt)
  
  df_eval_bt <- test_bt %>%
    left_join(df_pred_bt, by = c("Age", "Year")) %>%
    mutate(
      residual = log_mort - pred_lc
    )
  
  rmse_bt <- sqrt(mean(df_eval_bt$residual^2))
  mae_bt  <- mean(abs(df_eval_bt$residual))
  
  return(data.frame(
    Train = paste0(train_start, "-", train_end),
    Test = paste0(test_start, "-", test_end),
    RMSE = rmse_bt,
    MAE = mae_bt
  ))
}

# =========================================================
# Fenêtre 1 : 2005-2010 -> test 2011-2018
# =========================================================

bt_lc_2010 <- rolling_lc(
  train_start = 2005,
  train_end = 2010,
  test_start = 2011,
  test_end = 2018
)

# =========================================================
# Fenêtre 2 : 2005-2012 -> test 2013-2018
# =========================================================

bt_lc_2012 <- rolling_lc(
  train_start = 2005,
  train_end = 2012,
  test_start = 2013,
  test_end = 2018
)

# =========================================================
# Fenêtre 3 : 2005-2015 -> test 2016-2018
# =========================================================

bt_lc_2015 <- rolling_lc(
  train_start = 2005,
  train_end = 2015,
  test_start = 2016,
  test_end = 2018
)

# =========================================================
# Tableau final rolling backtest Lee-Carter
# =========================================================

rolling_lc_results <- rbind(
  bt_lc_2010,
  bt_lc_2012,
  bt_lc_2015
)

rolling_lc_results

# =========================================================
# Figure rolling backtest Lee-Carter
# =========================================================

library(ggplot2)

p_rolling_lc <- ggplot(rolling_lc_results,
                       aes(x = Train,
                           y = RMSE,
                           group = 1)) +
  
  geom_line(color = "darkred",
            linewidth = 1.2) +
  
  geom_point(color = "darkred",
             size = 3) +
  
  labs(
    title = "Rolling backtest du modèle Lee-Carter",
    x = "Fenêtre d'apprentissage",
    y = "RMSE"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

p_rolling_lc

ggsave("rolling_backtest_lc.png",
       plot = p_rolling_lc,
       width = 9,
       height = 6,
       dpi = 300)
# =========================================================
# Biais moyen Lee-Carter sur l'ensemble test
# =========================================================

bias_lc_test <- mean(df_lc_test_compare$residual_lc_test)

bias_lc_test

# =========================================================
# Standardisation des variables d'entrée pour le GP
# =========================================================

age_mean  <- mean(train_data$Age)
age_sd    <- sd(train_data$Age)

year_mean <- mean(train_data$Year)
year_sd   <- sd(train_data$Year)

train_data <- train_data %>%
  mutate(
    Age_s = (Age - age_mean) / age_sd,
    Year_s = (Year - year_mean) / year_sd
  )

test_data <- test_data %>%
  mutate(
    Age_s = (Age - age_mean) / age_sd,
    Year_s = (Year - year_mean) / year_sd
  )
# =========================================================
# Choix de la fonction moyenne avec variables standardisées
# =========================================================

library(DiceKriging)
library(dplyr)

X_train <- train_data[, c("Age_s", "Year_s")]
y_train <- train_data$log_mort

X_test <- test_data[, c("Age_s", "Year_s")]
y_test <- test_data$log_mort

crps_norm <- function(y, mu, sigma) {
  z <- (y - mu) / sigma
  sigma * (z * (2 * pnorm(z) - 1) +
             2 * dnorm(z) -
             1 / sqrt(pi))
}

eval_gp_trend <- function(trend_formula, trend_name) {
  
  model <- km(
    formula = trend_formula,
    design = X_train,
    response = y_train,
    covtype = "matern5_2",
    nugget.estim = TRUE,
    control = list(trace = FALSE)
  )
  
  pred <- predict(
    model,
    newdata = X_test,
    type = "UK",
    checkNames = FALSE
  )
  
  mu_pred <- pred$mean
  sd_pred <- pred$sd
  
  residuals <- y_test - mu_pred
  
  rmse <- sqrt(mean(residuals^2))
  mae <- mean(abs(residuals))
  
  logscore <- mean(
    0.5 * log(2 * pi * sd_pred^2) +
      residuals^2 / (2 * sd_pred^2)
  )
  
  crps <- mean(
    crps_norm(
      y = y_test,
      mu = mu_pred,
      sigma = sd_pred
    )
  )
  
  data.frame(
    Tendance = trend_name,
    RMSE = rmse,
    MAE = mae,
    LogScore = logscore,
    CRPS = crps
  )
}

# =========================================================
# Comparaison des fonctions moyennes
# =========================================================

res_trend_1 <- eval_gp_trend(
  ~ 1,
  "Constante"
)

res_trend_2 <- eval_gp_trend(
  ~ Year_s,
  "Linéaire en temps"
)

res_trend_3 <- eval_gp_trend(
  ~ Year_s + I(Year_s^2),
  "Quadratique en temps"
)

res_trend_4 <- eval_gp_trend(
  ~ Age_s + Year_s + I(Age_s^2),
  "Âge quadratique + temps"
)

trend_results <- rbind(
  res_trend_1,
  res_trend_2,
  res_trend_3,
  res_trend_4
)

trend_results
# =========================================================
# Choix du noyau de covariance
# Variables standardisées
# =========================================================

library(DiceKriging)
library(dplyr)

# Données standardisées
X_train <- train_data[, c("Age_s", "Year_s")]
y_train <- train_data$log_mort

X_test <- test_data[, c("Age_s", "Year_s")]
y_test <- test_data$log_mort

# =========================================================
# Fonction CRPS gaussienne
# =========================================================

crps_norm <- function(y, mu, sigma) {
  
  z <- (y - mu) / sigma
  
  sigma * (
    z * (2 * pnorm(z) - 1) +
      2 * dnorm(z) -
      1 / sqrt(pi)
  )
}

# =========================================================
# Fonction d'évaluation d'un noyau
# =========================================================

eval_gp_kernel <- function(cov_type, kernel_name) {
  
  model <- km(
    formula = ~ Age_s + Year_s + I(Age_s^2),
    design = X_train,
    response = y_train,
    covtype = cov_type,
    nugget.estim = TRUE,
    control = list(trace = FALSE)
  )
  
  pred <- predict(
    model,
    newdata = X_test,
    type = "UK",
    checkNames = FALSE
  )
  
  mu_pred <- pred$mean
  sd_pred <- pred$sd
  
  residuals <- y_test - mu_pred
  
  rmse <- sqrt(mean(residuals^2))
  
  mae <- mean(abs(residuals))
  
  bias <- mean(residuals)
  
  logscore <- mean(
    0.5 * log(2 * pi * sd_pred^2) +
      residuals^2 / (2 * sd_pred^2)
  )
  
  crps <- mean(
    crps_norm(
      y = y_test,
      mu = mu_pred,
      sigma = sd_pred
    )
  )
  
  data.frame(
    Noyau = kernel_name,
    RMSE = rmse,
    MAE = mae,
    Bias = bias,
    LogScore = logscore,
    CRPS = crps
  )
}
# =========================================================
# Comparaison des noyaux
# =========================================================

kernel_gauss <- eval_gp_kernel(
  cov_type = "gauss",
  kernel_name = "Gaussian"
)

kernel_m32 <- eval_gp_kernel(
  cov_type = "matern3_2",
  kernel_name = "Matern 3/2"
)

kernel_m52 <- eval_gp_kernel(
  cov_type = "matern5_2",
  kernel_name = "Matern 5/2"
)

kernel_results <- rbind(
  kernel_gauss,
  kernel_m32,
  kernel_m52
)

kernel_results
# =========================================================
# Estimation du modèle final GP / krigeage universel
# =========================================================

library(DiceKriging)
library(dplyr)

X_train <- train_data[, c("Age_s", "Year_s")]
y_train <- train_data$log_mort

X_test <- test_data[, c("Age_s", "Year_s")]
y_test <- test_data$log_mort

gp_final <- km(
  formula = ~ Age_s + Year_s + I(Age_s^2),
  design = X_train,
  response = y_train,
  covtype = "gauss",
  nugget.estim = TRUE,
  control = list(trace = FALSE)
)

gp_final
# =========================================================
# Hyperparamètres estimés du modèle final
# =========================================================

gp_final@covariance@range.val
gp_final@covariance@sd2
gp_final@covariance@nugget
gp_final@trend.coef
# =========================================================
# Prédictions du modèle final sur la période test
# =========================================================

pred_gp_test <- predict(
  gp_final,
  newdata = X_test,
  type = "UK",
  checkNames = FALSE
)

df_gp_test <- test_data %>%
  mutate(
    pred_gp = pred_gp_test$mean,
    sd_gp = pred_gp_test$sd,
    lower95 = pred_gp - 1.96 * sd_gp,
    upper95 = pred_gp + 1.96 * sd_gp,
    residual_gp = log_mort - pred_gp
  )

head(df_gp_test)
# =========================================================
# Métriques prédictives du GP final
# =========================================================

rmse_gp <- sqrt(mean(df_gp_test$residual_gp^2))
mae_gp  <- mean(abs(df_gp_test$residual_gp))
bias_gp <- mean(df_gp_test$residual_gp)

logscore_gp <- mean(
  0.5 * log(2 * pi * df_gp_test$sd_gp^2) +
    df_gp_test$residual_gp^2 / (2 * df_gp_test$sd_gp^2)
)

crps_gp <- mean(
  crps_norm(
    y = df_gp_test$log_mort,
    mu = df_gp_test$pred_gp,
    sigma = df_gp_test$sd_gp
  )
)

metrics_gp <- data.frame(
  Modele = "GP - Gaussian",
  RMSE = rmse_gp,
  MAE = mae_gp,
  Bias = bias_gp,
  LogScore = logscore_gp,
  CRPS = crps_gp
)

metrics_gp
summary(train_data$Year)
summary(test_data$Year)
nrow(train_data); nrow(test_data)
# =========================================================
# Surface moyenne prédite du GP
# =========================================================

library(ggplot2)

ggplot(df_gp_test,
       aes(x = Year,
           y = Age,
           fill = pred_gp)) +
  
  geom_tile() +
  
  scale_fill_viridis_c() +
  
  labs(
    title = "Surface prédite par le krigeage universel",
    x = "Année",
    y = "Âge",
    fill = "Log-mortalité"
  ) +
  
  theme_minimal()
# =========================================================
# Sauvegarde de la surface prédite GP
# =========================================================

p_surface_gp <- ggplot(df_gp_test,
                       aes(x = Year,
                           y = Age,
                           fill = pred_gp)) +
  
  geom_tile() +
  
  scale_fill_viridis_c() +
  
  labs(
    title = "Surface prédite par le krigeage universel",
    x = "Année",
    y = "Âge",
    fill = "Log-mortalité"
  ) +
  
  theme_minimal()

ggsave(
  filename = "surface_gp_predite.png",
  plot = p_surface_gp,
  width = 10,
  height = 7,
  dpi = 300
)

# =========================================================
# Variance prédictive du GP
# =========================================================

df_gp_test$var_gp <- df_gp_test$sd_gp^2

ggplot(df_gp_test,
       aes(x = Year,
           y = Age,
           fill = var_gp)) +
  
  geom_tile() +
  
  scale_fill_viridis_c() +
  
  labs(
    title = "Variance prédictive du krigeage universel",
    x = "Année",
    y = "Âge",
    fill = "Variance"
  ) +
  
  theme_minimal()
# =========================================================
# Sauvegarde de la variance prédictive GP
# =========================================================

df_gp_test$var_gp <- df_gp_all$sd_gp^2

p_variance_gp <- ggplot(df_gp_all,
                        aes(x = Year,
                            y = Age,
                            fill = var_gp)) +
  
  geom_tile() +
  
  scale_fill_viridis_c() +
  
  labs(
    title = "Variance prédictive du krigeage universel",
    x = "Année",
    y = "Âge",
    fill = "Variance"
  ) +
  
  theme_minimal()

ggsave(
  filename = "variance_gp.png",
  plot = p_variance_gp,
  width = 10,
  height = 7,
  dpi = 300
)

# =========================================================
# Modèle GP avec noyau Matérn 3/2
# Comparaison visuelle avec le noyau gaussien
# =========================================================

gp_m32 <- km(
  formula = ~ Age_s + Year_s + I(Age_s^2),
  design = X_train,
  response = y_train,
  covtype = "matern3_2",
  nugget.estim = TRUE,
  control = list(trace = FALSE)
)

pred_m32_test <- predict(
  gp_m32,
  newdata = X_test,
  type = "UK",
  checkNames = FALSE
)

df_m32_test <- test_data %>%
  mutate(
    pred_m32 = pred_m32_test$mean,
    sd_m32 = pred_m32_test$sd,
    var_m32 = sd_m32^2,
    lower95 = pred_m32 - 1.96 * sd_m32,
    upper95 = pred_m32 + 1.96 * sd_m32,
    residual_m32 = log_mort - pred_m32
  )
# =========================================================
# Surface prédite avec Matérn 3/2
# =========================================================

p_surface_m32 <- ggplot(df_m32_test,
                        aes(x = Year,
                            y = Age,
                            fill = pred_m32)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(
    title = "Surface prédite par le krigeage universel - Matérn 3/2",
    x = "Année",
    y = "Âge",
    fill = "Log-mortalité"
  ) +
  theme_minimal()

p_surface_m32

ggsave(
  filename = "surface_gp_matern32.png",
  plot = p_surface_m32,
  width = 10,
  height = 7,
  dpi = 300
)
# =========================================================
# Variance prédictive avec Matérn 3/2
# =========================================================

p_variance_m32 <- ggplot(df_m32_test,
                         aes(x = Year,
                             y = Age,
                             fill = var_m32)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(
    title = "Variance prédictive du krigeage universel - Matérn 3/2",
    x = "Année",
    y = "Âge",
    fill = "Variance"
  ) +
  theme_minimal()

p_variance_m32

ggsave(
  filename = "variance_gp_matern32.png",
  plot = p_variance_m32,
  width = 10,
  height = 7,
  dpi = 300
)

# =========================================================
# Prédictions GP sur l'ensemble du domaine
# (train + test)
# =========================================================

X_all <- rbind(
  train_data[, c("Age_s", "Year_s")],
  test_data[, c("Age_s", "Year_s")]
)

pred_all <- predict(
  gp_final,
  newdata = X_all,
  type = "UK",
  checkNames = FALSE
)

df_gp_all <- bind_rows(train_data, test_data) %>%
  mutate(
    pred_gp = pred_all$mean,
    sd_gp = pred_all$sd,
    lower95 = pred_gp - 1.96 * sd_gp,
    upper95 = pred_gp + 1.96 * sd_gp,
    Periode = ifelse(Year <= 2013,
                     "Train",
                     "Test")
  )
# =========================================================
# Profils selon l'âge du GP
# Train + Test
# =========================================================

years_selected <- c(2005, 2010, 2014, 2018)

df_slices_age_gp <- df_gp_all %>%
  filter(Year %in% years_selected)

p_slices_age_gp <- ggplot(df_slices_age_gp,
                          aes(x = Age)) +
  
  geom_ribbon(aes(ymin = lower95,
                  ymax = upper95),
              fill = "lightcoral",
              alpha = 0.45) +
  
  geom_line(aes(y = pred_gp,
                color = "GP"),
            linewidth = 1) +
  
  geom_point(aes(y = log_mort,
                 color = Periode),
             size = 1.4,
             alpha = 4) +
  
  facet_wrap(~ Year,
             scales = "free_y") +
  
  scale_color_manual(
    values = c(
      "GP" = "red",
      "Train" = "darkgreen",
      "Test" = "darkblue"
    )
  ) +
  
  labs(
    title = "Profils selon l'âge du krigeage universel",
    x = "Âge",
    y = "Log-mortalité",
    color = ""
  ) +
  
  theme_minimal()

p_slices_age_gp

ggsave(
  filename = "slices_age_gp_train_test_visible.png",
  plot = p_slices_age_gp,
  width = 12,
  height = 8,
  dpi = 300
)

# =========================================================
# Histogramme des résidus GP
# =========================================================

p_hist_res_gp <- ggplot(df_gp_test,
                        aes(x = residual_gp)) +
  
  geom_histogram(
    bins = 25,
    fill = "darkred",
    color = "white",
    alpha = 0.8
  ) +
  
  labs(
    title = "Histogramme des résidus du GP ",
    x = "Résidus",
    y = "Fréquence"
  ) +
  
  theme_minimal()

p_hist_res_gp

ggsave(
  filename = "hist_residus_gp.png",
  plot = p_hist_res_gp,
  width = 8,
  height = 6,
  dpi = 300
)

# =========================================================
# Résidus vs valeurs prédites
# =========================================================

p_res_fit_gp <- ggplot(df_gp_test,
                       aes(x = pred_gp,
                           y = residual_gp)) +
  
  geom_point(
    color = "darkblue",
    alpha = 0.7
  ) +
  
  geom_hline(
    yintercept = 0,
    color = "red",
    linewidth = 1
  ) +
  
  labs(
    title = "Résidus versus valeurs prédites",
    x = "Valeurs prédites",
    y = "Résidus"
  ) +
  
  theme_minimal()

p_res_fit_gp

ggsave(
  filename = "residus_vs_pred_gp.png",
  plot = p_res_fit_gp,
  width = 8,
  height = 6,
  dpi = 300
)
# =========================================================
# Surface des résidus GP
# =========================================================

p_surface_res_gp <- ggplot(df_gp_test,
                           aes(x = Year,
                               y = Age,
                               fill = residual_gp)) +
  
  geom_tile() +
  
  scale_fill_gradient2(
    low = "darkblue",
    mid = "white",
    high = "darkred",
    midpoint = 0
  ) +
  
  labs(
    title = "Surface des résidus du GP",
    x = "Année",
    y = "Âge",
    fill = "Résidu"
  ) +
  
  theme_minimal()

p_surface_res_gp

ggsave(
  filename = "surface_residus_gp.png",
  plot = p_surface_res_gp,
  width = 10,
  height = 7,
  dpi = 300
)
# =========================================================
# Résidus standardisés du GP
# =========================================================

df_gp_test <- df_gp_test %>%
  mutate(
    resid_std = residual_gp / sd_gp
  )
# =========================================================
# Surface des résidus standardisés
# =========================================================

p_resid_std <- ggplot(df_gp_test,
                      aes(x = Year,
                          y = Age,
                          fill = resid_std)) +
  
  geom_tile() +
  
  scale_fill_gradient2(
    low = "darkblue",
    mid = "white",
    high = "darkred",
    midpoint = 0
  ) +
  
  labs(
    title = "Résidus standardisés du krigeage universel",
    x = "Année",
    y = "Âge",
    fill = "Résidu\nstandardisé"
  ) +
  
  theme_minimal()

p_resid_std

ggsave(
  filename = "residus_standardises_gp.png",
  plot = p_resid_std,
  width = 10,
  height = 7,
  dpi = 300
)
# =========================================================
# Couverture des IC 95 %
# =========================================================

df_gp_test <- df_gp_test %>%
  mutate(
    inside_ic =
      ifelse(
        log_mort >= lower95 &
          log_mort <= upper95,
        1,
        0
      )
  )

coverage_global <- mean(df_gp_test$inside_ic)

coverage_global
# =========================================================
# Couverture par âge
# =========================================================

coverage_by_age <- df_gp_test %>%
  group_by(Age) %>%
  summarise(
    Coverage = mean(inside_ic)
  )

coverage_by_age
# =========================================================
# Graphique de couverture par âge
# =========================================================

p_coverage <- ggplot(coverage_by_age,
                     aes(x = Age,
                         y = Coverage)) +
  
  geom_line(
    color = "darkred",
    linewidth = 1
  ) +
  
  geom_point(
    color = "darkblue",
    size = 2
  ) +
  
  geom_hline(
    yintercept = 0.95,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  
  labs(
    title = "Couverture des intervalles prédictifs a 95 % selon l'âge",
    x = "Âge",
    y = "Couverture"
  ) +
  
  theme_minimal()

p_coverage

ggsave(
  filename = "coverage_ic_gp.png",
  plot = p_coverage,
  width = 9,
  height = 6,
  dpi = 300
)
# =========================================================
# Rolling backtest du modèle GP
# =========================================================

library(DiceKriging)
library(dplyr)

rolling_gp <- function(train_end_year) {
  
  # -------------------------------
  # Données train/test
  # -------------------------------
  
  train_roll <- data_filtered %>%
    filter(Year <= train_end_year)
  
  test_roll <- data_filtered %>%
    filter(Year > train_end_year)
  
  # -------------------------------
  # Standardisation
  # -------------------------------
  
  age_mean <- mean(train_roll$Age)
  age_sd   <- sd(train_roll$Age)
  
  year_mean <- mean(train_roll$Year)
  year_sd   <- sd(train_roll$Year)
  
  train_roll <- train_roll %>%
    mutate(
      Age_s = (Age - age_mean) / age_sd,
      Year_s = (Year - year_mean) / year_sd
    )
  
  test_roll <- test_roll %>%
    mutate(
      Age_s = (Age - age_mean) / age_sd,
      Year_s = (Year - year_mean) / year_sd
    )
  
  # -------------------------------
  # Matrices GP
  # -------------------------------
  
  X_train <- train_roll[, c("Age_s", "Year_s")]
  y_train <- train_roll$log_mort
  
  X_test <- test_roll[, c("Age_s", "Year_s")]
  y_test <- test_roll$log_mort
  
  # -------------------------------
  # Modèle GP final
  # -------------------------------
  
  gp_roll <- km(
    formula = ~ Age_s + Year_s + I(Age_s^2),
    design = X_train,
    response = y_train,
    covtype = "gauss",
    nugget.estim = TRUE,
    control = list(trace = FALSE)
  )
  
  # -------------------------------
  # Prédictions
  # -------------------------------
  
  pred_roll <- predict(
    gp_roll,
    newdata = X_test,
    type = "UK",
    checkNames = FALSE
  )
  
  residuals <- y_test - pred_roll$mean
  
  # -------------------------------
  # Métriques
  # -------------------------------
  
  rmse <- sqrt(mean(residuals^2))
  
  mae <- mean(abs(residuals))
  
  data.frame(
    Train = paste0("2005-", train_end_year),
    Test = paste0(train_end_year + 1, "-2018"),
    RMSE = rmse,
    MAE = mae
  )
}
# =========================================================
# Rolling backtest complet
# =========================================================

roll_gp_2010 <- rolling_gp(2010)

roll_gp_2012 <- rolling_gp(2012)

roll_gp_2015 <- rolling_gp(2015)

rolling_gp_results <- rbind(
  roll_gp_2010,
  roll_gp_2012,
  roll_gp_2015
)

rolling_gp_results
# =========================================================
# Vérification de la monotonie selon l'âge
# =========================================================

df_monotonicity <- df_gp_all %>%
  arrange(Year, Age) %>%
  group_by(Year) %>%
  mutate(
    diff_age = pred_gp - lag(pred_gp),
    
    violation =
      ifelse(diff_age < 0, 1, 0)
  )

head(df_monotonicity)
# =========================================================
# Nombre total de violations
# =========================================================

total_violations <- sum(
  df_monotonicity$violation,
  na.rm = TRUE
)

total_violations
# =========================================================
# Nombre total de violations
# =========================================================

total_violations <- sum(
  df_monotonicity$violation,
  na.rm = TRUE
)

total_violations
# =========================================================
# Pourcentage de violations
# =========================================================

total_comparisons <- sum(
  !is.na(df_monotonicity$diff_age)
)

violation_rate <-
  total_violations /
  total_comparisons

violation_rate
# =========================================================
# Violations par année
# =========================================================

violations_by_year <- df_monotonicity %>%
  group_by(Year) %>%
  summarise(
    Violations = sum(violation, na.rm = TRUE),
    
    Rate =
      mean(violation, na.rm = TRUE)
  )

violations_by_year
# =========================================================
# Graphique des violations
# =========================================================


p_violations <- ggplot(
  violations_by_year,
  aes(x = Year,
      y = Violations)
) +
  
  geom_col(
    fill = "darkred"
  ) +
  
  labs(
    title = "Violations de monotonie selon l'année",
    x = "Année",
    y = "Nombre de violations"
  ) +
  
  theme_minimal()

p_violations

ggsave(
  filename = "violations_monotonicite_gp.png",
  plot = p_violations,
  width = 9,
  height = 6,
  dpi = 300
)
# =========================================================
# Régularité locale selon l'âge : différences secondes
# =========================================================

df_regularity <- df_gp_all %>%
  arrange(Year, Age) %>%
  group_by(Year) %>%
  mutate(
    diff2_age = lead(pred_gp) - 2 * pred_gp + lag(pred_gp),
    abs_diff2_age = abs(diff2_age)
  ) %>%
  ungroup()
# =========================================================
# Résumé global de la rugosité locale
# =========================================================

summary_regularity <- df_regularity %>%
  summarise(
    mean_abs_diff2 = mean(abs_diff2_age, na.rm = TRUE),
    median_abs_diff2 = median(abs_diff2_age, na.rm = TRUE),
    max_abs_diff2 = max(abs_diff2_age, na.rm = TRUE)
  )

summary_regularity
# =========================================================
# Rugosité locale par année
# =========================================================

regularity_by_year <- df_regularity %>%
  group_by(Year) %>%
  summarise(
    mean_abs_diff2 = mean(abs_diff2_age, na.rm = TRUE),
    max_abs_diff2 = max(abs_diff2_age, na.rm = TRUE)
  )

regularity_by_year
# =========================================================
# Surface des différences secondes selon l'âge
# =========================================================

p_regularity_surface <- ggplot(df_regularity,
                               aes(x = Year,
                                   y = Age,
                                   fill = diff2_age)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "darkblue",
    mid = "white",
    high = "darkred",
    midpoint = 0
  ) +
  labs(
    title = "Différences secondes selon l'âge",
    x = "Année",
    y = "Âge",
    fill = expression(Delta[x]^2~hat(f))
  ) +
  theme_minimal()

p_regularity_surface

ggsave(
  filename = "regularite_diff_secondes_gp.png",
  plot = p_regularity_surface,
  width = 10,
  height = 7,
  dpi = 300
)
# =========================================================
# Rugosité moyenne selon l'année
# =========================================================

p_regularity_year <- ggplot(regularity_by_year,
                            aes(x = Year,
                                y = mean_abs_diff2)) +
  geom_line(color = "darkred", linewidth = 1) +
  geom_point(color = "darkblue", size = 2) +
  labs(
    title = "Rugosité moyenne selon l'année",
    x = "Année",
    y = expression("Moyenne de " ~ abs(Delta[x]^2~hat(f)))
  ) +
  theme_minimal()

p_regularity_year

ggsave(
  filename = "rugosite_moyenne_gp.png",
  plot = p_regularity_year,
  width = 9,
  height = 6,
  dpi = 300
)
# =========================================================
# MONOTONIE SELON L'AGE
# =========================================================

df_monotonicity <- df_gp_all %>%
  arrange(Year, Age) %>%
  group_by(Year) %>%
  mutate(
    diff_age = pred_gp - lag(pred_gp),
    violation = ifelse(diff_age < 0, 1, 0)
  ) %>%
  ungroup()

# Nombre total de violations
total_violations <- sum(
  df_monotonicity$violation,
  na.rm = TRUE
)

# Taux de violations
total_comparisons <- sum(
  !is.na(df_monotonicity$diff_age)
)

violation_rate <-
  total_violations / total_comparisons

# Violations par année
violations_by_year <- df_monotonicity %>%
  group_by(Year) %>%
  summarise(
    Violations = sum(violation, na.rm = TRUE),
    Rate = mean(violation, na.rm = TRUE)
  )

# =========================================================
# REGULARITE / OSCILLATIONS
# =========================================================

df_regularity <- df_gp_all %>%
  arrange(Year, Age) %>%
  group_by(Year) %>%
  mutate(
    diff2_age =
      lead(pred_gp) -
      2 * pred_gp +
      lag(pred_gp),
    
    abs_diff2_age =
      abs(diff2_age)
  ) %>%
  ungroup()

# Résumé global
summary_regularity <- df_regularity %>%
  summarise(
    mean_abs_diff2 =
      mean(abs_diff2_age, na.rm = TRUE),
    
    median_abs_diff2 =
      median(abs_diff2_age, na.rm = TRUE),
    
    max_abs_diff2 =
      max(abs_diff2_age, na.rm = TRUE)
  )

# Résumé par année
regularity_by_year <- df_regularity %>%
  group_by(Year) %>%
  summarise(
    mean_abs_diff2 =
      mean(abs_diff2_age, na.rm = TRUE),
    
    max_abs_diff2 =
      max(abs_diff2_age, na.rm = TRUE)
  )

# =========================================================
# AFFICHAGE DES RESULTATS
# =========================================================

total_violations

violation_rate

violations_by_year

summary_regularity

regularity_by_year
# =========================================================
# comparaison des models
# =========================================================
comparison_metrics <- data.frame(
  Modele = c("Lee-Carter", "GP - Krigeage universel"),
  RMSE = c(0.0599, 0.0298),
  MAE = c(0.0471, 0.0244),
  Biais = c(0.0184, 0.0040),
  LogScore = c(0.2812, -2.0373),
  CRPS = c(0.0373, 0.0173)
)

comparison_metrics
rolling_lc_results
rolling_gp_results

rolling_comparison <- bind_rows(
  rolling_lc_results %>% mutate(Modele = "Lee-Carter"),
  rolling_gp_results %>% mutate(Modele = "GP - Krigeage universel")
)

rolling_comparison
coverage_global
coverage_by_age
df_lc_test_compare <- df_lc_test_compare %>%
  mutate(
    lower95_lc = pred_lc - 1.96 * sigma_lc,
    upper95_lc = pred_lc + 1.96 * sigma_lc,
    inside_ic_lc = ifelse(
      log_mort >= lower95_lc & log_mort <= upper95_lc,
      1, 0
    )
  )

coverage_lc_global <- mean(df_lc_test_compare$inside_ic_lc)

coverage_lc_by_age <- df_lc_test_compare %>%
  group_by(Age) %>%
  summarise(Coverage_LC = mean(inside_ic_lc))

coverage_lc_global
coverage_lc_by_age
violations_gp <- df_gp_all %>%
  arrange(Year, Age) %>%
  group_by(Year) %>%
  summarise(
    Violations_GP = sum(diff(pred_gp) < 0, na.rm = TRUE)
  )

violations_gp
df_lc_all <- df_lc_surface %>%
  rename(pred_lc = lc_fit)

violations_lc <- df_lc_all %>%
  arrange(Year, Age) %>%
  group_by(Year) %>%
  summarise(
    Violations_LC = sum(diff(pred_lc) < 0, na.rm = TRUE)
  )

violations_lc

library(ggplot2)
library(tidyr)
library(dplyr)

comparison_metrics_long <- comparison_metrics %>%
  pivot_longer(
    cols = c(RMSE, MAE, Biais, CRPS),
    names_to = "Metric",
    values_to = "Value"
  )

p_compare_metrics <- ggplot(
  comparison_metrics_long,
  aes(x = Metric,
      y = Value,
      fill = Modele)
) +
  
  geom_bar(
    stat = "identity",
    position = "dodge"
  ) +
  
  labs(
    title = "Comparaison des performances prédictives",
    x = "Critère",
    y = "Valeur"
  ) +
  
  theme_minimal(base_size = 14)

p_compare_metrics

ggsave(
  filename = "comparaison_metriques.png",
  plot = p_compare_metrics,
  width = 9,
  height = 6,
  dpi = 300
)

library(ggplot2)

p_rolling_compare <- ggplot(
  rolling_comparison,
  aes(x = Train,
      y = RMSE,
      color = Modele,
      group = Modele)
) +
  
  geom_line(linewidth = 1.2) +
  
  geom_point(size = 3) +
  
  labs(
    title = "Comparaison des rolling backtests",
    x = "Fenêtre d'apprentissage",
    y = "RMSE"
  ) +
  
  theme_minimal(base_size = 14)

p_rolling_compare

ggsave(
  filename = "rolling_backtest_compare.png",
  plot = p_rolling_compare,
  width = 9,
  height = 6,
  dpi = 300
)
coverage_gp_by_age <- coverage_by_age %>%
  rename(Couverture = Coverage) %>%
  mutate(Modele = "GP - Krigeage universel")

coverage_lc_by_age_plot <- coverage_lc_by_age %>%
  rename(Couverture = Coverage_LC) %>%
  mutate(Modele = "Lee-Carter")

coverage_compare_age <- bind_rows(
  coverage_gp_by_age,
  coverage_lc_by_age_plot
)

p_coverage_compare <- ggplot(
  coverage_compare_age,
  aes(x = Age,
      y = Couverture,
      color = Modele)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_hline(
    yintercept = 0.95,
    linetype = "dashed"
  ) +
  labs(
    title = "Couverture prédictive par âge",
    x = "Âge",
    y = "Taux de couverture"
  ) +
  theme_minimal(base_size = 14)

p_coverage_compare

ggsave(
  filename = "couverture_predictive_age_compare.png",
  plot = p_coverage_compare,
  width = 9,
  height = 6,
  dpi = 300
)
violations_compare <- violations_lc %>%
  left_join(violations_gp, by = "Year") %>%
  pivot_longer(
    cols = c(Violations_LC, Violations_GP),
    names_to = "Modele",
    values_to = "Violations"
  ) %>%
  mutate(
    Modele = recode(
      Modele,
      "Violations_LC" = "Lee-Carter",
      "Violations_GP" = "GP - Krigeage universel"
    )
  )

p_violations_compare <- ggplot(
  violations_compare,
  aes(x = Year,
      y = Violations,
      color = Modele,
      group = Modele)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  labs(
    title = "Comparaison des violations de monotonie",
    x = "Année",
    y = "Nombre de violations"
  ) +
  theme_minimal(base_size = 14)

p_violations_compare

ggsave(
  filename = "violations_monotonie_compare.png",
  plot = p_violations_compare,
  width = 9,
  height = 6,
  dpi = 300
)
library(ggplot2)
library(dplyr)
library(tidyr)

comparison_metrics_long <- comparison_metrics %>%
  pivot_longer(
    cols = c(RMSE, MAE, Biais, CRPS),
    names_to = "Critere",
    values_to = "Valeur"
  )

p_compare_metrics <- ggplot(
  comparison_metrics_long,
  aes(x = Critere, y = Valeur, fill = Modele)
) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  labs(
    title = "Performances prédictives des modèles",
    x = "Critère",
    y = "Valeur",
    fill = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_compare_metrics

ggsave(
  "comparaison_metriques_propre.png",
  plot = p_compare_metrics,
  width = 9,
  height = 5.5,
  dpi = 300
)
library(ggplot2)
library(dplyr)
library(tidyr)

comparison_metrics_long <- comparison_metrics %>%
  pivot_longer(
    cols = c(RMSE, MAE, Biais, CRPS),
    names_to = "Critere",
    values_to = "Valeur"
  )

p_compare_metrics <- ggplot(
  comparison_metrics_long,
  aes(x = Critere, y = Valeur, fill = Modele)
) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  labs(
    title = "Performances prédictives des modèles",
    x = "Critère",
    y = "Valeur",
    fill = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_compare_metrics

ggsave(
  "comparaison_metriques_propre.png",
  plot = p_compare_metrics,
  width = 9,
  height = 5.5,
  dpi = 300
)
p_rolling_compare <- ggplot(
  rolling_comparison,
  aes(x = Train, y = RMSE, color = Modele, group = Modele)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  labs(
    title = "Rolling backtest des modèles",
    x = "Fenêtre d'apprentissage",
    y = "RMSE",
    color = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_rolling_compare

ggsave(
  "rolling_backtest_compare_propre.png",
  plot = p_rolling_compare,
  width = 9,
  height = 5.5,
  dpi = 300
)
coverage_gp_by_age <- coverage_by_age %>%
  rename(Couverture = Coverage) %>%
  mutate(Modele = "GP - Krigeage universel")

coverage_lc_by_age_plot <- coverage_lc_by_age %>%
  rename(Couverture = Coverage_LC) %>%
  mutate(Modele = "Lee-Carter")

coverage_compare_age <- bind_rows(
  coverage_gp_by_age,
  coverage_lc_by_age_plot
)

p_coverage_compare <- ggplot(
  coverage_compare_age,
  aes(x = Age, y = Couverture, color = Modele)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  geom_hline(yintercept = 0.95, linetype = "dashed") +
  coord_cartesian(ylim = c(0, 1.05)) +
  labs(
    title = "Couverture prédictive par âge",
    x = "Âge",
    y = "Taux de couverture",
    color = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_coverage_compare

ggsave(
  "couverture_predictive_age_compare_propre.png",
  plot = p_coverage_compare,
  width = 9,
  height = 5.5,
  dpi = 300
)
violations_compare <- violations_lc %>%
  left_join(violations_gp, by = "Year") %>%
  pivot_longer(
    cols = c(Violations_LC, Violations_GP),
    names_to = "Modele",
    values_to = "Violations"
  ) %>%
  mutate(
    Modele = recode(
      Modele,
      "Violations_LC" = "Lee-Carter",
      "Violations_GP" = "GP - Krigeage universel"
    )
  )

p_violations_compare <- ggplot(
  violations_compare,
  aes(x = Year, y = Violations, color = Modele, group = Modele)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_y_continuous(breaks = 0:1, limits = c(0, 1.05)) +
  labs(
    title = "Violations de monotonie selon l'année",
    x = "Année",
    y = "Nombre de violations",
    color = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_violations_compare

ggsave(
  "violations_monotonie_compare_propre.png",
  plot = p_violations_compare,
  width = 9,
  height = 5.5,
  dpi = 300
)
df_actuarial <- data_filtered %>%
  
  left_join(
    df_lc_surface %>%
      select(Age, Year, lc_fit),
    by = c("Age", "Year")
  ) %>%
  
  left_join(
    df_gp_all %>%
      select(Age, Year, pred_gp),
    by = c("Age", "Year")
  ) %>%
  
  mutate(
    
    mx_obs = exp(log_mort),
    
    mx_lc = exp(lc_fit),
    
    mx_gp = exp(pred_gp)
    
  )
summary(df_actuarial$mx_lc)

summary(df_actuarial$mx_gp)

sum(is.na(df_actuarial$mx_gp))

sum(is.na(df_actuarial$mx_lc))
summary_mx <- data.frame(
  
  Surface = c(
    "Observée",
    "Lee-Carter",
    "Krigeage universel"
  ),
  
  Minimum = c(
    min(df_actuarial$mx_obs),
    min(df_actuarial$mx_lc),
    min(df_actuarial$mx_gp)
  ),
  
  Moyenne = c(
    mean(df_actuarial$mx_obs),
    mean(df_actuarial$mx_lc),
    mean(df_actuarial$mx_gp)
  ),
  
  Mediane = c(
    median(df_actuarial$mx_obs),
    median(df_actuarial$mx_lc),
    median(df_actuarial$mx_gp)
  ),
  
  Maximum = c(
    max(df_actuarial$mx_obs),
    max(df_actuarial$mx_lc),
    max(df_actuarial$mx_gp)
  )
  
)

summary_mx
df_actuarial <- df_actuarial %>%
  
  mutate(
    
    q_obs = 1 - exp(-mx_obs),
    
    q_lc = 1 - exp(-mx_lc),
    
    q_krig = 1 - exp(-mx_gp)
    
  )
summary(df_actuarial$q_obs)

summary(df_actuarial$q_lc)

summary(df_actuarial$q_krig)
df_actuarial <- df_actuarial %>%
  mutate(
    p_obs = 1 - q_obs,
    p_lc = 1 - q_lc,
    p_krig = 1 - q_krig
  )

summary_p <- data.frame(
  Surface = c("Observée", "Lee-Carter", "Krigeage universel"),
  Minimum = c(min(df_actuarial$p_obs), min(df_actuarial$p_lc), min(df_actuarial$p_krig)),
  Moyenne = c(mean(df_actuarial$p_obs), mean(df_actuarial$p_lc), mean(df_actuarial$p_krig)),
  Mediane = c(median(df_actuarial$p_obs), median(df_actuarial$p_lc), median(df_actuarial$p_krig)),
  Maximum = c(max(df_actuarial$p_obs), max(df_actuarial$p_lc), max(df_actuarial$p_krig))
)

summary_p


life_table_2018 <- df_actuarial %>%
  
  filter(Year == 2018) %>%
  
  arrange(Age) %>%
  
  select(
    Age,
    q_lc,
    q_krig
  )

life_table_2018$l_surv_lc <- NA
life_table_2018$l_surv_krig <- NA

life_table_2018$l_surv_lc[1] <- 100000
life_table_2018$l_surv_krig[1] <- 100000

for(i in 2:nrow(life_table_2018)){
  
  life_table_2018$l_surv_lc[i] <-
    life_table_2018$l_surv_lc[i-1] *
    (1 - life_table_2018$q_lc[i-1])
  
  life_table_2018$l_surv_krig[i] <-
    life_table_2018$l_surv_krig[i-1] *
    (1 - life_table_2018$q_krig[i-1])
  
}

head(life_table_2018)

tail(life_table_2018)

life65 <- life_table_2018 %>%
  filter(Age >= 65)

# ---- Lee-Carter ----

lx65_lc <- life65$l_surv_lc[1]

life65 <- life65 %>%
  mutate(
    tpx_lc = l_surv_lc / lx65_lc
  )

e65_lc <- sum(life65$tpx_lc)

# ---- Krigeage universel ----

lx65_krig <- life65$l_surv_krig[1]

life65 <- life65 %>%
  mutate(
    tpx_krig = l_surv_krig / lx65_krig
  )

e65_krig <- sum(life65$tpx_krig)

e65_lc
e65_krig

df_gp_test <- df_gp_test %>%
  
  mutate(
    
    ic_width =
      upper95 - lower95
    
  )

summary(df_gp_test$ic_width)

mean_ic_width <- mean(df_gp_test$ic_width)

mean_ic_width
names(df_gp_test)
df_gp_test <- df_gp_test %>%
  
  mutate(
    
    q025_gp =
      pred_gp - 1.96 * sd_gp,
    
    q975_gp =
      pred_gp + 1.96 * sd_gp
    
  )
summary(df_gp_test$q025_gp)

summary(df_gp_test$q975_gp)
i <- 0.02

v <- 1 / (1 + i)

life65 <- life65 %>%
  
  mutate(
    
    discount =
      v^(0:(nrow(life65)-1))
    
  )

# ---- Rente Lee-Carter ----

ax_lc <- sum(
  life65$discount * life65$tpx_lc
)

# ---- Rente Krigeage ----

ax_krig <- sum(
  life65$discount * life65$tpx_krig
)

ax_lc
ax_krig

R <- 1000000

PM_lc <- R * ax_lc
PM_krig <- R * ax_krig

PM_lc
PM_krig

ecart_PM <- PM_lc - PM_krig
ecart_PM
# =========================================================
# BLOC 1 — Hyperparamètres et métriques clés
# =========================================================
cat("=== HYPERPARAMÈTRES GP ===\n")
cat("theta_x =", gp_final@covariance@range.val[1], "\n")
cat("theta_t =", gp_final@covariance@range.val[2], "\n")
cat("sigma2  =", gp_final@covariance@sd2, "\n")
cat("nugget  =", gp_final@covariance@nugget, "\n")
cat("beta    =", gp_final@trend.coef, "\n")

cat("\n=== COUVERTURES ===\n")
cat("coverage_gp   =", coverage_global, "\n")
cat("coverage_lc   =", coverage_lc_global, "\n")
cat("mean_ic_width =", mean_ic_width, "\n")

cat("\n=== LEE-CARTER ===\n")
cat("variance_pc1 =", variance_pc1, "\n")
cat("bias_lc_test =", bias_lc_test, "\n")
cat("sigma_lc     =", sigma_lc, "\n")

cat("\n=== ACTUARIAT ===\n")
cat("e65_lc   =", e65_lc, "\n")
cat("e65_krig =", e65_krig, "\n")
cat("ax_lc    =", ax_lc, "\n")
cat("ax_krig  =", ax_krig, "\n")
cat("PM_lc    =", PM_lc, "\n")
cat("PM_krig  =", PM_krig, "\n")

cat("\n=== MONOTONIE ===\n")
cat("total_violations =", total_violations, "\n")
cat("violation_rate   =", violation_rate, "\n")
print(violations_by_year)

cat("\n=== RÉGULARITÉ ===\n")
print(summary_regularity)
print(regularity_by_year)

# =========================================================
# BLOC 2 — MAE par tranche d'âge (nouveau)
# =========================================================
library(dplyr)

mae_by_age_group_lc <- df_lc_test_compare %>%
  mutate(Tranche = case_when(
    Age <= 60 ~ "45-60",
    Age <= 75 ~ "61-75",
    TRUE      ~ "76-90"
  )) %>%
  group_by(Tranche) %>%
  summarise(MAE_LC = mean(abs(residual_lc_test)))

mae_by_age_group_gp <- df_gp_test %>%
  mutate(Tranche = case_when(
    Age <= 60 ~ "45-60",
    Age <= 75 ~ "61-75",
    TRUE      ~ "76-90"
  )) %>%
  group_by(Tranche) %>%
  summarise(MAE_GP = mean(abs(residual_gp)))

mae_comparison <- mae_by_age_group_lc %>%
  left_join(mae_by_age_group_gp, by = "Tranche") %>%
  mutate(Reduction = round((MAE_LC - MAE_GP) / MAE_LC * 100, 1))

print(mae_comparison)

# =========================================================
# BLOC 1 — Valeurs à confirmer
# =========================================================
cat("coverage_gp   =", coverage_global, "\n")
cat("coverage_lc   =", coverage_lc_global, "\n")
cat("mean_ic_width =", mean_ic_width, "\n")
cat("variance_pc1  =", variance_pc1, "\n")
cat("bias_lc_test  =", bias_lc_test, "\n")

# =========================================================
# BLOC 2 — MAE par tranche d'âge
# =========================================================
mae_lc <- df_lc_test_compare %>%
  mutate(Tranche = case_when(
    Age <= 60 ~ "45-60",
    Age <= 75 ~ "61-75",
    TRUE      ~ "76-90"
  )) %>%
  group_by(Tranche) %>%
  summarise(MAE_LC = mean(abs(residual_lc_test)))

mae_gp <- df_gp_test %>%
  mutate(Tranche = case_when(
    Age <= 60 ~ "45-60",
    Age <= 75 ~ "61-75",
    TRUE      ~ "76-90"
  )) %>%
  group_by(Tranche) %>%
  summarise(MAE_GP = mean(abs(residual_gp)))

mae_comparison <- mae_lc %>%
  left_join(mae_gp, by = "Tranche") %>%
  mutate(Reduction = round((MAE_LC - MAE_GP)/MAE_LC*100, 1))

print(mae_comparison)

# =========================================================
# BLOC 1 — IC sur q_x (propagation delta)
# =========================================================

# IC sur les taux de mortalité → IC sur q_x
df_gp_test <- df_gp_test %>%
  mutate(
    # Bornes IC sur f = log m
    lower_f = pred_gp - 1.96 * sd_gp,
    upper_f = pred_gp + 1.96 * sd_gp,
    
    # Propagation vers m = exp(f)
    lower_m = exp(lower_f),
    upper_m = exp(upper_f),
    
    # Propagation vers q = 1 - exp(-m)
    lower_q = 1 - exp(-lower_m),
    upper_q = 1 - exp(-upper_m),
    
    # Largeur IC sur q
    width_q = upper_q - lower_q
  )

cat("=== IC sur q_x ===\n")
cat("Largeur moyenne IC q_x :", mean(df_gp_test$width_q), "\n")
cat("Largeur min IC q_x :", min(df_gp_test$width_q), "\n")
cat("Largeur max IC q_x :", max(df_gp_test$width_q), "\n")

# =========================================================
# BLOC 2 — IC sur e_65 et rente (scénarios pessimiste/optimiste)
# =========================================================

# Scénario central (déjà calculé)
cat("\n=== Scénario central ===\n")
cat("e65_lc   =", e65_lc, "\n")
cat("e65_krig =", e65_krig, "\n")
cat("ax_lc    =", ax_lc, "\n")
cat("ax_krig  =", ax_krig, "\n")

# Scénario optimiste GP (borne basse mortalité = Q2.5%)
life65_opt <- df_gp_test %>%
  filter(Year == 2018, Age >= 65) %>%
  arrange(Age) %>%
  mutate(
    q_opt = 1 - exp(-exp(lower_f)),
    p_opt = 1 - q_opt
  )

lx_opt <- 100000
tpx_opt <- numeric(nrow(life65_opt))
tpx_opt[1] <- 1
for(i in 2:nrow(life65_opt)) {
  tpx_opt[i] <- tpx_opt[i-1] * life65_opt$p_opt[i-1]
}

e65_opt <- sum(tpx_opt)

v <- 1 / 1.02
discount <- v^(0:(nrow(life65_opt)-1))
ax_opt <- sum(discount * tpx_opt)
PM_opt <- 1000000 * ax_opt

# Scénario pessimiste GP (borne haute mortalité = Q97.5%)
life65_pes <- df_gp_test %>%
  filter(Year == 2018, Age >= 65) %>%
  arrange(Age) %>%
  mutate(
    q_pes = 1 - exp(-exp(upper_f)),
    p_pes = 1 - q_pes
  )

lx_pes <- 100000
tpx_pes <- numeric(nrow(life65_pes))
tpx_pes[1] <- 1
for(i in 2:nrow(life65_pes)) {
  tpx_pes[i] <- tpx_pes[i-1] * life65_pes$p_pes[i-1]
}

e65_pes <- sum(tpx_pes)
ax_pes <- sum(discount * tpx_pes)
PM_pes <- 1000000 * ax_pes

cat("\n=== Scénario optimiste GP (Q2.5%) ===\n")
cat("e65_opt =", e65_opt, "\n")
cat("ax_opt  =", ax_opt, "\n")
cat("PM_opt  =", PM_opt, "\n")

cat("\n=== Scénario pessimiste GP (Q97.5%) ===\n")
cat("e65_pes =", e65_pes, "\n")
cat("ax_pes  =", ax_pes, "\n")
cat("PM_pes  =", PM_pes, "\n")

cat("\n=== Écarts ===\n")
cat("Écart e65 (opt-pes) =", e65_opt - e65_pes, "\n")
cat("Écart PM (opt-pes)  =", PM_opt - PM_pes, "\n")

# =========================================================
# BLOC 3 — Table de survie complète
# =========================================================

life_table_complete <- life_table_2018 %>%
  filter(Age %in% seq(45, 90, by = 5)) %>%
  select(Age, l_surv_lc, l_surv_krig) %>%
  mutate(
    l_surv_lc   = round(l_surv_lc),
    l_surv_krig = round(l_surv_krig),
    Ecart       = l_surv_krig - l_surv_lc
  )

print(life_table_complete)

# =========================================================
# BLOC 4 — Vérification valeurs IC
# =========================================================

cat("\n=== IC sur f (log-mortalité) ===\n")
cat("Largeur min IC f :", min(df_gp_test$upper95 - df_gp_test$lower95), "\n")
cat("Largeur max IC f :", max(df_gp_test$upper95 - df_gp_test$lower95), "\n")
cat("Largeur moy IC f :", mean(df_gp_test$upper95 - df_gp_test$lower95), "\n")



# =========================================================
# FIGURE 1 — Table de survie LC vs Krigeage universel
# =========================================================

library(ggplot2)
library(dplyr)

df_survie_plot <- data.frame(
  Age = seq(45, 90, by = 1),
  LC  = life_table_2018$l_surv_lc,
  Krig = life_table_2018$l_surv_krig
) %>%
  tidyr::pivot_longer(
    cols = c(LC, Krig),
    names_to = "Modele",
    values_to = "Survivants"
  ) %>%
  mutate(
    Modele = recode(
      Modele,
      "LC"   = "Lee--Carter",
      "Krig" = "Krigeage universel"
    )
  )

p_survie <- ggplot(df_survie_plot,
                   aes(x = Age,
                       y = Survivants,
                       color = Modele,
                       group = Modele)) +
  geom_line(linewidth = 1.2) +
  scale_y_continuous(
    labels = scales::comma,
    limits = c(0, 100000)
  ) +
  scale_x_continuous(
    breaks = seq(45, 90, by = 5)
  ) +
  labs(
    title = "Tables de survie reconstruites pour 2018",
    subtitle = expression(l[45] == 100000),
    x     = "Âge",
    y     = "Nombre de survivants",
    color = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, color = "grey50"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_survie

ggsave(
  "table_survie_compare.png",
  plot   = p_survie,
  width  = 9,
  height = 6,
  dpi    = 300
)

# =========================================================
# FIGURE 2 — Scénarios actuariels (e_65 et provision)
# =========================================================

scenarios <- data.frame(
  Scenario = factor(
    c("Pessimiste\n(Q97.5%)",
      "Central\n(GP)",
      "Lee-Carter",
      "Optimiste\n(Q2.5%)"),
    levels = c("Pessimiste\n(Q97.5%)",
               "Central\n(GP)",
               "Lee-Carter",
               "Optimiste\n(Q2.5%)")
  ),
  e65       = c(17.191, 17.752, 17.765, 18.294),
  Provision = c(14316289, 14721592, 14730814, 15112454),
  Type      = c("GP", "GP", "LC", "GP")
)

# Figure 2a — e_65 par scénario
p_e65_scenarios <- ggplot(
  scenarios,
  aes(x = Scenario,
      y = e65,
      fill = Type)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = round(e65, 3)),
    vjust = -0.5,
    size  = 4
  ) +
  scale_fill_manual(
    values = c("GP" = "#2196F3",
               "LC" = "#FF5722"),
    labels = c("GP" = "Krigeage universel",
               "LC" = "Lee--Carter")
  ) +
  scale_y_continuous(
    limits = c(0, 20),
    breaks = seq(0, 20, by = 2)
  ) +
  labs(
    title = "Espérance de vie à 65 ans selon les scénarios",
    x     = "Scénario",
    y     = expression(e[65] ~ "(années)"),
    fill  = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(hjust = 0.5, face = "bold"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_e65_scenarios

ggsave(
  "scenarios_e65.png",
  plot   = p_e65_scenarios,
  width  = 9,
  height = 6,
  dpi    = 300
)

# Figure 2b — Provisions par scénario
p_provision_scenarios <- ggplot(
  scenarios,
  aes(x = Scenario,
      y = Provision,
      fill = Type)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = scales::comma(round(Provision))),
    vjust = -0.5,
    size  = 3.5
  ) +
  scale_fill_manual(
    values = c("GP" = "#2196F3",
               "LC" = "#FF5722"),
    labels = c("GP" = "Krigeage universel",
               "LC" = "Lee--Carter")
  ) +
  scale_y_continuous(
    labels = scales::comma,
    limits = c(0, 17000000)
  ) +
  labs(
    title = "Provisions pour R = 1 000 000 selon les scénarios",
    x     = "Scénario",
    y     = "Provision (unités monétaires)",
    fill  = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(hjust = 0.5, face = "bold"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_provision_scenarios

ggsave(
  "scenarios_provision.png",
  plot   = p_provision_scenarios,
  width  = 9,
  height = 6,
  dpi    = 300
)

# =========================================================
# SENSIBILITÉ AU TAUX i
# =========================================================

life65_central <- df_gp_test %>%
  filter(Year == 2018, Age >= 65) %>%
  arrange(Age) %>%
  mutate(
    q_krig = 1 - exp(-exp(pred_gp)),
    p_krig = 1 - q_krig,
    q_lc   = 1 - exp(-exp(lc_fit[Year == 2018 &
                                   Age >= 65])),
    p_lc   = 1 - q_lc
  )

# Reconstruire tpx pour chaque taux
calc_ax <- function(p_vec, i_rate) {
  n <- length(p_vec)
  tpx <- numeric(n)
  tpx[1] <- 1
  for(k in 2:n) {
    tpx[k] <- tpx[k-1] * p_vec[k-1]
  }
  v <- 1 / (1 + i_rate)
  discount <- v^(0:(n-1))
  sum(discount * tpx)
}

taux_list <- c(0.01, 0.015, 0.02, 0.025, 0.03)

sensitivity <- data.frame(
  Taux      = taux_list,
  ax_lc     = NA,
  ax_krig   = NA,
  ax_opt    = NA,
  ax_pes    = NA
)

for(j in seq_along(taux_list)) {
  i_rate <- taux_list[j]
  
  sensitivity$ax_lc[j] <- calc_ax(
    life65$p_lc,
    i_rate
  )
  sensitivity$ax_krig[j] <- calc_ax(
    life65$tpx_krig,
    i_rate
  )
  sensitivity$ax_opt[j] <- calc_ax(
    life65_opt$p_opt,
    i_rate
  )
  sensitivity$ax_pes[j] <- calc_ax(
    life65_pes$p_pes,
    i_rate
  )
}

sensitivity <- sensitivity %>%
  mutate(
    PM_lc   = round(1000000 * ax_lc),
    PM_krig = round(1000000 * ax_krig),
    PM_opt  = round(1000000 * ax_opt),
    PM_pes  = round(1000000 * ax_pes),
    Ecart_LC_Krig = PM_lc - PM_krig,
    Amplitude_IC  = PM_opt - PM_pes
  )

print(sensitivity[, c("Taux", "PM_lc", "PM_krig",
                      "Ecart_LC_Krig", "Amplitude_IC")])

# =========================================================
# TABLEAU q_x PAR ÂGE CLÉS
# =========================================================

ages_cles <- c(50, 55, 60, 65, 70, 75, 80, 85, 90)

df_qx_compare <- df_actuarial %>%
  filter(Year == 2018,
         Age %in% ages_cles) %>%
  arrange(Age) %>%
  select(Age, q_obs, q_lc, q_krig) %>%
  mutate(
    q_obs  = round(q_obs,  5),
    q_lc   = round(q_lc,   5),
    q_krig = round(q_krig, 5),
    Ecart_LC_Krig = round(q_lc - q_krig, 5)
  )

print(df_qx_compare)

# =========================================================
# FIGURE 3 — Sensibilité au taux i
# =========================================================

library(tidyr)

sensitivity_long <- sensitivity %>%
  select(Taux, PM_lc, PM_krig, PM_opt, PM_pes) %>%
  pivot_longer(
    cols      = c(PM_lc, PM_krig, PM_opt, PM_pes),
    names_to  = "Scenario",
    values_to = "Provision"
  ) %>%
  mutate(
    Scenario = recode(
      Scenario,
      "PM_lc"   = "Lee-Carter",
      "PM_krig" = "Krigeage central",
      "PM_opt"  = "Krigeage optimiste",
      "PM_pes"  = "Krigeage pessimiste"
    ),
    Taux_pct = paste0(Taux * 100, "%")
  )

p_sensitivity <- ggplot(
  sensitivity_long,
  aes(x     = Taux,
      y     = Provision,
      color = Scenario,
      group = Scenario)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(
    breaks = taux_list,
    labels = paste0(taux_list * 100, "%")
  ) +
  labs(
    title = "Sensibilité des provisions au taux technique",
    x     = "Taux technique i",
    y     = "Provision (unités monétaires)",
    color = "Scénario"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(hjust = 0.5, face = "bold"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_sensitivity

ggsave(
  "sensibilite_taux.png",
  plot   = p_sensitivity,
  width  = 9,
  height = 6,
  dpi    = 300
)
# =========================================================
# CORRECTION — Sensibilité au taux i
# =========================================================

# Reconstruire life65 correctement avec p_lc et p_krig
life65_fixed <- df_actuarial %>%
  filter(Year == 2018, Age >= 65) %>%
  arrange(Age)

# Vérifier les colonnes disponibles
names(life65_fixed)

# Calculer tpx LC
lx65_lc <- life65_fixed$p_lc[1]

tpx_lc_vec <- numeric(nrow(life65_fixed))
tpx_lc_vec[1] <- 1
for(i in 2:nrow(life65_fixed)) {
  tpx_lc_vec[i] <- tpx_lc_vec[i-1] *
    life65_fixed$p_lc[i-1]
}

# Calculer tpx krigeage
tpx_krig_vec <- numeric(nrow(life65_fixed))
tpx_krig_vec[1] <- 1
for(i in 2:nrow(life65_fixed)) {
  tpx_krig_vec[i] <- tpx_krig_vec[i-1] *
    life65_fixed$p_krig[i-1]
}

# Recalculer tpx optimiste et pessimiste
# Optimiste : mortalité basse (Q2.5%)
life65_opt2 <- df_gp_test %>%
  filter(Year == 2018, Age >= 65) %>%
  arrange(Age) %>%
  mutate(
    q_opt = 1 - exp(-exp(lower95)),
    p_opt = 1 - q_opt
  )

tpx_opt_vec <- numeric(nrow(life65_opt2))
tpx_opt_vec[1] <- 1
for(i in 2:nrow(life65_opt2)) {
  tpx_opt_vec[i] <- tpx_opt_vec[i-1] *
    life65_opt2$p_opt[i-1]
}

# Pessimiste : mortalité haute (Q97.5%)
life65_pes2 <- df_gp_test %>%
  filter(Year == 2018, Age >= 65) %>%
  arrange(Age) %>%
  mutate(
    q_pes = 1 - exp(-exp(upper95)),
    p_pes = 1 - q_pes
  )

tpx_pes_vec <- numeric(nrow(life65_pes2))
tpx_pes_vec[1] <- 1
for(i in 2:nrow(life65_pes2)) {
  tpx_pes_vec[i] <- tpx_pes_vec[i-1] *
    life65_pes2$p_pes[i-1]
}

# Fonction calcul rente
calc_ax <- function(tpx_vec, i_rate) {
  n <- length(tpx_vec)
  v <- 1 / (1 + i_rate)
  discount <- v^(0:(n-1))
  sum(discount * tpx_vec)
}

# Tableau sensibilité
taux_list <- c(0.01, 0.015, 0.02, 0.025, 0.03)

sensitivity <- data.frame(
  Taux = taux_list
)

sensitivity$ax_lc   <- sapply(taux_list,
                              function(i) calc_ax(tpx_lc_vec, i))
sensitivity$ax_krig <- sapply(taux_list,
                              function(i) calc_ax(tpx_krig_vec, i))
sensitivity$ax_opt  <- sapply(taux_list,
                              function(i) calc_ax(tpx_opt_vec, i))
sensitivity$ax_pes  <- sapply(taux_list,
                              function(i) calc_ax(tpx_pes_vec, i))

sensitivity <- sensitivity %>%
  mutate(
    PM_lc         = round(1000000 * ax_lc),
    PM_krig       = round(1000000 * ax_krig),
    PM_opt        = round(1000000 * ax_opt),
    PM_pes        = round(1000000 * ax_pes),
    Ecart_LC_Krig = PM_lc - PM_krig,
    Amplitude_IC  = PM_opt - PM_pes
  )

print(sensitivity[, c("Taux", "PM_lc", "PM_krig",
                      "Ecart_LC_Krig", "Amplitude_IC")])

# =========================================================
# FIGURE sensibilité corrigée
# =========================================================

library(tidyr)

sensitivity_long <- sensitivity %>%
  select(Taux, PM_lc, PM_krig, PM_opt, PM_pes) %>%
  pivot_longer(
    cols      = c(PM_lc, PM_krig, PM_opt, PM_pes),
    names_to  = "Scenario",
    values_to = "Provision"
  ) %>%
  mutate(
    Scenario = recode(
      Scenario,
      "PM_lc"   = "Lee-Carter",
      "PM_krig" = "Krigeage central",
      "PM_opt"  = "Krigeage optimiste",
      "PM_pes"  = "Krigeage pessimiste"
    )
  )

p_sensitivity <- ggplot(
  sensitivity_long,
  aes(x     = Taux,
      y     = Provision,
      color = Scenario,
      group = Scenario)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_y_continuous(
    labels = scales::comma,
    limits = c(12000000, 18000000)
  ) +
  scale_x_continuous(
    breaks = taux_list,
    labels = paste0(taux_list * 100, "%")
  ) +
  scale_color_manual(
    values = c(
      "Lee-Carter"         = "#FF5722",
      "Krigeage central"   = "#2196F3",
      "Krigeage optimiste" = "#4CAF50",
      "Krigeage pessimiste"= "#9C27B0"
    )
  ) +
  labs(
    title = "Sensibilité des provisions au taux technique",
    subtitle = expression(R == 1~000~000),
    x     = "Taux technique i",
    y     = "Provision (unités monétaires)",
    color = "Scénario"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(hjust = 0.5,
                                 face  = "bold"),
    plot.subtitle = element_text(hjust = 0.5,
                                 color = "grey50"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_sensitivity

ggsave(
  "sensibilite_taux.png",
  plot   = p_sensitivity,
  width  = 9,
  height = 6,
  dpi    = 300
)

# =========================================================
# FIGURE table de survie 
# =========================================================

df_survie_plot <- life_table_2018 %>%
  select(Age, l_surv_lc, l_surv_krig) %>%
  pivot_longer(
    cols      = c(l_surv_lc, l_surv_krig),
    names_to  = "Modele",
    values_to = "Survivants"
  ) %>%
  mutate(
    Modele = recode(
      Modele,
      "l_surv_lc"   = "Lee--Carter",
      "l_surv_krig" = "Krigeage universel"
    )
  )

p_survie <- ggplot(df_survie_plot,
                   aes(x     = Age,
                       y     = Survivants,
                       color = Modele,
                       group = Modele)) +
  geom_line(linewidth = 1.2) +
  scale_y_continuous(
    labels = scales::comma,
    limits = c(0, 100000)
  ) +
  scale_x_continuous(
    breaks = seq(45, 90, by = 5)
  ) +
  scale_color_manual(
    values = c(
      "Lee--Carter"       = "#FF5722",
      "Krigeage universel"= "#2196F3"
    )
  ) +
  labs(
    title    = "Tables de survie reconstruites pour 2018",
    subtitle = expression(l[45] == 100~000),
    x        = "Âge",
    y        = "Nombre de survivants",
    color    = "Modèle"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(hjust = 0.5,
                                 face  = "bold"),
    plot.subtitle = element_text(hjust = 0.5,
                                 color = "grey50"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_survie

ggsave(
  "table_survie_compare.png",
  plot   = p_survie,
  width  = 9,
  height = 6,
  dpi    = 300
)                                                                                                                                                             
# =========================================================
# VERSION SIMPLIFIÉE — Sensibilité taux i
# =========================================================

# Utiliser directement les vecteurs déjà calculés
# dans votre code original

# Vérifier ce qui existe :
ls(pattern = "tpx|life65|p_lc|p_krig")

# Si life65 existe avec tpx_lc et tpx_krig :
print(names(life65))

# Sinon reconstruire simplement :
life2018 <- df_actuarial %>%
  filter(Year == 2018) %>%
  arrange(Age)

life65_simple <- life2018 %>%
  filter(Age >= 65)

# tpx krigeage
n <- nrow(life65_simple)
tpx_k <- numeric(n)
tpx_k[1] <- 1
for(i in 2:n) {
  tpx_k[i] <- tpx_k[i-1] * life65_simple$p_krig[i-1]
}

# tpx LC
tpx_l <- numeric(n)
tpx_l[1] <- 1
for(i in 2:n) {
  tpx_l[i] <- tpx_l[i-1] * life65_simple$p_lc[i-1]
}

# tpx optimiste
tpx_o <- numeric(n)
tpx_o[1] <- 1
for(i in 2:n) {
  tpx_o[i] <- tpx_o[i-1] *
    (1 - (1 - exp(-exp(
      df_gp_test$lower95[
        df_gp_test$Year == 2018 &
          df_gp_test$Age == life65_simple$Age[i-1]
      ]
    ))))
}

# tpx pessimiste
tpx_p <- numeric(n)
tpx_p[1] <- 1
for(i in 2:n) {
  tpx_p[i] <- tpx_p[i-1] *
    (1 - (1 - exp(-exp(
      df_gp_test$upper95[
        df_gp_test$Year == 2018 &
          df_gp_test$Age == life65_simple$Age[i-1]
      ]
    ))))
}

# Tableau sensibilité
taux_list <- c(0.01, 0.015, 0.02, 0.025, 0.03)

calc_ax2 <- function(tpx, i) {
  v <- 1/(1+i)
  sum(v^(0:(length(tpx)-1)) * tpx)
}

sensitivity <- data.frame(
  Taux        = taux_list,
  PM_lc       = sapply(taux_list,
                       function(i) round(1e6*calc_ax2(tpx_l,i))),
  PM_krig     = sapply(taux_list,
                       function(i) round(1e6*calc_ax2(tpx_k,i))),
  PM_opt      = sapply(taux_list,
                       function(i) round(1e6*calc_ax2(tpx_o,i))),
  PM_pes      = sapply(taux_list,
                       function(i) round(1e6*calc_ax2(tpx_p,i)))
) %>%
  mutate(
    Ecart_LC_Krig = PM_lc - PM_krig,
    Amplitude_IC  = PM_opt - PM_pes
  )

print(sensitivity)

# Figure sensibilité
library(tidyr)
library(ggplot2)

sens_long <- sensitivity %>%
  select(Taux, PM_lc, PM_krig, PM_opt, PM_pes) %>%
  pivot_longer(-Taux,
               names_to  = "Scenario",
               values_to = "Provision") %>%
  mutate(
    Scenario = recode(Scenario,
                      "PM_lc"   = "Lee-Carter",
                      "PM_krig" = "Krigeage central",
                      "PM_opt"  = "Krigeage optimiste",
                      "PM_pes"  = "Krigeage pessimiste"
    )
  )

p_sens <- ggplot(sens_long,
                 aes(x = Taux,
                     y = Provision,
                     color = Scenario,
                     group = Scenario)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(
    breaks = taux_list,
    labels = paste0(taux_list*100, "%")
  ) +
  scale_color_manual(values = c(
    "Lee-Carter"          = "#FF5722",
    "Krigeage central"    = "#2196F3",
    "Krigeage optimiste"  = "#4CAF50",
    "Krigeage pessimiste" = "#9C27B0"
  )) +
  labs(
    title = "Sensibilité des provisions au taux technique",
    subtitle = "R = 1 000 000, âge 65 ans, année 2018",
    x     = "Taux technique i",
    y     = "Provision (unités monétaires)",
    color = "Scénario"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, color = "grey50"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

p_sens

ggsave("sensibilite_taux.png",
       plot = p_sens,
       width = 9, height = 6, dpi = 300)



