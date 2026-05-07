#!/usr/bin/env Rscript

options(stringsAsFactors = FALSE)

find_dataset <- function() {
  env_path <- Sys.getenv("WORLD_HAPPINESS_CSV", unset = "")
  candidates <- c(
    env_path,
    file.path(
      Sys.getenv("HOME"),
      ".cache",
      "kagglehub",
      "datasets",
      "elvisbui",
      "world-happiness-report-2005-2025-panel",
      "versions",
      "1",
      "world_happiness_report_2005_2025.csv"
    ),
    file.path(getwd(), "world_happiness_report_2005_2025.csv")
  )

  for (candidate in candidates) {
    if (nzchar(candidate) && file.exists(candidate)) {
      return(normalizePath(candidate))
    }
  }

  stop(
    paste(
      "No se encontro el CSV del dataset.",
      "Define WORLD_HAPPINESS_CSV o coloca world_happiness_report_2005_2025.csv",
      "en el directorio actual."
    )
  )
}

csv_path <- find_dataset()
output_dir <- "salidas"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

message("Leyendo dataset desde: ", csv_path)
df <- read.csv(csv_path, check.names = FALSE)

analysis_vars <- c(
  "explained_log_gdp_per_capita",
  "explained_social_support",
  "explained_healthy_life_expectancy",
  "explained_freedom",
  "explained_generosity",
  "explained_corruption",
  "dystopia_plus_residual"
)

required_cols <- c("year", "country", "rank_in_year", "happiness_score", analysis_vars)
missing_cols <- setdiff(required_cols, names(df))
if (length(missing_cols) > 0) {
  stop("Faltan columnas requeridas: ", paste(missing_cols, collapse = ", "))
}

missing_summary <- data.frame(
  variable = names(df),
  missing_values = vapply(df, function(x) sum(is.na(x)), integer(1)),
  missing_share = round(vapply(df, function(x) mean(is.na(x)), numeric(1)), 4)
)
write.csv(missing_summary, file.path(output_dir, "faltantes.csv"), row.names = FALSE)

year_summary <- as.data.frame(table(df$year))
names(year_summary) <- c("year", "observations")
year_summary$year <- as.integer(as.character(year_summary$year))
write.csv(year_summary, file.path(output_dir, "observaciones_por_anio.csv"), row.names = FALSE)

complete_df <- df[complete.cases(df[, c("happiness_score", analysis_vars)]), ]
complete_df <- complete_df[order(complete_df$country, complete_df$year), ]

descriptive_summary <- data.frame(
  variable = c("happiness_score", analysis_vars),
  mean = round(vapply(complete_df[, c("happiness_score", analysis_vars)], mean, numeric(1)), 4),
  sd = round(vapply(complete_df[, c("happiness_score", analysis_vars)], sd, numeric(1)), 4),
  min = round(vapply(complete_df[, c("happiness_score", analysis_vars)], min, numeric(1)), 4),
  max = round(vapply(complete_df[, c("happiness_score", analysis_vars)], max, numeric(1)), 4)
)
write.csv(descriptive_summary, file.path(output_dir, "resumen_descriptivo.csv"), row.names = FALSE)

# PCA sobre los componentes explicativos estandarizados.
pca_model <- prcomp(complete_df[, analysis_vars], center = TRUE, scale. = TRUE)
pca_importance <- summary(pca_model)$importance
pca_variance <- data.frame(
  component = colnames(pca_model$x),
  standard_deviation = as.numeric(pca_importance[1, ]),
  variance_proportion = as.numeric(pca_importance[2, ]),
  cumulative_proportion = as.numeric(pca_importance[3, ])
)
write.csv(pca_variance, file.path(output_dir, "pca_varianza.csv"), row.names = FALSE)

pca_loadings <- data.frame(
  variable = rownames(pca_model$rotation),
  round(pca_model$rotation, 4),
  row.names = NULL,
  check.names = FALSE
)
write.csv(pca_loadings, file.path(output_dir, "pca_cargas.csv"), row.names = FALSE)

pca_scores <- data.frame(
  year = complete_df$year,
  country = complete_df$country,
  PC1 = pca_model$x[, 1],
  PC2 = pca_model$x[, 2],
  PC3 = pca_model$x[, 3]
)
write.csv(pca_scores, file.path(output_dir, "pca_scores.csv"), row.names = FALSE)

png(file.path(output_dir, "pca_scree.png"), width = 1200, height = 800, res = 150)
barplot(
  pca_variance$variance_proportion,
  names.arg = pca_variance$component,
  col = "steelblue3",
  border = NA,
  main = "PCA: proporcion de varianza explicada",
  xlab = "Componente principal",
  ylab = "Proporcion de varianza"
)
lines(
  x = seq_along(pca_variance$cumulative_proportion),
  y = pca_variance$cumulative_proportion,
  type = "b",
  pch = 19,
  lwd = 2,
  col = "firebrick3"
)
legend(
  "topright",
  legend = c("Varianza individual", "Varianza acumulada"),
  fill = c("steelblue3", NA),
  border = c(NA, NA),
  lty = c(NA, 1),
  pch = c(NA, 19),
  col = c("steelblue3", "firebrick3"),
  bty = "n"
)
dev.off()

# Evaluacion de k-means para varios valores de k.
scaled_matrix <- scale(complete_df[, analysis_vars])
distance_matrix <- dist(scaled_matrix)

cluster_eval <- do.call(
  rbind,
  lapply(2:6, function(k) {
    set.seed(123)
    km <- kmeans(scaled_matrix, centers = k, nstart = 50)
    sil <- cluster::silhouette(km$cluster, distance_matrix)
    data.frame(
      k = k,
      total_withinss = km$tot.withinss,
      average_silhouette = mean(sil[, 3])
    )
  })
)
write.csv(cluster_eval, file.path(output_dir, "kmeans_evaluacion.csv"), row.names = FALSE)

# Se usa k = 3 para obtener una segmentacion interpretable en tres perfiles.
set.seed(123)
kmeans_model <- kmeans(scaled_matrix, centers = 3, nstart = 50)
complete_df$cluster <- kmeans_model$cluster

cluster_profiles <- aggregate(
  complete_df[, c("happiness_score", analysis_vars)],
  by = list(cluster = complete_df$cluster),
  FUN = mean
)
ordered_clusters <- cluster_profiles[order(cluster_profiles$happiness_score), "cluster"]
cluster_labels <- c("Bienestar bajo", "Bienestar medio", "Bienestar alto")
names(cluster_labels) <- ordered_clusters
complete_df$cluster_label <- factor(
  cluster_labels[as.character(complete_df$cluster)],
  levels = c("Bienestar bajo", "Bienestar medio", "Bienestar alto")
)

cluster_profiles_labeled <- aggregate(
  complete_df[, c("happiness_score", analysis_vars)],
  by = list(cluster = complete_df$cluster_label),
  FUN = mean
)
cluster_sizes <- as.data.frame(table(complete_df$cluster_label))
names(cluster_sizes) <- c("cluster", "n")

write.csv(cluster_profiles_labeled, file.path(output_dir, "kmeans_perfiles.csv"), row.names = FALSE)
write.csv(cluster_sizes, file.path(output_dir, "kmeans_tamanos.csv"), row.names = FALSE)

cluster_examples <- do.call(
  rbind,
  lapply(levels(complete_df$cluster_label), function(label) {
    cluster_rows <- complete_df[complete_df$cluster_label == label, c("year", "country", "happiness_score", "cluster_label")]
    cluster_rows <- cluster_rows[order(-cluster_rows$happiness_score), ]
    top_rows <- head(cluster_rows, 3)
    low_rows <- tail(cluster_rows, 3)
    rbind(top_rows, low_rows)
  })
)
write.csv(cluster_examples, file.path(output_dir, "kmeans_ejemplos.csv"), row.names = FALSE)

cluster_palette <- c(
  "Bienestar bajo" = "firebrick3",
  "Bienestar medio" = "goldenrod3",
  "Bienestar alto" = "steelblue3"
)

png(file.path(output_dir, "clusters_pca.png"), width = 1200, height = 800, res = 150)
plot(
  pca_model$x[, 1],
  pca_model$x[, 2],
  col = cluster_palette[as.character(complete_df$cluster_label)],
  pch = 19,
  xlab = "PC1",
  ylab = "PC2",
  main = "Observaciones en el plano PCA coloreadas por cluster"
)
legend(
  "topright",
  legend = names(cluster_palette),
  col = cluster_palette,
  pch = 19,
  bty = "n"
)
dev.off()

png(file.path(output_dir, "kmeans_silhouette.png"), width = 1200, height = 800, res = 150)
plot(
  cluster_eval$k,
  cluster_eval$average_silhouette,
  type = "b",
  pch = 19,
  col = "steelblue3",
  xlab = "Numero de clusters (k)",
  ylab = "Silhouette promedio",
  main = "Evaluacion de k-means por silhouette"
)
dev.off()

# Regresion logistica sobre mejora interanual del ranking.
panel_df <- complete_df[order(complete_df$country, complete_df$year), ]
same_country <- c(FALSE, panel_df$country[-1] == panel_df$country[-nrow(panel_df)])

for (var_name in c("rank_in_year", analysis_vars)) {
  previous_value <- c(NA, panel_df[[var_name]][-nrow(panel_df)])
  previous_value[!same_country] <- NA
  panel_df[[paste0("d_", var_name)]] <- panel_df[[var_name]] - previous_value
}

panel_df$rank_up <- ifelse(
  !is.na(panel_df$d_rank_in_year) & panel_df$d_rank_in_year < 0,
  1,
  ifelse(!is.na(panel_df$d_rank_in_year), 0, NA)
)

delta_vars <- paste0("d_", analysis_vars)
logit_df <- panel_df[!is.na(panel_df$rank_up), c("country", "year", "rank_up", delta_vars)]
logit_df[delta_vars] <- scale(logit_df[delta_vars])

logit_formula <- as.formula(paste("rank_up ~", paste(delta_vars, collapse = " + ")))
logit_model <- glm(logit_formula, data = logit_df, family = binomial())
null_model <- glm(rank_up ~ 1, data = logit_df, family = binomial())

predicted_probability <- predict(logit_model, type = "response")
predicted_class <- ifelse(predicted_probability >= 0.5, 1, 0)

tp <- sum(predicted_class == 1 & logit_df$rank_up == 1)
tn <- sum(predicted_class == 0 & logit_df$rank_up == 0)
fp <- sum(predicted_class == 1 & logit_df$rank_up == 0)
fn <- sum(predicted_class == 0 & logit_df$rank_up == 1)

logit_metrics <- data.frame(
  metric = c("accuracy", "sensitivity", "specificity", "mcfadden_r2", "n_observations"),
  value = c(
    mean(predicted_class == logit_df$rank_up),
    tp / (tp + fn),
    tn / (tn + fp),
    1 - as.numeric(logLik(logit_model) / logLik(null_model)),
    nrow(logit_df)
  )
)
write.csv(logit_metrics, file.path(output_dir, "logistica_metricas.csv"), row.names = FALSE)

logit_confusion <- data.frame(
  predicted = c("0", "0", "1", "1"),
  observed = c("0", "1", "0", "1"),
  n = c(tn, fn, fp, tp)
)
write.csv(logit_confusion, file.path(output_dir, "logistica_matriz_confusion.csv"), row.names = FALSE)

logit_coef <- summary(logit_model)$coefficients
logit_results <- data.frame(
  term = rownames(logit_coef),
  estimate = logit_coef[, "Estimate"],
  std_error = logit_coef[, "Std. Error"],
  z_value = logit_coef[, "z value"],
  p_value = logit_coef[, "Pr(>|z|)"],
  odds_ratio = exp(logit_coef[, "Estimate"]),
  row.names = NULL
)
write.csv(logit_results, file.path(output_dir, "logistica_coeficientes.csv"), row.names = FALSE)

coef_plot <- logit_results[logit_results$term != "(Intercept)", ]
coef_plot <- coef_plot[order(coef_plot$odds_ratio), ]

png(file.path(output_dir, "logistica_odds_ratios.png"), width = 1200, height = 800, res = 150)
dotchart(
  coef_plot$odds_ratio,
  labels = coef_plot$term,
  pch = 19,
  col = "steelblue3",
  main = "Regresion logistica: odds ratios estandarizados",
  xlab = "Odds ratio"
)
abline(v = 1, lty = 2, col = "firebrick3")
dev.off()

write.csv(complete_df, file.path(output_dir, "dataset_analitico.csv"), row.names = FALSE)
capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))

message("Analisis terminado. Revisa la carpeta: ", normalizePath(output_dir))
