options(stringsAsFactors = FALSE)

required_packages <- c(
  "readxl", "dplyr", "tidyr", "purrr", "ggplot2", "lubridate",
  "openxlsx", "scales", "stringr"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Instale os pacotes antes de rodar: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(lubridate)
library(scales)
library(stringr)

base_dir <- ""

files <- tibble::tribble(
  ~indicador, ~path,
  "atendimentos_psicossociais", file.path(base_dir, "psicossocial.xlsx"),
  "acolhimentos_iniciais",      file.path(base_dir, "acolhimento.xlsx"),
  "atendimentos_crise",         file.path(base_dir, "crise.xlsx"),
  "consultas_psicologos",       file.path(base_dir, "psicologo.xlsx"),
  "consultas_psiquiatras",      file.path(base_dir, "psiquiatria.xlsx")
)
out_dir <- file.path(getwd(), "\\Primeira Revisão\\Mahalanobis")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

periodo_pre_inicio <- as.Date("2018-01-01")
periodo_pre_fim <- as.Date("2024-04-01")
periodo_agudo_inicio <- as.Date("2024-05-01")
periodo_agudo_fim <- as.Date("2024-06-01")
periodo_recuperacao_inicio <- as.Date("2024-07-01")
periodo_recuperacao_fim <- as.Date("2024-11-01")
periodo_tardio_inicio <- as.Date("2024-12-01")
periodo_tardio_fim <- as.Date("2025-10-01")

usar_sazonalidade <- TRUE   
usar_taxa         <- FALSE  
limiar_z          <- 2      
indicador_sensibilidade <- "atendimentos_crise"  


read_indicator <- function(indicador, path) {
  if (!file.exists(path)) {
    stop("Arquivo nao encontrado: ", path, call. = FALSE)
  }
  
  raw <- readxl::read_excel(path) |>
    mutate(data = as.Date(data))
  
  ocorrencia_cols <- grep("^ocorrencias_Severidade", names(raw), value = TRUE)
  populacao_cols  <- grep("^populacao_Severidade", names(raw), value = TRUE)
  
  if (length(ocorrencia_cols) == 0) {
    stop("Nenhuma coluna 'ocorrencias_Severidade...' encontrada em: ", path, call. = FALSE)
  }
  if (length(populacao_cols) == 0) {
    stop("Nenhuma coluna 'populacao_Severidade...' encontrada em: ", path, call. = FALSE)
  }
  
  ocorrencias_long <- raw |>
    select(data, all_of(ocorrencia_cols)) |>
    pivot_longer(
      cols = all_of(ocorrencia_cols),
      names_to = "severidade_label",
      names_prefix = "ocorrencias_Severidade ",
      values_to = "valor"
    )
  
  populacao_long <- raw |>
    select(data, all_of(populacao_cols)) |>
    pivot_longer(
      cols = all_of(populacao_cols),
      names_to = "severidade_label",
      names_prefix = "populacao_Severidade ",
      values_to = "populacao"
    )
  
  ocorrencias_long |>
    left_join(populacao_long, by = c("data", "severidade_label")) |>
    mutate(
      severidade_label = trimws(severidade_label),
      severidade = case_when(
        severidade_label == "Alta" ~ "alta",
        severidade_label == "Baixa" ~ "baixa",
        severidade_label == "Moderada" ~ "moderada",
        TRUE ~ NA_character_
      ),
      indicador = indicador,
      .before = valor
    ) |>
    select(data, indicador, severidade, valor, populacao)
}

classify_period <- function(data) {
  case_when(
    data >= periodo_pre_inicio & data <= periodo_pre_fim ~ "pre_enchente",
    data >= periodo_agudo_inicio & data <= periodo_agudo_fim ~ "fase_aguda",
    data >= periodo_recuperacao_inicio & data <= periodo_recuperacao_fim ~ "recuperacao",
    data >= periodo_tardio_inicio & data <= periodo_tardio_fim ~ "tardio_pos_desastre",
    TRUE ~ NA_character_
  )
}

safe_inverse <- function(matrix_cov) {
  inverse <- tryCatch(solve(matrix_cov), error = function(error) NULL)
  if (!is.null(inverse)) {
    return(inverse)
  }
  
  if (!requireNamespace("MASS", quietly = TRUE)) {
    stop("Instale o pacote MASS para lidar com matriz de covariancia singular.", call. = FALSE)
  }
  
  MASS::ginv(matrix_cov)
}

mahalanobis_from_inverse <- function(values, center, inverse_cov) {
  diff <- sweep(values, 2, center, "-")
  rowSums((diff %*% inverse_cov) * diff)
}

indicator_contributions <- function(values, center, cov_matrix, full_d2) {
  indicator_names <- colnames(values)
  n_rows <- nrow(values)
  n_indicators <- length(indicator_names)
  
  result <- vector("list", n_indicators)
  
  for (index in seq_along(indicator_names)) {
    keep <- setdiff(seq_along(indicator_names), index)
    reduced_inverse <- safe_inverse(cov_matrix[keep, keep, drop = FALSE])
    reduced_d2 <- mahalanobis_from_inverse(
      values[, keep, drop = FALSE],
      center[keep],
      reduced_inverse
    )
    
    result[[index]] <- tibble(
      row_id        = seq_len(n_rows),
      indicador     = indicator_names[index],
      contribuicao_absoluta = pmax(full_d2 - reduced_d2, 0)
    )
  }
  
  all_contributions <- bind_rows(result)
  
  all_contributions |>
    group_by(row_id) |>
    mutate(
      total = sum(contribuicao_absoluta, na.rm = TRUE),
      contribuicao_relativa = if (total[1] > 0) contribuicao_absoluta / total else NA_real_
    ) |>
    select(-total) |>
    ungroup()
}

residuos_pre_ajustado <- function(df_sev, var) {
  d <- df_sev |>
    arrange(data) |>
    mutate(
      t   = (year(data) - year(periodo_pre_inicio)) * 12 + month(data) - 1,
      mes = factor(month(data), levels = 1:12)
    )
  pre <- d$periodo == "pre_enchente"
  
  f <- if (usar_sazonalidade) {
    reformulate(c("t", "mes"), response = var)
  } else {
    reformulate("t", response = var)
  }
  
  fit  <- lm(f, data = d[pre, ])
  pred <- predict(fit, newdata = d)
  res  <- d[[var]] - pred
  res[pre] <- residuals(fit) / (1 - hatvalues(fit))
  
  as.numeric(res)
}

raw_long <- pmap_dfr(files, read_indicator) |>
  mutate(valor = if (usar_taxa) valor / populacao * 1e5 else valor)

analysis_data <- raw_long |>
  filter(data >= periodo_pre_inicio, data <= periodo_tardio_fim) |>
  mutate(periodo = classify_period(data)) |>
  filter(!is.na(periodo)) |>
  select(data, periodo, severidade, indicador, valor) |>
  pivot_wider(names_from = indicador, values_from = valor) |>
  arrange(severidade, data)

indicator_vars <- setdiff(names(analysis_data), c("data", "periodo", "severidade"))

-
missing_diag <- analysis_data |>
  group_by(severidade, periodo) |>
  summarise(
    n_meses = n(),
    across(all_of(indicator_vars), \(x) sum(is.na(x)), .names = "na_{.col}"),
    .groups = "drop"
  ) |>
  arrange(severidade, factor(periodo, levels = c(
    "pre_enchente", "fase_aguda", "recuperacao", "tardio_pos_desastre"
  )))

meses_descartados <- analysis_data |>
  mutate(incompleto = !if_all(all_of(indicator_vars), \(x) !is.na(x))) |>
  group_by(severidade, periodo) |>
  summarise(
    meses_total = n(),
    meses_descartados = sum(incompleto),
    .groups = "drop"
  ) |>
  arrange(severidade, factor(periodo, levels = c(
    "pre_enchente", "fase_aguda", "recuperacao", "tardio_pos_desastre"
  )))


run_by_severity <- function(data_severity, vars) {
  severity_name <- unique(data_severity$severidade)
  data_severity <- data_severity |> arrange(data)
  
  for (v in vars) {
    data_severity[[v]] <- residuos_pre_ajustado(data_severity, v)
  }
  
  baseline <- data_severity |> filter(periodo == "pre_enchente")
  
  if (nrow(baseline) < length(vars) + 2) {
    stop("Periodo basal insuficiente para severidade: ", severity_name, call. = FALSE)
  }
  
  baseline_means <- colMeans(baseline[, vars], na.rm = TRUE)
  baseline_sds   <- apply(baseline[, vars], 2, sd, na.rm = TRUE)
  
  if (any(is.na(baseline_sds) | baseline_sds == 0)) {
    stop(
      "Ha indicador sem variacao no periodo basal para severidade: ",
      severity_name,
      call. = FALSE
    )
  }
  
  z_data <- data_severity
  for (v in vars) {
    z_data[[v]] <- (z_data[[v]] - baseline_means[v]) / baseline_sds[v]
  }
  
  z_matrix <- as.matrix(z_data[, vars])
  baseline_matrix <- as.matrix(z_data[z_data$periodo == "pre_enchente", vars])
  

  pca <- prcomp(z_matrix, center = FALSE, scale. = FALSE)
  pca_scores <- z_data |>
    select(data, periodo, severidade) |>
    mutate(
      PC1 = pca$x[, 1],
      PC2 = pca$x[, 2]
    )
  
  pca_loadings <- as_tibble(pca$rotation[, 1:2, drop = FALSE], rownames = "indicador") |>
    mutate(severidade = severity_name, .before = indicador)
  
  explained_variance <- tibble(
    severidade = severity_name,
    componente = paste0("PC", seq_along(pca$sdev)),
    variancia_explicada = (pca$sdev^2) / sum(pca$sdev^2),
    variancia_acumulada = cumsum((pca$sdev^2) / sum(pca$sdev^2))
  )

  center <- colMeans(baseline_matrix)
  cov_matrix <- cov(baseline_matrix)
  inverse_cov <- safe_inverse(cov_matrix)
  distance_d2 <- mahalanobis_from_inverse(z_matrix, center, inverse_cov)
  distance <- sqrt(distance_d2)
  baseline_distance <- distance[z_data$periodo == "pre_enchente"]
  limiar_chi2 <- qchisq(0.975, df = length(vars))
  
  distances <- z_data |>
    select(data, periodo, severidade) |>
    mutate(
      distancia_mahalanobis = distance,
      distancia_mahalanobis_d2 = distance_d2,
      distancia_padronizada = as.numeric(scale(
        distance,
        center = mean(baseline_distance, na.rm = TRUE),
        scale = sd(baseline_distance, na.rm = TRUE)
      )),
      anomalia = distancia_padronizada >= limiar_z,
      anomalia_chi2 = distance_d2 > limiar_chi2  
    )
  
  anomalous_rows <- distances |>
    filter(periodo != "pre_enchente") |>
    arrange(desc(distancia_padronizada)) |>
    slice_head(n = 10) |>
    mutate(row_id = row_number())
  
  contributions <- tibble()
  if (nrow(anomalous_rows) > 0) {
    selected_index <- match(
      paste(anomalous_rows$data, anomalous_rows$severidade),
      paste(z_data$data, z_data$severidade)
    )
    
    contributions <- indicator_contributions(
      values = z_matrix[selected_index, , drop = FALSE],
      center = center,
      cov_matrix = cov_matrix,
      full_d2 = distance_d2[selected_index]
    ) |>
      left_join(anomalous_rows |> select(row_id, data, periodo, severidade), by = "row_id") |>
      select(data, periodo, severidade, indicador, contribuicao_absoluta, contribuicao_relativa) |>
      arrange(severidade, desc(contribuicao_relativa), indicador)
  }
  
  list(
    z_data = z_data,
    pca_scores = pca_scores,
    pca_loadings = pca_loadings,
    explained_variance = explained_variance,
    distances = distances,
    contributions = contributions
  )
}


run_all <- function(vars) {
  dados <- analysis_data |>
    select(data, periodo, severidade, all_of(vars)) |>
    filter(if_all(all_of(vars), \(x) !is.na(x)))
  
  grupos <- group_split(dados, severidade)
  res <- map(grupos, run_by_severity, vars = vars)
  names(res) <- map_chr(grupos, \(x) unique(x$severidade))
  res
}


results <- run_all(indicator_vars)


results_sens <- run_all(setdiff(indicator_vars, indicador_sensibilidade))

z_data <- map_dfr(results, "z_data")
pca_scores <- map_dfr(results, "pca_scores")
pca_loadings <- map_dfr(results, "pca_loadings")
explained_variance <- map_dfr(results, "explained_variance")
distances <- map_dfr(results, "distances")
contributions <- map_dfr(results, "contributions")
distances_sens <- map_dfr(results_sens, "distances")

ordem_periodos <- c("pre_enchente", "fase_aguda", "recuperacao", "tardio_pos_desastre")

resumir_fases <- function(dist) {
  dist |>
    group_by(severidade, periodo) |>
    summarise(
      n_meses = n(),
      distancia_media = mean(distancia_mahalanobis, na.rm = TRUE),
      distancia_mediana = median(distancia_mahalanobis, na.rm = TRUE),
      distancia_padronizada_media = mean(distancia_padronizada, na.rm = TRUE),
      meses_anomalos = sum(anomalia, na.rm = TRUE),
      meses_anomalos_chi2 = sum(anomalia_chi2, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(severidade, factor(periodo, levels = ordem_periodos))
}

phase_summary <- resumir_fases(distances)
phase_summary_sens <- resumir_fases(distances_sens)

pre_cruzamentos <- distances |>
  filter(periodo == "pre_enchente") |>
  group_by(severidade) |>
  summarise(
    n_meses_pre = n(),
    n_z_ge_2 = sum(distancia_padronizada >= limiar_z),
    prop_z_ge_2 = n_z_ge_2 / n_meses_pre,
    n_chi2 = sum(anomalia_chi2),
    prop_chi2 = n_chi2 / n_meses_pre,
    .groups = "drop"
  )
print(pre_cruzamentos)

pre_cruzamentos_sens <- distances_sens |>
  filter(periodo == "pre_enchente") |>
  group_by(severidade) |>
  summarise(
    n_meses_pre = n(),
    n_z_ge_2 = sum(distancia_padronizada >= limiar_z),
    prop_z_ge_2 = n_z_ge_2 / n_meses_pre,
    n_chi2 = sum(anomalia_chi2),
    prop_chi2 = n_chi2 / n_meses_pre,
    .groups = "drop"
  )

top_anomalies <- distances |>
  filter(periodo != "pre_enchente") |>
  group_by(severidade) |>
  arrange(desc(distancia_padronizada), .by_group = TRUE) |>
  slice_head(n = 10) |>
  ungroup()

workbook <- openxlsx::createWorkbook()

add_sheet <- function(wb, sheet, data) {
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, data)
  openxlsx::freezePane(wb, sheet, firstRow = TRUE)
}

add_sheet(workbook, "dados_padronizados", z_data)
add_sheet(workbook, "pca_scores", pca_scores)
add_sheet(workbook, "pca_loadings", pca_loadings)
add_sheet(workbook, "pca_variancia", explained_variance)
add_sheet(workbook, "distancias", distances)
add_sheet(workbook, "resumo_periodos", phase_summary)
add_sheet(workbook, "top_anomalias", top_anomalies)
add_sheet(workbook, "contribuicoes", contributions)
add_sheet(workbook, "pre_cruzamentos_z2", pre_cruzamentos)
add_sheet(workbook, "diag_faltantes", missing_diag)
add_sheet(workbook, "meses_descartados", meses_descartados)
add_sheet(workbook, "resumo_sem_crise", phase_summary_sens)
add_sheet(workbook, "pre_cruz_sem_crise", pre_cruzamentos_sens)
add_sheet(workbook, "distancias_sem_crise", distances_sens)

openxlsx::saveWorkbook(
  workbook,
  file.path(out_dir, "analise_multivariada_servicos.xlsx"),
  overwrite = TRUE
)


tema_base <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey40", size = 11, margin = margin(b = 12)),
    plot.caption = element_text(color = "grey50", size = 8, hjust = 0, margin = margin(t = 10)),
    axis.title = element_text(face = "bold", size = 10.5, color = "grey25"),
    axis.text = element_text(color = "grey30"),
    strip.text = element_text(face = "bold", size = 11, color = "grey15"),
    strip.background = element_rect(fill = "grey92", color = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
    panel.spacing = unit(1.1, "lines"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9.5),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(15, 15, 10, 15)
  )

period_colors <- c(
  pre_enchente = "#6B6B6B",
  fase_aguda = "#E45756",
  recuperacao = "#4C78A8",
  tardio_pos_desastre = "#54A24B"
)

period_labels <- c(
  pre_enchente = "Pre-flood",
  fase_aguda = "Acute phase",
  recuperacao = "Recovery",
  tardio_pos_desastre = "Late post-disaster phase"
)

severity_labels <- c(alta = "High", baixa = "Low", moderada = "Moderate")


p_pca <- ggplot(pca_scores, aes(PC1, PC2, color = periodo)) +
  geom_hline(yintercept = 0, linewidth = 0.3, color = "grey80") +
  geom_vline(xintercept = 0, linewidth = 0.3, color = "grey80") +
  geom_path(aes(group = severidade), color = "grey85", linewidth = 0.3, alpha = 0.7) +
  geom_point(size = 2.6, alpha = 0.85, stroke = 0) +
  facet_wrap(~ severidade, scales = "free",
             labeller = labeller(severidade = severity_labels)) +
  scale_color_manual(values = period_colors, labels = period_labels) +
  labs(
    title = "Principal Component Analysis",
    subtitle = "Detrended residuals of service usage by period and severity",
    x = "Principal Component 1",
    y = "Principal Component 2",
    color = NULL
  ) +
  tema_base +
  guides(color = guide_legend(override.aes = list(size = 4, alpha = 1)))

ggsave(
  file.path(out_dir, "pca_servicos_por_severidade.png"),
  p_pca, width = 11, height = 7, dpi = 300, bg = "white"
)

p_dist <- ggplot(distances, aes(data, distancia_padronizada, color = periodo)) +
  geom_hline(yintercept = 0, linewidth = 0.3, color = "grey80") +
  geom_hline(yintercept = limiar_z, linetype = "dashed", linewidth = 0.45,
             color = "#B2182B", alpha = 0.7) +
  annotate("text", x = max(distances$data), y = limiar_z + 0.15, label = "anomaly threshold",
           hjust = 1, size = 3, color = "#B2182B", fontface = "italic") +
  geom_line(color = "grey75", linewidth = 0.4) +
  geom_point(size = 2.1, alpha = 0.85, stroke = 0) +
  facet_wrap(~ severidade, scales = "free", ncol = 1,
             labeller = labeller(severidade = severity_labels)) +
  scale_color_manual(values = period_colors, labels = period_labels) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title = "",
    subtitle = "",
    x = NULL,
    y = "Standardized distance (residuals)",
    color = NULL
  ) +
  tema_base +
  guides(color = guide_legend(override.aes = list(size = 4, alpha = 1)))

ggsave(
  file.path(out_dir, "distancia_mahalanobis_padronizada.png"),
  p_dist, width = 11, height = 12, dpi = 400, bg = "white"
)

p_dist_sens <- p_dist %+% distances_sens

ggsave(
  file.path(out_dir, "distancia_mahalanobis_padronizada_sem_crise.png"),
  p_dist_sens, width = 11, height = 12, dpi = 400, bg = "white"
)

if (nrow(contributions) > 0) {
  p_contrib <- contributions |>
    mutate(
      mes = format(data, "%Y-%m"),
      indicador = factor(indicador, levels = indicator_vars)
    ) |>
    ggplot(aes(mes, contribuicao_relativa, fill = indicador)) +
    geom_col(width = 0.75, color = "white", linewidth = 0.2) +
    facet_wrap(~ severidade, scales = "free",
               labeller = labeller(severidade = severity_labels)) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(c(0, 0.05))) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = "Contribution of Indicators to the Largest Anomalies",
      subtitle = "Relative contribution of each indicator to the multivariate distance (residuals)",
      x = NULL,
      y = "Relative contribution",
      fill = "Indicator"
    ) +
    tema_base +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 9))
  
  ggsave(
    file.path(out_dir, "contribuicoes_top_anomalias.png"),
    p_contrib, width = 12, height = 7.5, dpi = 300, bg = "white"
  )
}

writeLines(
  c(
    "Analise multivariada dos padroes de utilizacao dos servicos (Mahalanobis sobre residuos)",
    "",
    paste("Arquivos analisados:", nrow(files)),
    paste("Meses analisados:", min(distances$data), "a", max(distances$data)),
    paste("Estratos:", paste(sort(unique(distances$severidade)), collapse = ", ")),
    paste("Sazonalidade no ajuste pre-enchente:", usar_sazonalidade),
    paste("Modelagem em taxa por 100 mil hab.:", usar_taxa),
    paste("Sensibilidade sem o indicador:", indicador_sensibilidade),
    "",
    "Principais arquivos gerados:",
    "- analise_multivariada_servicos.xlsx",
    "- pca_servicos_por_severidade.png",
    "- distancia_mahalanobis_padronizada.png",
    "- distancia_mahalanobis_padronizada_sem_crise.png",
    "- contribuicoes_top_anomalias.png"
  ),
  file.path(out_dir, "README_resultados.txt")
)

message("Analise concluida. Resultados em: ", normalizePath(out_dir, winslash = "/"))