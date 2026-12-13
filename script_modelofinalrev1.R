library(MASS)
library(dplyr)
library(openxlsx)
library(ggplot2)
library(tidyr)
library(lubridate)
library(sandwich)
library(flextable)  
library(officer)
BASE_DIR <- ""
INPUT_DIR <- file.path(BASE_DIR, "")
OUTPUT_DIR <- file.path(BASE_DIR, "")
DATA_INTERVENCAO <- as.Date("2024-05-01")
DATA_INICIO <- as.Date("2018-01-01")
DATA_FIM <- as.Date("2025-10-01")
COVID_INI       <- as.Date("2020-01-01")
COVID_FIM       <- as.Date("2021-12-01")
MODELO_PRINCIPAL <- "M2"
LAGS_LJUNGBOX   <- c(6, 12)
LAG_ACF_MAX     <- 24
NW_LAG          <- NA
NW_LAG_ALT      <- 6
JANELAS_MESES   <- c(12, 24)
N_SIM           <- 5000
SEED_SIM        <- 2026
THETA_MAX       <- 1e6    
MU_MAX          <- 1e9    
SERVICOS_PADRAO <- c("Acolhimento", "Crise", "Psicossocial", "Psiquiatria", "Psicologo")
args <- commandArgs(trailingOnly = TRUE)
SERVICOS <- if (length(args) >= 1) args else SERVICOS_PADRAO
if (!dir.exists(OUTPUT_DIR)) 
{
  dir.create(OUTPUT_DIR, recursive = TRUE)
}
setwd(OUTPUT_DIR)
norm_nome <- function(x) 
  {
  y <- iconv(x, from = "UTF-8", to = "UTF-8")
  i <- is.na(y); y[i] <- enc2utf8(x[i])
  y <- chartr("\u00e1\u00e0\u00e2\u00e3\u00e9\u00ea\u00ed\u00f3\u00f4\u00f5\u00fa\u00e7\u00c1\u00c0\u00c2\u00c3\u00c9\u00ca\u00cd\u00d3\u00d4\u00d5\u00da\u00c7",
              "aaaaeeioooucAAAAEEIOOOUC", y)
  tolower(y)
  }
localizar_entrada <- function(servico) {
  if (grepl("\\.xlsx$", servico, ignore.case = TRUE) && file.exists(servico)) return(servico)
  alvo <- if (grepl("\\.xlsx$", servico, ignore.case = TRUE)) basename(servico) else paste0(servico, ".xlsx")
  exato <- file.path(INPUT_DIR, alvo)
  if (file.exists(exato)) return(exato)
  arqs <- list.files(INPUT_DIR, pattern = "\\.xlsx$", ignore.case = TRUE)
  i <- which(norm_nome(arqs) == norm_nome(alvo))
  if (length(i) == 1) return(file.path(INPUT_DIR, arqs[i]))
  stop("Arquivo de entrada nao encontrado para '", servico, "' em ", INPUT_DIR,
       ". Disponiveis: ", paste(arqs, collapse =
                                  ", "))
}

normalizar_data_excel <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))
  as.Date(x)
}
limitar_theta <- function(theta) min(theta, THETA_MAX)
corrigir_psd <- function(V, rotulo = "") {
  V <- (V + t(V)) / 2
  ev <- eigen(V, symmetric = TRUE)
  piso <- 1e-10 * max(abs(ev$values))
  if (all(ev$values > piso)) return(V)
  warning("Matriz de covariancia nao positiva definida corrigida (", rotulo, ")", call. = FALSE)
  ev$vectors %*% diag(pmax(ev$values, piso), length(ev$values)) %*% t(ev$vectors)
}
checar_p <- function(df, cols, rotulo) {
  cols <- intersect(cols, names(df))
  bad <- df %>%
    filter(periodo == "Pos-enchente") %>%
    filter(if_any(all_of(cols), ~ !is.finite(.x))) %>%
    select(any_of(c("categoria", "modelo_id", "data", "observado", "esperado")), all_of(cols))
  if (nrow(bad) > 0) {
    warning(rotulo, ": ", nrow(bad), " linha(s) pos-enchente com p-valor NA/NaN. Ver aba 99_Checagem_NA.",
            call. = FALSE)
    bad$origem <- rotulo
  }
  bad
}
rodar_servico <- function(servico) {
  arquivo_entrada <- localizar_entrada(servico)
  dados <- read.xlsx(arquivo_entrada)
  dados$data <- normalizar_data_excel(dados$data)
  categorias <- list(
    list(e = "ocorrencias_Severidade.Baixa",     p = "populacao_Severidade.Baixa",     nome = "Baixa"),
    list(e = "ocorrencias_Severidade.Moderada",  p = "populacao_Severidade.Moderada",  nome = "Moderada"),
    list(e = "ocorrencias_Severidade.Alta",      p = "populacao_Severidade.Alta",      nome = "Alta")
  )
  colunas_necessarias <- c(
    "data",
    unlist(lapply(categorias, function(cat) c(cat$e, cat$p)), use.names = FALSE)
  )
  colunas_faltantes <- setdiff(colunas_necessarias, names(dados))
  if (length(colunas_faltantes) > 0) {
    stop("Colunas ausentes em ", arquivo_entrada, ": ", paste(colunas_faltantes, collapse = 
                                                                ", "))
  }
  especificacoes <- list(
    list(id = "M1", label = "M1 - Tendencia",                formula = "t"),
    list(id = "M2", label = "M2 - Tendencia + Sazonalidade", formula = "t + sin12 + cos12 + sin6 + cos6")
  )
  dados_filtrados <- dados %>%
    filter(!is.na(data), data >= DATA_INICIO, data <= DATA_FIM) %>%
    arrange(data) %>%
    mutate(
      t       = row_number(),
      mes_rad = (month(data) / 12) * 2 * pi,
      sin12   = sin(mes_rad),
      cos12   = cos(mes_rad),
      sin6    = sin(2 * mes_rad),
      cos6    = cos(2 * mes_rad),
      covid   = as.integer(data >= COVID_INI & data <= COVID_FIM)
    )
  meses_esperados <- seq(DATA_INICIO, DATA_FIM, by = "month")
  meses_ausentes  <- meses_esperados[!meses_esperados %in% dados_filtrados$data]
  if (length(meses_ausentes) > 0) {
    warning("Meses ausentes na serie: ", paste(format(meses_ausentes, "%Y-%m"), collapse = ", "), call. = FALSE)
  }
  if (anyDuplicated(dados_filtrados$data) > 0) {
    stop("Ha meses duplicados na serie: ", paste(format(dados_filtrados$data[duplicated(dados_filtrados$data)], "%Y-%m"), collapse = ", "))
  }
  N_POS_ESPERADO <- sum(meses_esperados >= DATA_INTERVENCAO)
  verificar_categoria <- function(dl, nome_cat) {
    n_pos <- sum(dl$data >= DATA_INTERVENCAO)
    if (n_pos != N_POS_ESPERADO) {
      warning("[", nome_cat, "] ", n_pos, " meses pos-enchente (esperado ", N_POS_ESPERADO,
              "). Bonferroni usara ", n_pos, " testes. Verifique NA/populacao <= 0 na entrada.", call. = FALSE)
    }
  }
  ajustar_modelo <- function(formula_str, dados_treino, id, label) {
    tryCatch({
      modelo <- glm.nb(
        as.formula(formula_str),
        data      = dados_treino,
        na.action = na.exclude
      )
      list(
        ok                 = TRUE,
        modelo             = modelo,
        id                 = id,
        label              = label,
        AIC                = round(AIC(modelo), 2),
        BIC                = round(BIC(modelo), 2),
        Deviance_Residual  = round(modelo$deviance, 2),
        Pearson_Dispersion = round(
          sum(residuals(modelo, type = "pearson")^2) / modelo$df.residual, 3
        ),
        convergiu          = modelo$converged
      )
    }, error = function(err) {
      message("  Erro [", label, "]: ", err$message)
      list(ok = FALSE, id = id, label = label, erro = err$message)
    })
  }
  gerar_resultados <- function(fit, dados_limpos, col_e, col_p, nome_cat) {
    modelo   <- fit$modelo
    theta    <- limitar_theta(modelo$theta)                 
    n_testes <- sum(dados_limpos$data >= DATA_INTERVENCAO)  
    esperado_cf <- predict(modelo, newdata = dados_limpos, type = "response")
     dados_limpos %>%
      mutate(
        categoria     = nome_cat,
        modelo_id     = fit$id,
        modelo_label  = fit$label,
        melhor_aic    = NA_character_,
        observado     = .data[[col_e]],
        esperado      = esperado_cf,
        taxa_obs      = (observado / .data[[col_p]]) * 100000,
        taxa_esp      = (esperado  / .data[[col_p]]) * 100000,
        delta_taxa    = taxa_obs - taxa_esp,
        z             = (observado - esperado) / sqrt(esperado + (esperado^2 / theta)),
        prob_inf      = pnbinom(observado, mu = esperado, size = theta),
        prob_sup      = pnbinom(observado - 1, mu = esperado, size = theta, lower.tail = FALSE),
        p_valor_bruto      = pmin(1, 2 * pmin(prob_inf, prob_sup)),
        p_valor_bonferroni = if_else(data >= DATA_INTERVENCAO,
                                     pmin(1, p_valor_bruto * n_testes), NA_real_),
        significancia = case_when(
          is.na(p_valor_bonferroni)  ~ NA_character_,
          p_valor_bonferroni < 0.05  ~ "Significativo",
          TRUE                       ~ "Nao Significativo"
        ), periodo       = if_else(data >= DATA_INTERVENCAO, "Pos-enchente", "Pre-enchente"),
        direcao       = if_else(delta_taxa > 0, "Aumento", "Reducao")
      ) %>%dplyr::select(
        categoria, modelo_id, modelo_label, melhor_aic,
        data, periodo, observado, esperado,
        taxa_obs, taxa_esp, delta_taxa,
        z, p_valor_bruto, p_valor_bonferroni,
        significancia, direcao
      )
  } 
  lista_resultados_todos <- list()
  lista_metricas_todas  <- list()
  lista_graficos        <- list()
  for (categoria in categorias) {
    col_e    <- categoria$e
    col_p    <- categoria$p
    nome_cat <- categoria$nome
    cat("\n", strrep("=", 65), "\n")
    cat("  CATEGORIA:", nome_cat, "\n")
    cat(strrep("=", 65), "\n\n")
    dados_limpos <- dados_filtrados %>%
      filter(
        !is.na(.data[[col_p]]),
        .data[[col_p]] > 0,
        !is.na(.data[[col_e]])
      )
    verificar_categoria(dados_limpos, nome_cat) 
    dados_pre <- dados_limpos %>% filter(data < DATA_INTERVENCAO)
    offset_str <- paste0(" + offset(log(`", col_p, "`))")
    y_str      <- paste0("`", col_e, "`")
  fits <- lapply(especificacoes, function(esp) {
      formula_completa <- paste0(y_str, " ~ ", esp$formula, offset_str)
      ajustar_modelo(formula_completa, dados_pre, esp$id, esp$label)
    })
    fits_ok <- Filter(function(x) isTRUE(x$ok), fits)
    if (length(fits_ok) == 0) {
      warning("Nenhum modelo ajustado para a categoria: ", nome_cat)
      next
    }
    aics      <- sapply(fits_ok, function(x) x$AIC)
    id_melhor <- fits_ok[[which.min(aics)]]$id
     cat(
      "Modelos ajustados (M1/M2) -> pre-enchente (", as.character(DATA_INICIO), " a ",
      as.character(DATA_INTERVENCAO - 1), ")\n\n",
      sep = ""
    )
    metricas_cat <- do.call(rbind, lapply(fits_ok, function(fit) {
      data.frame(
        categoria          = nome_cat,
        modelo_id          = fit$id,
        modelo_label       = fit$label,
        melhor_AIC         = ifelse(fit$id == id_melhor, "MELHOR", ""),
        AIC                = fit$AIC,
        BIC                = fit$BIC,
        Delta_AIC          = round(fit$AIC - min(aics), 2),
        Deviance_Residual  = fit$Deviance_Residual,
        Pearson_Dispersion = fit$Pearson_Dispersion,
        convergiu          = fit$convergiu,
        n_obs              = nrow(dados_pre)
      )
    }))
    
    print(metricas_cat[, c("modelo_label", "AIC", "BIC", "Delta_AIC", "Pearson_Dispersion", "melhor_AIC")])
    
    lista_metricas_todas[[nome_cat]] <- metricas_cat
    
    for (fit in fits_ok) {
      res            <- gerar_resultados(fit, dados_limpos, col_e, col_p, nome_cat)
      res$melhor_aic <- ifelse(fit$id == id_melhor, "MELHOR", "")
      chave <- paste0(nome_cat, "_", fit$id)
      lista_resultados_todos[[chave]] <- res
      message("  OK: ", nome_cat, " | ", fit$label)
    }
    
    df_cat <- bind_rows(
      lista_resultados_todos[grep(paste0("^", nome_cat, "_"), names(lista_resultados_todos))]
    )
    
    p_cat <- ggplot(df_cat, aes(x = data)) +
      geom_line(aes(y = taxa_obs), color = "steelblue", linewidth = 1, alpha = 0.8) +
      geom_line(aes(y = taxa_esp, color = modelo_label), linetype = "dashed", linewidth = 0.8) +
      geom_vline(xintercept = DATA_INTERVENCAO, color = "orange", linetype = "dotted", linewidth = 1) +
      geom_point(
        data  = filter(df_cat, significancia == "Significativo"),
        aes(y = taxa_obs, shape = modelo_label),
        color = "red", size = 2.5
      ) +
      annotate(
        "text", x = DATA_INTERVENCAO, y = -Inf,
        label = "Enchentes\nmai/2024", vjust = -0.3, hjust = -0.05,
        size = 2.8, color = "orange4"
      ) +
      facet_wrap(~modelo_label, ncol = 2) +
      scale_color_brewer(palette = "Set1") +
      guides(shape = "none") +
      theme_minimal(base_size = 10) +
      labs(
        title    = paste0("Categoria: Severidade ", nome_cat, " - Todos os Modelos"),
        subtitle = "Azul = observado | Tracejado = contrafactual | Pontos vermelhos = sig. (Bonferroni p<0,05)",
        y        = "Taxa por 100 mil hab.",
        x        = NULL,
        color    = "Modelo"
      ) +
      theme(legend.position = "bottom", strip.text = element_text(size = 8, face = "bold"))
    
    lista_graficos[[paste0("g1_", nome_cat)]] <- p_cat
    print(p_cat)
  }
  
  if (length(lista_metricas_todas) == 0 || length(lista_resultados_todos) == 0) {
    stop("Nenhum resultado foi gerado.")
  }
  df_metricas_todas <- bind_rows(lista_metricas_todas)
 p_aic <- ggplot(
    df_metricas_todas,
    aes(x = reorder(modelo_label, AIC), y = AIC, fill = categoria)
  ) +
    geom_col(position = "dodge", width = 0.7) +
    geom_text(aes(label = AIC), position = position_dodge(0.7), hjust = -0.1, size = 3) +
    coord_flip() +
    scale_fill_brewer(palette = "Set2") +
    theme_minimal(base_size = 11) +
    labs(
      title    = "Comparacao de AIC - Todos os Modelos e Categorias",
      subtitle = "Menor AIC = melhor ajuste",
      x = NULL, y = "AIC", fill = "Categoria"
    )
  
  lista_graficos[["g_aic_global"]] <- p_aic
  print(p_aic)
  p_daic <- ggplot(
    df_metricas_todas,
    aes(x = reorder(modelo_label, Delta_AIC), y = Delta_AIC, fill = categoria)
  ) +
    geom_col(position = "dodge", width = 0.7) +
    geom_hline(yintercept = 2, linetype = "dashed", color = "gray40", linewidth = 0.7) +
    annotate("text", x = 0.6, y = 2.2, label = "Delta AIC = 2", size = 3, hjust = 0, color = "gray40") +
    coord_flip() +
    scale_fill_brewer(palette = "Set2") +
    theme_minimal(base_size = 11) +
    labs(
      title    = "Delta AIC em relacao ao melhor modelo - por Categoria",
      subtitle = "Valores acima de 2 indicam suporte substancialmente menor",
      x = NULL, y = "Delta AIC", fill = "Categoria"
    )
  
  lista_graficos[["g_daic_global"]] <- p_daic
  print(p_daic)
  chk1 <- bind_rows(lapply(lista_resultados_todos, checar_p,
                           cols = c("p_valor_bruto", "p_valor_bonferroni"),
                           rotulo = "Analise 1 (sem COVID/HAC)"))
  lista_export <- c(
    list("00_Comparacao_Modelos" = df_metricas_todas %>% arrange(categoria, AIC)),
    lista_resultados_todos
  )
  
  nome_servico  <- tools::file_path_sans_ext(basename(arquivo_entrada))
  arquivo_saida <- file.path(OUTPUT_DIR, paste0("analise_", nome_servico, "_binomial_metricas_2018_2025.xlsx"))
  write.xlsx(lista_export, file = arquivo_saida, overwrite = TRUE)
  cat("\n\nArquivo exportado: ", arquivo_saida, "\n", sep = "")
  cat("Arquivo de entrada: ", arquivo_entrada, "\n", sep = "")
  cat("M1/M2 estimados com dados pre-enchente: ", as.character(DATA_INICIO),
      " a ", as.character(DATA_INTERVENCAO - 1), "\n", sep = "")
  cat("Projecao contrafactual (todos):         ", as.character(DATA_INICIO),
      " a ", as.character(DATA_FIM), "\n", sep = "")
  cat("Abas geradas:\n")
  cat("  - 00_Comparacao_Modelos - metricas AIC/BIC/Deviance dos modelos\n")
  for (nm in names(lista_resultados_todos)) {
    cat("  - ", nm, " - resultados mensais\n", sep = "")
  }
  lag_nw_de <- function(n) if (is.na(NW_LAG)) floor(4 * (n / 100)^(2/9)) else NW_LAG
  pred_sim <- function(beta, V, X, off, theta, obs) {
    theta <- limitar_theta(theta)                                  
    V  <- corrigir_psd(V, "pred_sim")                               
    b  <- MASS::mvrnorm(N_SIM, mu = beta, Sigma = V)
    mu <- exp(b %*% t(X) + matrix(off, nrow = N_SIM, ncol = length(off), byrow = TRUE))
    mu[!is.finite(mu) | mu > MU_MAX] <- MU_MAX                     
    p_inf <- vapply(seq_along(obs), function(j)
      mean(pnbinom(obs[j], mu = mu[, j], size = theta)), numeric(1))
    p_sup <- vapply(seq_along(obs), function(j)
      mean(pnbinom(obs[j] - 1, mu = mu[, j], size = theta, lower.tail = FALSE)), numeric(1))
    y   <- matrix(rnbinom(length(mu), mu = as.vector(mu), size = theta), nrow = N_SIM)
    lim <- apply(y, 2, quantile, probs = c(0.025, 0.975), type = 1, na.rm = TRUE) 
    list(p = pmin(1, 2 * pmin(p_inf, p_sup)), lo = lim[1, ], hi = lim[2, ])
  }
  pred_fixo <- function(mu, theta, obs) {
    theta <- limitar_theta(theta)                                 
    p_inf <- pnbinom(obs, mu = mu, size = theta)
    p_sup <- pnbinom(obs - 1, mu = mu, size = theta, lower.tail = FALSE)
    list(p = pmin(1, 2 * pmin(p_inf, p_sup)),
         lo = qnbinom(0.025, mu = mu, size = theta),
         hi = qnbinom(0.975, mu = mu, size = theta))
  }
  resumir_janela <- function(d, n_testes) {
    e   <- d$observado - d$esperado
    pos <- d$observado > 0
    data.frame(
      n_meses   = nrow(d),
      MAE       = round(mean(abs(e)), 1),
      RMSE      = round(sqrt(mean(e^2)), 1),
      MAPE_pct  = round(100 * mean(abs(e[pos]) / d$observado[pos]), 2),
      vies_medio = round(mean(e), 1),
      vies_pct   = round(100 * sum(e) / sum(d$esperado), 2),
      cobertura_PI95_fixo_pct = round(100 * mean(d$observado >= d$pi_inf_fixo & d$observado <= d$pi_sup_fixo), 1),
      cobertura_PI95_hac_pct  = round(100 * mean(d$observado >= d$pi_inf_hac  & d$observado <= d$pi_sup_hac), 1),
      largura_media_PI_fixo   = round(mean(d$pi_sup_fixo - d$pi_inf_fixo), 1),
      largura_media_PI_hac    = round(mean(d$pi_sup_hac  - d$pi_inf_hac), 1),
      n_p_bruto_lt_005_hac    = sum(d$p_bruto_hac < 0.05, na.rm = TRUE),                      
      n_sig_bonf18_hac        = sum(pmin(1, d$p_bruto_hac * n_testes) < 0.05, na.rm = TRUE)     
    )
  }
  diagnosticar_residuos <- function(modelo, nome_cat, id, label) {
    r <- as.numeric(na.omit(residuals(modelo, type = "pearson")))
    n <- length(r)
    lb <- do.call(rbind, lapply(LAGS_LJUNGBOX[LAGS_LJUNGBOX < n], function(L) {
      bt <- Box.test(r, lag = L, type = "Ljung-Box")
      data.frame(
        categoria = nome_cat, modelo_id = id, modelo_label = label, n_resid = n, lag = L,
        Q_LjungBox = round(unname(bt$statistic), 3), p_valor = signif(bt$p.value, 4),
        autocorrelacao = ifelse(bt$p.value < 0.05, "Evidencia (p<0,05)", "Nao evidenciada")
      )
    }))
    lag_max <- min(LAG_ACF_MAX, n - 1)
    ac  <- acf(r, lag.max = lag_max, plot = FALSE)
    lim <- qnorm(0.975) / sqrt(n)
    acf_df <- data.frame(
      categoria = nome_cat, modelo_id = id, lag = 1:lag_max,
      acf = round(as.numeric(ac$acf)[-1], 4), limite_95 = round(lim, 4)
    )
    acf_df$fora_do_limite <- abs(acf_df$acf) > acf_df$limite_95
    list(lb = lb, acf = acf_df)
  }
  
  tabela_coef <- function(modelo, V, tipo, lag, nome_cat, id) {
    beta <- coef(modelo); se <- sqrt(diag(V)); z <- beta / se
    data.frame(
      categoria = nome_cat, modelo_id = id, erro_padrao = tipo, lag_NW = lag,
      termo = names(beta), estimativa = as.numeric(beta), EP = as.numeric(se),
      IRR = exp(beta), IC95_inf = exp(beta - qnorm(0.975) * se),
      IC95_sup = exp(beta + qnorm(0.975) * se),
      z = as.numeric(z), p_valor = 2 * pnorm(-abs(z)), row.names = NULL
    )
  }
  
  cat("\n", strrep("=", 65), "\n  COVID + HAC + BONFERRONI 18 + LJUNG-BOX/ACF + BACKTEST\n",
      strrep("=", 65), "\n", sep = "")
  
  lista_mensal <- list(); lista_coef <- list(); lista_lb <- list(); lista_acf <- list()
  lista_lrt <- list(); lista_aic <- list(); lista_ajuste <- list()
  lista_bt_met <- list(); lista_bt_mensal <- list()
  
  for (categoria in categorias) {
    col_e    <- categoria$e
    col_p    <- categoria$p
    nome_cat <- categoria$nome
    
    dados_limpos <- dados_filtrados %>%
      filter(!is.na(.data[[col_p]]), .data[[col_p]] > 0, !is.na(.data[[col_e]]))
    dados_pre <- dados_limpos %>% filter(data < DATA_INTERVENCAO)
    n_total <- sum(dados_limpos$data >= DATA_INTERVENCAO)
    
    offset_str <- paste0(" + offset(log(`", col_p, "`))")
    y_str      <- paste0("`", col_e, "`")
    dl_cf      <- dados_limpos %>% mutate(covid = 0L)
    
    for (esp in especificacoes) {
      rhs_cov <- paste0(esp$formula, " + covid")
      f_cov   <- paste0(y_str, " ~ ", rhs_cov, offset_str)
      label   <- paste0(esp$label, " + COVID")
      chave   <- paste0(nome_cat, "_", esp$id)
      
      modelo <- tryCatch(glm.nb(as.formula(f_cov), data = dados_pre, na.action = na.exclude),
                         error = function(err) { message("  Erro [", chave, "]: ", err$message); NULL })
      if (is.null(modelo)) next
      modelo0 <- tryCatch(glm.nb(as.formula(paste0(y_str, " ~ ", esp$formula, offset_str)),
                                 data = dados_pre, na.action = na.exclude),
                          error = function(err) NULL)
      if (!is.null(modelo0)) {
        lr <- 2 * (as.numeric(logLik(modelo)) - as.numeric(logLik(modelo0)))
        lista_lrt[[chave]] <- data.frame(
          categoria = nome_cat, modelo_id = esp$id,
          AIC_sem_covid = round(AIC(modelo0), 2), AIC_com_covid = round(AIC(modelo), 2),
          LR = round(lr, 3), gl = 1, p_valor_LRT = signif(pchisq(lr, 1, lower.tail = FALSE), 4)
        )
      }
      
      theta <- limitar_theta(modelo$theta)   
      lista_aic[[chave]] <- data.frame(
        categoria = nome_cat, modelo_id = esp$id, modelo_label = label,
        principal = esp$id == MODELO_PRINCIPAL,
        AIC = round(AIC(modelo), 2), BIC = round(BIC(modelo), 2),
        theta = round(modelo$theta, 3), theta_usado = round(theta, 3),
        Pearson_Dispersion = round(sum(residuals(modelo, type = "pearson")^2) / modelo$df.residual, 3),
        convergiu = modelo$converged, n_ajuste = nobs(modelo)
      )
      
      X    <- model.matrix(as.formula(paste("~", rhs_cov)), data = dl_cf)
      off  <- log(dados_limpos[[col_p]])
      beta <- coef(modelo)
      stopifnot(identical(colnames(X), names(beta)))
      obs    <- dados_limpos[[col_e]]
      mu_hat <- as.numeric(predict(modelo, newdata = dl_cf, type = "response"))
      
      lag_nw  <- lag_nw_de(nobs(modelo))
      V_mod   <- vcov(modelo)
      V_nw    <- sandwich::NeweyWest(modelo, lag = lag_nw,     prewhite = FALSE, adjust = TRUE)
      V_nw_al <- sandwich::NeweyWest(modelo, lag = NW_LAG_ALT, prewhite = FALSE, adjust = TRUE)
      if (anyNA(V_nw))    { warning("[", chave, "] V_nw com NA; usando vcov do modelo",    call. = FALSE); V_nw    <- V_mod }
      if (anyNA(V_nw_al)) { warning("[", chave, "] V_nw_al com NA; usando vcov do modelo", call. = FALSE); V_nw_al <- V_mod }
      
      lista_coef[[chave]] <- bind_rows(
        tabela_coef(modelo, V_mod,   "Modelo (glm.nb)", NA,         nome_cat, esp$id),
        tabela_coef(modelo, V_nw,    "Newey-West",      lag_nw,     nome_cat, esp$id),
        tabela_coef(modelo, V_nw_al, "Newey-West",      NW_LAG_ALT, nome_cat, esp$id)
      )
      
      dr <- diagnosticar_residuos(modelo, nome_cat, esp$id, label)
      lista_lb[[chave]]  <- dr$lb
      lista_acf[[chave]] <- dr$acf
      
      fx <- pred_fixo(mu_hat, theta, obs)
      set.seed(SEED_SIM); hc  <- pred_sim(beta, V_nw,    X, off, theta, obs)
      set.seed(SEED_SIM); hc2 <- pred_sim(beta, V_nw_al, X, off, theta, obs)
      
      df_m <- data.frame(
        categoria = nome_cat, modelo_id = esp$id, principal = esp$id == MODELO_PRINCIPAL,
        data = dados_limpos$data,
        periodo = if_else(dados_limpos$data >= DATA_INTERVENCAO, "Pos-enchente", "Pre-enchente"),
        populacao = dados_limpos[[col_p]], observado = obs, esperado = mu_hat,
        taxa_obs = obs / dados_limpos[[col_p]] * 1e5, taxa_esp = mu_hat / dados_limpos[[col_p]] * 1e5,
        pi_inf_fixo = fx$lo, pi_sup_fixo = fx$hi,
        pi_inf_hac  = hc$lo, pi_sup_hac  = hc$hi,
        p_bruto_fixo = fx$p, p_bruto_hac = hc$p, p_bruto_hac_lagalt = hc2$p,
        n_testes_bonferroni = n_total, lag_NW = lag_nw, lag_NW_alt = NW_LAG_ALT
      ) %>%
        mutate(
          p_bonf18_fixo       = if_else(periodo == "Pos-enchente", pmin(1, p_bruto_fixo * n_testes_bonferroni), NA_real_),
          p_bonf18_hac        = if_else(periodo == "Pos-enchente", pmin(1, p_bruto_hac * n_testes_bonferroni), NA_real_),
          p_bonf18_hac_lagalt = if_else(periodo == "Pos-enchente", pmin(1, p_bruto_hac_lagalt * n_testes_bonferroni), NA_real_),
          sig_bonf18_fixo       = p_bonf18_fixo < 0.05,
          sig_bonf18_hac        = p_bonf18_hac < 0.05,
          sig_bonf18_hac_lagalt = p_bonf18_hac_lagalt < 0.05,
          direcao = if_else(observado > esperado, "Aumento", "Reducao")
        )
      lista_mensal[[chave]] <- df_m
      pre_all <- df_m %>% filter(periodo == "Pre-enchente")
      for (H in JANELAS_MESES) 
        {
        lista_ajuste[[paste0(chave, "_", H)]] <- cbind(
          data.frame(categoria = nome_cat, modelo_id = esp$id, janela_meses = H,
                     tipo = "Ajuste (modelo final, dentro da amostra)"),
          resumir_janela(tail(pre_all, H), n_total)
        )
      }      
      for (H in JANELAS_MESES)
        {
        inicio_teste <- DATA_INTERVENCAO %m-% months(H)
        treino <- dados_limpos %>% filter(data < inicio_teste)
        teste  <- dados_limpos %>% filter(data >= inicio_teste, data < DATA_INTERVENCAO)
        m_bt <- tryCatch(glm.nb(as.formula(f_cov), data = treino, na.action = na.exclude),
                         error = function(err) { message("  Erro backtest [", chave, " H=", H, "]: ", err$message); NULL })
        if (is.null(m_bt) || nrow(teste) == 0) next
        
        teste_cf <- teste %>% mutate(covid = 0L)
        Xt   <- model.matrix(as.formula(paste("~", rhs_cov)), data = teste_cf)
        offt <- log(teste[[col_p]])
        th   <- limitar_theta(m_bt$theta)  
        mu_t <- as.numeric(predict(m_bt, newdata = teste_cf, type = "response"))
        Vt   <- sandwich::NeweyWest(m_bt, lag = lag_nw_de(nobs(m_bt)), prewhite = FALSE, adjust = TRUE)
        if (anyNA(Vt)) Vt <- vcov(m_bt)    
        obs_t <- teste[[col_e]]
        fx_t  <- pred_fixo(mu_t, th, obs_t)
        set.seed(SEED_SIM); hc_t <- pred_sim(coef(m_bt), Vt, Xt, offt, th, obs_t)
        
        d_bt <- data.frame(
          categoria = nome_cat, modelo_id = esp$id, janela_meses = H, data = teste$data,
          populacao = teste[[col_p]], observado = obs_t, esperado = mu_t,
          pi_inf_fixo = fx_t$lo, pi_sup_fixo = fx_t$hi, pi_inf_hac = hc_t$lo, pi_sup_hac = hc_t$hi,
          p_bruto_fixo = fx_t$p, p_bruto_hac = hc_t$p
        )
        lista_bt_mensal[[paste0(chave, "_", H)]] <- d_bt
        lista_bt_met[[paste0(chave, "_", H)]] <- cbind(
          data.frame(categoria = nome_cat, modelo_id = esp$id, janela_meses = H,
                     tipo = "Backtest (re-ajustado sem a janela, fora da amostra)",
                     treino_ate = format(max(treino$data), "%Y-%m"), n_treino = nrow(treino)),
          resumir_janela(d_bt, n_total)
        )
      }
      message("  OK: ", chave, " (NW lag = ", lag_nw, ")")
    }
  }
  
  if (length(lista_mensal) == 0) stop("Nenhum modelo COVID + HAC foi ajustado.")
  
  df_mensal   <- bind_rows(lista_mensal)
  df_coef     <- bind_rows(lista_coef) %>%
    group_by(categoria, modelo_id, termo) %>%
    mutate(razao_EP_vs_modelo = round(EP / EP[erro_padrao == "Modelo (glm.nb)"][1], 3)) %>%
    ungroup()
  df_lb       <- bind_rows(lista_lb)
  df_acf      <- bind_rows(lista_acf)
  df_lrt      <- bind_rows(lista_lrt)
  df_aic      <- bind_rows(lista_aic)
  df_ajuste   <- bind_rows(lista_ajuste)
  df_bt_met   <- bind_rows(lista_bt_met)
  df_bt_mens  <- bind_rows(lista_bt_mensal)
  Q_LIMITE <- 0.05
  
  ajustar_pos <- function(p, periodo, metodo) {
    out <- rep(NA_real_, length(p))
    i <- periodo == "Pos-enchente"
    out[i] <- p.adjust(p[i], method = metodo)
    out
  }
  
  df_mensal <- df_mensal %>%
    group_by(categoria, modelo_id) %>%
    mutate(
      q_holm_hac       = ajustar_pos(p_bruto_hac,        periodo, "holm"),
      q_bh_fixo        = ajustar_pos(p_bruto_fixo,       periodo, "BH"),
      q_bh_hac         = ajustar_pos(p_bruto_hac,        periodo, "BH"),
      q_bh_hac_lagalt  = ajustar_pos(p_bruto_hac_lagalt, periodo, "BH"),
      q_by_hac         = ajustar_pos(p_bruto_hac,        periodo, "BY"),
      sig_holm_hac      = q_holm_hac      < Q_LIMITE,
      sig_bh_fixo       = q_bh_fixo       < Q_LIMITE,
      sig_bh_hac        = q_bh_hac        < Q_LIMITE,
      sig_bh_hac_lagalt = q_bh_hac_lagalt < Q_LIMITE,
      sig_by_hac        = q_by_hac        < Q_LIMITE
    ) %>%
    ungroup()
  df_mensal <- df_mensal %>%
    group_by(categoria, modelo_id) %>%
    mutate(
      n_testes_94      = n(),
      p_bonf94_hac     = pmin(1, p_bruto_hac * n_testes_94),
      q_holm94_hac     = p.adjust(p_bruto_hac,  method = "holm"),
      q_bh94_hac       = p.adjust(p_bruto_hac,  method = "BH"),
      q_by94_hac       = p.adjust(p_bruto_hac,  method = "BY"),
      q_bh94_fixo      = p.adjust(p_bruto_fixo, method = "BH"),
      sig_bonf94_hac   = p_bonf94_hac < Q_LIMITE,
      sig_holm94_hac   = q_holm94_hac < Q_LIMITE,
      sig_bh94_hac     = q_bh94_hac   < Q_LIMITE,
      sig_by94_hac     = q_by94_hac   < Q_LIMITE,
      sig_bh94_fixo    = q_bh94_fixo  < Q_LIMITE
    ) %>%
    ungroup()
  resumo_fdr94 <- df_mensal %>%
    group_by(categoria, modelo_id, principal, periodo) %>%
    summarise(
      n_meses                = n(),
      n_testes_familia       = first(n_testes_94),
      n_p_bruto_lt_005_hac   = sum(p_bruto_hac < 0.05, na.rm = TRUE),
      n_sig_bonf94_hac       = sum(sig_bonf94_hac, na.rm = TRUE),
      n_sig_holm94_hac       = sum(sig_holm94_hac, na.rm = TRUE),
      n_sig_BH94_hac         = sum(sig_bh94_hac, na.rm = TRUE),
      n_sig_BY94_hac         = sum(sig_by94_hac, na.rm = TRUE),
      n_sig_BH94_fixo        = sum(sig_bh94_fixo, na.rm = TRUE),
      meses_sig_bonf94_hac   = paste(format(data[which(sig_bonf94_hac)], "%Y-%m"), collapse = "; "),
      meses_sig_BH94_hac     = paste(format(data[which(sig_bh94_hac)],   "%Y-%m"), collapse = "; "),
      meses_sig_BY94_hac     = paste(format(data[which(sig_by94_hac)],   "%Y-%m"), collapse = "; "),
      .groups = "drop"
    ) %>%
    arrange(categoria, modelo_id, desc(periodo))
  
  resumo_fdr <- df_mensal %>%
    filter(periodo == "Pos-enchente") %>%
    group_by(categoria, modelo_id, principal) %>%
    summarise(
      n_meses_pos            = n(),
      n_p_bruto_lt_005_hac   = sum(p_bruto_hac < 0.05, na.rm = TRUE),
      n_sig_bonf18_hac       = sum(sig_bonf18_hac, na.rm = TRUE),
      n_sig_holm18_hac       = sum(sig_holm_hac, na.rm = TRUE),
      n_sig_BH_hac           = sum(sig_bh_hac, na.rm = TRUE),
      n_sig_BY_hac           = sum(sig_by_hac, na.rm = TRUE),
      n_sig_BH_fixo          = sum(sig_bh_fixo, na.rm = TRUE),
      n_sig_BH_hac_lagalt    = sum(sig_bh_hac_lagalt, na.rm = TRUE),
      meses_sig_bonf18_hac   = paste(format(data[which(sig_bonf18_hac)], "%Y-%m"), collapse = "; "),
      meses_sig_BH_hac       = paste(format(data[which(sig_bh_hac)],     "%Y-%m"), collapse = "; "),
      meses_sig_BY_hac       = paste(format(data[which(sig_by_hac)],     "%Y-%m"), collapse = "; "),
      .groups = "drop"
    ) %>%
    arrange(categoria, modelo_id)
  chk2 <- checar_p(df_mensal,
                   cols = c("p_bruto_fixo", "p_bruto_hac", "p_bruto_hac_lagalt",
                            "p_bonf18_fixo", "p_bonf18_hac", "p_bonf18_hac_lagalt"),
                   rotulo = "Analise 2 (COVID + HAC)")
  chk_coef <- df_coef %>% filter(!is.finite(EP) | !is.finite(p_valor))
  if (nrow(chk_coef) > 0) warning(nrow(chk_coef), " coeficiente(s) com EP/p-valor NA. Ver aba 99_Checagem_NA.", call. = FALSE)
  
  df_checagem <- bind_rows(chk1, chk2)
  if (nrow(df_checagem) == 0) {
    df_checagem <- data.frame(status = "Nenhum NA/NaN em p-valores pos-enchente (blocos 1 e 2)")
  }
  if (nrow(chk_coef) == 0) {
    df_checagem_coef <- data.frame(status = "Nenhum NA/NaN em EP/p-valor dos coeficientes")
  } else {
    df_checagem_coef <- chk_coef
  }
  
  resumo_pos <- df_mensal %>%
    filter(periodo == "Pos-enchente") %>%
    group_by(categoria, modelo_id, principal) %>%
    summarise(
      n_meses_pos         = n(),
      n_testes_bonferroni = first(n_testes_bonferroni),
      lag_NW              = first(lag_NW),
      n_p_NA_hac          = sum(!is.finite(p_bruto_hac)),                      
      n_sig_bonf18_fixo   = sum(sig_bonf18_fixo, na.rm = TRUE),            
      n_sig_bonf18_hac    = sum(sig_bonf18_hac, na.rm = TRUE),
      n_sig_bonf18_hac_lag_alt = sum(sig_bonf18_hac_lagalt, na.rm = TRUE),
      meses_sig_hac       = paste(format(data[which(sig_bonf18_hac)], "%Y-%m"), collapse = "; "), 
      largura_media_PI_fixo = round(mean(pi_sup_fixo - pi_inf_fixo), 1),
      largura_media_PI_hac  = round(mean(pi_sup_hac  - pi_inf_hac), 1),
      .groups = "drop"
    ) %>%
    arrange(categoria, modelo_id)
  
  cat("\n--- Ljung-Box (residuos do modelo com dummy de COVID) ---\n"); print(as.data.frame(df_lb))
  cat("\n--- Dummy de COVID: LRT ---\n"); print(as.data.frame(df_lrt))
  cat("\n--- Ajuste nos ultimos 12/24 meses pre-enchente (dentro da amostra) ---\n"); print(as.data.frame(df_ajuste))
  cat("\n--- Backtest nos ultimos 12/24 meses pre-enchente (fora da amostra) ---\n"); print(as.data.frame(df_bt_met))
  cat("\n--- Pos-enchente: significancia (Bonferroni 18) ---\n"); print(as.data.frame(resumo_pos))
  cat("\n--- Sensibilidade: Bonferroni 18 x Holm x FDR (BH, BY), 18 meses pos-enchente ---\n"); print(as.data.frame(resumo_fdr))
  cat("\n--- Sensibilidade: familia de 94 testes (Bonferroni 94, Holm, BH, BY) ---\n"); print(as.data.frame(resumo_fdr94))
  cat("\n--- Checagem de NA/NaN em p-valores ---\n"); print(as.data.frame(df_checagem))
  for (nome_cat in unique(df_mensal$categoria)) {
    p_acf <- ggplot(filter(df_acf, categoria == nome_cat), aes(x = lag, y = acf)) +
      geom_col(width = 0.6, fill = "steelblue") +
      geom_hline(yintercept = 0, color = "gray30") +
      geom_hline(aes(yintercept =  limite_95), linetype = "dashed", color = "red") +
      geom_hline(aes(yintercept = -limite_95), linetype = "dashed", color = "red") +
      facet_wrap(~modelo_id, ncol = 2) +
      theme_minimal(base_size = 10) +
      labs(title = paste0("ACF dos residuos de Pearson (modelo com dummy COVID) - Severidade ", nome_cat),
           subtitle = "Periodo de ajuste (pre-enchente) | Tracejado = limite aproximado de 95%",
           x = "Defasagem (meses)", y = "Autocorrelacao")
    lista_graficos[[paste0("g_acf_", nome_cat)]] <- p_acf
    print(p_acf); ggsave(paste0(nome_servico, "_acf_residuos_", tolower(nome_cat), ".png"), p_acf, width = 8, height = 4, dpi = 300)
    d     <- df_mensal %>% filter(categoria == nome_cat)
    d_sig <- d %>% filter(periodo == "Pos-enchente", sig_bonf18_hac %in% TRUE)   
    p_pi <- ggplot(d, aes(x = data)) +
      geom_ribbon(aes(ymin = pi_inf_fixo / populacao * 1e5, ymax = pi_sup_fixo / populacao * 1e5),
                  fill = "gray50", alpha = 0.30) +
      geom_ribbon(aes(ymin = pi_inf_hac / populacao * 1e5, ymax = pi_sup_hac / populacao * 1e5),
                  fill = "orange", alpha = 0.25) +
      geom_line(aes(y = taxa_obs), color = "black", linewidth = 0.8) +
      geom_line(aes(y = taxa_esp), color = "steelblue", linetype = "dashed", linewidth = 0.8) +
      geom_vline(xintercept = DATA_INTERVENCAO, color = "orange4", linetype = "dotted", linewidth = 1) +
      geom_point(data = d_sig, aes(y = taxa_obs), color = "red", size = 2.8) +
      facet_wrap(~modelo_id, ncol = 1) +
      theme_minimal(base_size = 10) +
      labs(title = paste0("Dummy COVID + Newey-West - Severidade ", nome_cat),
           subtitle = "Cinza = PI 95% (parametros fixos) | Laranja = PI 95% (parametros incertos, NW) | Vermelho = sig. Bonferroni 18",
           x = NULL, y = "Taxa por 100 mil hab.")
    lista_graficos[[paste0("g_pi_", nome_cat)]] <- p_pi
    print(p_pi); ggsave(paste0(nome_servico, "_covid_hac_bonf18_", tolower(nome_cat), ".png"), p_pi, width = 9, height = 7, dpi = 300)
    b <- df_bt_mens %>% filter(categoria == nome_cat)
    if (nrow(b) == 0) next
    b24 <- b %>% filter(janela_meses == max(JANELAS_MESES))
    p_bt <- ggplot(b, aes(x = data)) +
      geom_ribbon(data = b24, aes(ymin = pi_inf_hac / populacao * 1e5, ymax = pi_sup_hac / populacao * 1e5),
                  fill = "orange", alpha = 0.25) +
      geom_line(data = b24, aes(y = observado / populacao * 1e5), color = "black", linewidth = 0.8) +
      geom_line(aes(y = esperado / populacao * 1e5, color = factor(janela_meses)),
                linetype = "dashed", linewidth = 0.8) +
      facet_wrap(~modelo_id, ncol = 1) +
      scale_color_brewer(palette = "Set1") +
      theme_minimal(base_size = 10) + theme(legend.position = "bottom") +
      labs(title = paste0("Backtest pre-enchente - Severidade ", nome_cat),
           subtitle = "Preto = observado | Tracejado = previsao do modelo re-ajustado sem a janela | Faixa = PI 95% (janela de 24 meses)",
           x = NULL, y = "Taxa por 100 mil hab.", color = "Janela (meses)")
    lista_graficos[[paste0("g_bt_", nome_cat)]] <- p_bt
    print(p_bt); ggsave(paste0(nome_servico, "_backtest_pre_enchente_", tolower(nome_cat), ".png"), p_bt, width = 9, height = 7, dpi = 300)
  }
  arquivo_covid <- file.path(OUTPUT_DIR, paste0("analise_", nome_servico, "_covid_hac_bonf18_backtest.xlsx"))
  mensal_por_modelo <- split(df_mensal, paste0(df_mensal$categoria, "_", df_mensal$modelo_id))
  names(mensal_por_modelo) <- paste0("10_Mensal_", names(mensal_por_modelo))
  write.xlsx(c(
      list(
        "00_Resumo_Pos_Bonf18"     = resumo_pos,
        "01_Coef_EP_NeweyWest"     = df_coef,
        "02_LjungBox"              = df_lb,
        "03_ACF_Residuos"          = df_acf,
        "04_LRT_dummy_COVID"       = df_lrt,
        "05_AIC_Modelos_COVID"     = df_aic,
        "06_Ajuste_Ult12_24m"      = df_ajuste,
        "07_Backtest_Metricas"     = df_bt_met,
        "08_Backtest_Mensal"       = df_bt_mens,
        "09_Resumo_FDR"            = resumo_fdr,
        "09b_Resumo_FDR_94"        = resumo_fdr94,
        "99_Checagem_NA"           = df_checagem,
        "99_Checagem_NA_coef"      = df_checagem_coef
      ),mensal_por_modelo
    ),
    file = arquivo_covid, overwrite = TRUE
  )
 cat("\nArquivo COVID + HAC + Bonferroni 18 + backtest exportado: ", arquivo_covid, "\n", sep = "")
  cat("Bonferroni: n_testes = ", paste(unique(df_mensal$n_testes_bonferroni), collapse = ", "),
      " (meses da serie, por categoria e modelo)\n", sep = "")
invisible(list(
    servico      = nome_servico,
    resumo_pos   = resumo_pos,
    resumo_fdr   = resumo_fdr,
    resumo_fdr94 = resumo_fdr94,
    aic          = df_aic,
    mensal       = df_mensal,
    checagem     = df_checagem
  ))
} 
N_POS_GLOBAL    <- sum(seq(DATA_INICIO, DATA_FIM, by = "month") >= DATA_INTERVENCAO)   
MODELO_TABELA   <- MODELO_PRINCIPAL    
COR_VERDE       <- "#2d775b"             
COR_CINZA_CLARO <- "#d7ddd9"
COR_TEXTO       <- "#2d2d2d"
ROTULO_SERVICO  <- c(acolhimento = "INITIAL ASSESSMENTS", crise = "CRISIS CARE",
                     psicossocial = "PSYCHOSOCIAL CARE", psiquiatria = "PSYCHIATRIST",
                     psicologo = "PSYCHOLOGIST")
ROTULO_SEVERIDADE <- c(Baixa = "Low Severity", Moderada = "Moderate Severity", Alta = "High Severity")
fmt_int <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
fmt_dec <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")
fmt_p   <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
estrelas <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))
mes_abrev <- function(d) paste(month.abb[month(d)], year(d))      
mes_nome  <- function(d) paste(month.name[month(d)], year(d))
dados_tabelas <- function(resultados) {
  bind_rows(lapply(resultados, function(r) {
    r$mensal %>%
      filter(modelo_id == MODELO_TABELA) %>%
      mutate(servico_chave = norm_nome(r$servico))
  })) %>%
    mutate(pct = (observado - esperado) / esperado * 100)
}
ordem_servicos <- function(dt) {
  ch <- unique(dt$servico_chave)
  c(intersect(names(ROTULO_SERVICO), ch), setdiff(ch, names(ROTULO_SERVICO)))
}
rotulo_servico <- function(ch) if (ch %in% names(ROTULO_SERVICO)) unname(ROTULO_SERVICO[ch]) else toupper(ch)
nota_rodape <- function(tab2 = FALSE) {
  modelo_txt <- if (MODELO_TABELA == "M2") "trend + seasonality" else "trend"
  paste0(
    "Expected = counterfactual from a negative binomial model (", modelo_txt,
    ", COVID-19 indicator set to zero) fitted to the pre-flood period (before ",
    month.name[month(DATA_INTERVENCAO)], " ", year(DATA_INTERVENCAO), "); 95% PI = 95% prediction interval ",
    "incorporating parameter uncertainty (Newey-West covariance). Percent change = (observed - expected) / expected x 100. ",
    "* p < 0.05; ** p < 0.01; *** p < 0.001 after Bonferroni correction for the ", N_POS_GLOBAL,
    " post-flood months (", mes_nome(DATA_INTERVENCAO), " to ", mes_nome(DATA_FIM), ")",
    if (!tab2) "; April 2024 is not among the tested months and is shown for reference." else ".")
}
estilo_base <- function(ft, n_cols) {ft <- theme_booktabs(ft)
  ft <- font(ft, fontname = "Arial", part = "all")
  ft <- fontsize(ft, size = 7.5, part = "all")
  ft <- color(ft, color = COR_TEXTO, part = "body")
  ft <- bg(ft, bg = COR_VERDE, part = "header")
  ft <- color(ft, color = "white", part = "header")
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "all")
  ft <- align(ft, j = 1, align = "left", part = "all")
  ft <- valign(ft, valign = "center", part = "all")
  ft <- padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
  set_table_properties(ft, layout = "fixed")
}
montar_tabela1 <- function(dt) {
  meses <- c(DATA_INTERVENCAO %m-% months(1), DATA_INTERVENCAO, DATA_INTERVENCAO %m+% months(1))
  fases <- c("Pre-event", "Event phase", "Post-event")
  linhas <- list(); tipo <- character()
  for (ch in ordem_servicos(dt)) {
    linhas[[length(linhas) + 1]] <- c(rotulo_servico(ch), rep("", 9)); tipo <- c(tipo, "grupo")
    for (cat in names(ROTULO_SEVERIDADE)) {
      cel <- unname(ROTULO_SEVERIDADE[cat])
      for (m in as.list(meses)) {
        d <- dt %>% filter(servico_chave == ch, categoria == cat, data == m)
        if (nrow(d) == 0) { cel <- c(cel, "", "", ""); next }
        cel <- c(cel,
                 fmt_int(d$observado[1]),
                 paste0(fmt_dec(d$esperado[1], 2), " (", fmt_int(d$pi_inf_hac[1]), "-", fmt_int(d$pi_sup_hac[1]), ")"),
                 paste0(sprintf("%.2f", d$pct[1]), estrelas(d$p_bonf18_hac[1])))
      }
      linhas[[length(linhas) + 1]] <- cel; tipo <- c(tipo, "linha")
    }
  }
  df <- as.data.frame(do.call(rbind, linhas), stringsAsFactors = FALSE)
  names(df) <- c("variavel", paste0(c("o", "e", "pc"), rep(1:3, each = 3)))
  cab <- paste0(fases, " (", month.name[month(meses)], " ", year(meses), ")")
  
  ft <- flextable(df)
  ft <- set_header_labels(ft, variavel = "Variable",
                          o1 = "Observed", e1 = "Expected (95% PI)", pc1 = "Percent change (%)",
                          o2 = "Observed", e2 = "Expected (95% PI)", pc2 = "Percent change (%)",
                          o3 = "Observed", e3 = "Expected (95% PI)", pc3 = "Percent change (%)")
  ft <- add_header_row(ft, top = TRUE, values = c("Variable", cab), colwidths = c(1, 3, 3, 3))
  ft <- merge_at(ft, i = 1:2, j = 1, part = "header")
  ft <- estilo_base(ft, ncol(df))
  for (i in which(tipo == "grupo")) {
    ft <- merge_at(ft, i = i, j = 1:ncol(df), part = "body")
    ft <- bold(ft, i = i, bold = TRUE, part = "body")
    ft <- bg(ft, i = i, bg = COR_CINZA_CLARO, part = "body")
  }
  ft <- width(ft, j = 1, width = 1.35)
  for (k in 1:3) {
    ft <- width(ft, j = 3 * (k - 1) + 2, width = 0.6)
    ft <- width(ft, j = 3 * (k - 1) + 3, width = 1.4)
    ft <- width(ft, j = 3 * (k - 1) + 4, width = 0.8)
  }
  ft <- add_footer_lines(ft, values = nota_rodape(FALSE))
  ft <- fontsize(ft, size = 7, part = "footer")
  ft <- align(ft, align = "left", part = "footer")
  ft
}
montar_tabela2 <- function(dt, ch) {
  ini <- DATA_INTERVENCAO %m+% months(2)                    
  d0  <- dt %>% filter(servico_chave == ch, data >= ini)
  meses <- sort(unique(d0$data))
  linhas <- lapply(meses, function(m) {
    cel <- mes_abrev(m)
    for (cat in names(ROTULO_SEVERIDADE)) {
      d <- d0 %>% filter(categoria == cat, data == m)
      if (nrow(d) == 0) { cel <- c(cel, "", "", "", ""); next }
      cel <- c(cel,
               fmt_int(d$observado[1]),
               paste0(fmt_dec(d$esperado[1], 2), " (", fmt_int(d$pi_inf_hac[1]), "-", fmt_int(d$pi_sup_hac[1]), ")"),
               paste0(sprintf("%.2f", d$pct[1]), estrelas(d$p_bonf18_hac[1])),
               fmt_p(d$p_bonf18_hac[1]))
      }
    cel
  })
  df <- as.data.frame(do.call(rbind, linhas), stringsAsFactors = FALSE)
  names(df) <- c("mes", paste0(c("o", "e", "pc", "bp"), rep(1:3, each = 4)))
  rot <- list(mes = "")
  for (k in 1:3) {
    rot[[paste0("o", k)]]  <- "Observed";           rot[[paste0("e", k)]]  <- "Expected (95% PI)"
    rot[[paste0("pc", k)]] <- "Percent change (%)"; rot[[paste0("bp", k)]] <- "Bonferroni p (18 tests)"
  }
  ft <- flextable(df)
  ft <- do.call(set_header_labels, c(list(ft), rot))
  ft <- add_header_row(ft, top = TRUE, values = c("Month", unname(ROTULO_SEVERIDADE)), colwidths = c(1, 4, 4, 4))
  ft <- merge_at(ft, i = 1:2, j = 1, part = "header")
  ft <- estilo_base(ft, ncol(df))
  ft <- width(ft, j = 1, width = 0.7)
  for (k in 1:3) {
    b <- 4 * (k - 1) + 1
    ft <- width(ft, j = b + 1, width = 0.5)
    ft <- width(ft, j = b + 2, width = 1.3)
    ft <- width(ft, j = b + 3, width = 0.75)
    ft <- width(ft, j = b + 4, width = 0.7)
  } 
  ft <- add_footer_lines(ft, values = nota_rodape(TRUE))
  ft <- fontsize(ft, size = 7, part = "footer")
  ft <- align(ft, align = "left", part = "footer")
  ft
}
gerar_word_tabelas <- function(resultados, arquivo_docx) {
  dt <- dados_tabelas(resultados)
  if (nrow(dt) == 0) stop("Sem dados para as tabelas Word (modelo ", MODELO_TABELA, ").")
  titulo <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(bold = TRUE, font.size = 10, font.family = "Arial"))))
  doc <- read_docx()
  doc <- body_set_default_section(doc, prop_section(
    page_size    = page_size(orient = "landscape", width = 11.69, height = 8.27),
    page_margins = page_mar(top = 0.7, bottom = 0.7, left = 0.6, right = 0.6)))
  doc <- titulo(doc, paste0("Table 1. Observed and expected monthly counts around the flood (",
                            month.name[month(DATA_INTERVENCAO %m-% months(1))], " to ",
                            mes_nome(DATA_INTERVENCAO %m+% months(1)), ")"))
  doc <- body_add_flextable(doc, montar_tabela1(dt))
  ini <- DATA_INTERVENCAO %m+% months(2)
  for (ch in ordem_servicos(dt)) {
    doc <- body_add_break(doc, pos = "after")
    doc <- titulo(doc, paste0("Table 2 (", rotulo_servico(ch), "). Observed and expected monthly counts, ",
                              mes_nome(ini), " to ", mes_nome(DATA_FIM), ", with Bonferroni correction for 18 tests"))
    doc <- body_add_flextable(doc, montar_tabela2(dt, ch))
  }
  print(doc, target = arquivo_docx)
  invisible(arquivo_docx)
}
resultados <- list()
falhas <- character()
for (s in SERVICOS) {
  cat("\n\n", strrep("#", 70), "\n  SERVICO: ", s, "\n", strrep("#", 70), "\n", sep = "")
  r <- tryCatch(
    withCallingHandlers(
      rodar_servico(s),
      error = function(e) {
        cat("\n--- ERRO em [", s, "] ---\n", conditionMessage(e), "\n", sep = "")
        cat("Chamada que falhou:\n"); print(conditionCall(e))
        cat("Pilha (ultimas chamadas):\n")
        for (cl in tail(sys.calls(), 15)) cat("  ", substr(paste(deparse(cl), collapse = " "), 1, 150), "\n", sep = "")
      }
    ),
    error = function(e) {
      falhas <<- c(falhas, paste0(s, ": ", conditionMessage(e)))
      message("FALHOU [", s, "]: ", conditionMessage(e))
      NULL
    }
  )
  if (!is.null(r)) resultados[[s]] <- r
}
if (length(resultados) > 0) {
  empilhar <- function(campo) {
    bind_rows(lapply(resultados, function(r) mutate(r[[campo]], servico = r$servico, .before = 1)))
  } 
  comparacao <- empilhar("resumo_fdr") %>%
    select(servico, categoria, modelo_id, principal, n_meses_pos, n_p_bruto_lt_005_hac,
           n_sig_bonf18_hac, n_sig_holm18_hac, n_sig_BH_hac, n_sig_BY_hac) %>%
    left_join(
      empilhar("resumo_fdr94") %>%
        filter(periodo == "Pos-enchente") %>%
        select(servico, categoria, modelo_id, n_testes_familia,
               n_sig_bonf94_hac, n_sig_holm94_hac, n_sig_BH94_hac, n_sig_BY94_hac),
      by = c("servico", "categoria", "modelo_id")
    ) %>%
    arrange(servico, categoria, modelo_id)
  
  checagem_todas <- bind_rows(lapply(resultados, function(r) mutate(r$checagem, servico = r$servico, .before = 1)))
  falhas_df <- if (length(falhas) == 0) data.frame(status = "Todos os servicos rodaram") else data.frame(falha = falhas)
 arquivo_consolidado <- file.path(OUTPUT_DIR, "consolidado_todos_servicos_correcoes.xlsx")
  write.xlsx(
    list(
      "00_Comparacao_Correcoes" = comparacao,
      "01_Resumo_Pos_Bonf18"    = empilhar("resumo_pos"),
      "02_Resumo_FDR_18"        = empilhar("resumo_fdr"),
      "03_Resumo_FDR_94"        = empilhar("resumo_fdr94"),
      "04_AIC_Modelos_COVID"    = empilhar("aic"),
      "05_Checagem_NA"          = checagem_todas,
      "06_Falhas"               = falhas_df
    ),
    file = arquivo_consolidado, overwrite = TRUE
  )
  cat("\n\nConsolidado exportado: ", arquivo_consolidado, "\n", sep = "")
  cat("Servicos processados: ", paste(names(resultados), collapse = ", "), "\n", sep = "")
  arquivo_docx <- file.path(OUTPUT_DIR, "tabelas_resultados_todos_servicos.docx")
  tryCatch({
    gerar_word_tabelas(resultados, arquivo_docx)
    cat("Tabelas Word exportadas: ", arquivo_docx, "\n", sep = "")
  }, error = function(e) message("FALHOU ao gerar o Word: ", conditionMessage(e)))
}
if (length(falhas) > 0) {
  cat("\nServicos com falha:\n"); cat(paste0("  - ", falhas, collapse = "\n"), "\n", sep = "")
}