
library(MASS)
library(dplyr)
library(openxlsx)
library(ggplot2)
library(tidyr)
library(lubridate)
library(sandwich)

BASE_DIR   <- ""
INPUT_DIR  <- file.path(BASE_DIR, "")
OUTPUT_DIR <- file.path(BASE_DIR, "")

DATA_INTERVENCAO <- as.Date("2024-05-01")
DATA_INICIO      <- as.Date("2018-01-01")
DATA_FIM         <- as.Date("2025-10-01")
COVID_INI        <- as.Date("2020-01-01")
COVID_FIM        <- as.Date("2021-12-01")
LAGS_LJUNGBOX    <- c(6, 12)
LAG_ACF_MAX      <- 24
NW_LAG           <- NA
NW_LAG_ALT       <- 6
JANELAS_MESES    <- c(12, 24)
N_SIM            <- 5000
SEED_SIM         <- 2026

cenarios <- list(
  list(id = "BASE",     label = "Ajuste ate abr/2024 (original)",          fim_ajuste = as.Date("2024-05-01")),
  list(id = "SENS_MAR", label = "Ajuste ate mar/2024 (abril = transicao)", fim_ajuste = as.Date("2024-04-01"))
)

args    <- commandArgs(trailingOnly = TRUE)
servico <- if (length(args) >= 1 && nzchar(args[[1]])) args[[1]] else "psiquiatria"

arquivo_entrada <- if (grepl("\\.xlsx$", servico, ignore.case = TRUE)) {
  if (file.exists(servico)) servico else file.path(INPUT_DIR, servico)
} else {
  file.path(INPUT_DIR, paste0(servico, ".xlsx"))
}
if (!file.exists(arquivo_entrada)) stop("Arquivo de entrada nao encontrado: ", arquivo_entrada)
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)
setwd(OUTPUT_DIR)

normalizar_data_excel <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))
  as.Date(x)
}

dados <- read.xlsx(arquivo_entrada)
dados$data <- normalizar_data_excel(dados$data)

categorias <- list(
  list(e = "ocorrencias_Severidade.Baixa",    p = "populacao_Severidade.Baixa",    nome = "Baixa"),
  list(e = "ocorrencias_Severidade.Moderada", p = "populacao_Severidade.Moderada", nome = "Moderada"),
  list(e = "ocorrencias_Severidade.Alta",     p = "populacao_Severidade.Alta",     nome = "Alta")
)
colunas_necessarias <- c("data", unlist(lapply(categorias, function(cat) c(cat$e, cat$p)), use.names = FALSE))
faltantes <- setdiff(colunas_necessarias, names(dados))
if (length(faltantes) > 0) stop("Colunas ausentes: ", paste(faltantes, collapse = ", "))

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
    sin12   = sin(mes_rad), cos12 = cos(mes_rad),
    sin6    = sin(2 * mes_rad), cos6 = cos(2 * mes_rad),
    covid   = as.integer(data >= COVID_INI & data <= COVID_FIM)
  )

lag_nw_de <- function(n) if (is.na(NW_LAG)) floor(4 * (n / 100)^(2/9)) else NW_LAG

pred_sim <- function(beta, V, X, off, theta, obs) {
  b  <- MASS::mvrnorm(N_SIM, mu = beta, Sigma = V)
  mu <- exp(b %*% t(X) + matrix(off, nrow = N_SIM, ncol = length(off), byrow = TRUE))
  p_inf <- vapply(seq_along(obs), function(j)
    mean(pnbinom(obs[j], mu = mu[, j], size = theta)), numeric(1))
  p_sup <- vapply(seq_along(obs), function(j)
    mean(pnbinom(obs[j] - 1, mu = mu[, j], size = theta, lower.tail = FALSE)), numeric(1))
  y   <- matrix(rnbinom(length(mu), mu = as.vector(mu), size = theta), nrow = N_SIM)
  lim <- apply(y, 2, quantile, probs = c(0.025, 0.975), type = 1)
  list(p = pmin(1, 2 * pmin(p_inf, p_sup)), lo = lim[1, ], hi = lim[2, ])
}

pred_fixo <- function(mu, theta, obs) {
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
    n_meses = nrow(d),
    MAE = round(mean(abs(e)), 1), RMSE = round(sqrt(mean(e^2)), 1),
    MAPE_pct = round(100 * mean(abs(e[pos]) / d$observado[pos]), 2),
    vies_medio = round(mean(e), 1), vies_pct = round(100 * sum(e) / sum(d$esperado), 2),
    cobertura_PI95_fixo_pct = round(100 * mean(d$observado >= d$pi_inf_fixo & d$observado <= d$pi_sup_fixo), 1),
    cobertura_PI95_hac_pct  = round(100 * mean(d$observado >= d$pi_inf_hac  & d$observado <= d$pi_sup_hac), 1),
    largura_media_PI_fixo = round(mean(d$pi_sup_fixo - d$pi_inf_fixo), 1),
    largura_media_PI_hac  = round(mean(d$pi_sup_hac  - d$pi_inf_hac), 1),
    n_p_bruto_lt_005_hac  = sum(d$p_bruto_hac < 0.05),
    n_sig_bonf_hac        = sum(pmin(1, d$p_bruto_hac * n_testes) < 0.05)
  )
}

diagnosticar_residuos <- function(modelo, nome_cat, id) {
  r <- as.numeric(na.omit(residuals(modelo, type = "pearson")))
  n <- length(r)
  do.call(rbind, lapply(LAGS_LJUNGBOX[LAGS_LJUNGBOX < n], function(L) {
    bt <- Box.test(r, lag = L, type = "Ljung-Box")
    data.frame(categoria = nome_cat, modelo_id = id, n_resid = n, lag = L,
               Q_LjungBox = round(unname(bt$statistic), 3), p_valor = signif(bt$p.value, 4))
  }))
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

rodar_cenario <- function(cen) {
  L <- list(mensal = list(), coef = list(), lb = list(), aic = list(),
            ajuste = list(), bt_met = list(), bt_mens = list())
  fim <- cen$fim_ajuste
  
  for (categoria in categorias) {
    col_e <- categoria$e; col_p <- categoria$p; nome_cat <- categoria$nome
    
    dados_limpos <- dados_filtrados %>%
      filter(!is.na(.data[[col_p]]), .data[[col_p]] > 0, !is.na(.data[[col_e]]))
    dados_pre <- dados_limpos %>% filter(data < fim)
    
    n_transic  <- sum(dados_limpos$data >= fim & dados_limpos$data < DATA_INTERVENCAO)
    n_sem_trans <- n_total - n_transic                                        
    
    offset_str <- paste0(" + offset(log(`", col_p, "`))")
    y_str      <- paste0("`", col_e, "`")
    dl_cf      <- dados_limpos %>% mutate(covid = 0L)
    
    for (esp in especificacoes) {
      rhs_cov <- paste0(esp$formula, " + covid")
      f_cov   <- paste0(y_str, " ~ ", rhs_cov, offset_str)
      chave   <- paste0(cen$id, "_", nome_cat, "_", esp$id)
      
      modelo <- tryCatch(glm.nb(as.formula(f_cov), data = dados_pre, na.action = na.exclude),
                         error = function(err) { message("  Erro [", chave, "]: ", err$message); NULL })
      if (is.null(modelo)) next
      
      L$aic[[chave]] <- data.frame(
        cenario = cen$id, categoria = nome_cat, modelo_id = esp$id,
        n_ajuste = nobs(modelo), ultimo_mes_ajuste = format(max(dados_pre$data), "%Y-%m"),
        AIC = round(AIC(modelo), 2), BIC = round(BIC(modelo), 2), theta = round(modelo$theta, 3),
        Pearson_Dispersion = round(sum(residuals(modelo, type = "pearson")^2) / modelo$df.residual, 3),
        convergiu = modelo$converged
      )
      
      X     <- model.matrix(as.formula(paste("~", rhs_cov)), data = dl_cf)
      off   <- log(dados_limpos[[col_p]])
      beta  <- coef(modelo)
      stopifnot(identical(colnames(X), names(beta)))
      obs    <- dados_limpos[[col_e]]
      theta  <- modelo$theta
      mu_hat <- as.numeric(predict(modelo, newdata = dl_cf, type = "response"))
      
      lag_nw <- lag_nw_de(nobs(modelo))
      V_mod  <- vcov(modelo)
      V_nw   <- sandwich::NeweyWest(modelo, lag = lag_nw, prewhite = FALSE, adjust = TRUE)
      
      L$coef[[chave]] <- bind_rows(
        tabela_coef(modelo, V_mod, "Modelo (glm.nb)", NA,     nome_cat, esp$id),
        tabela_coef(modelo, V_nw,  "Newey-West",      lag_nw, nome_cat, esp$id)
      ) %>% mutate(cenario = cen$id, .before = 1)
      
      L$lb[[chave]] <- diagnosticar_residuos(modelo, nome_cat, esp$id) %>% mutate(cenario = cen$id, .before = 1)
      
      fx <- pred_fixo(mu_hat, theta, obs)
      set.seed(SEED_SIM); hc <- pred_sim(beta, V_nw, X, off, theta, obs)
      
      df_m <- data.frame(
        cenario = cen$id, categoria = nome_cat, modelo_id = esp$id,
        data = dados_limpos$data,
        periodo = case_when(dados_limpos$data < fim ~ "Pre-enchente (ajuste)",
                            dados_limpos$data < DATA_INTERVENCAO ~ "Transicao (abr/2024)",
                            TRUE ~ "Pos-enchente"),
        populacao = dados_limpos[[col_p]], observado = obs, esperado = mu_hat,
        taxa_obs = obs / dados_limpos[[col_p]] * 1e5, taxa_esp = mu_hat / dados_limpos[[col_p]] * 1e5,
        pi_inf_fixo = fx$lo, pi_sup_fixo = fx$hi, pi_inf_hac = hc$lo, pi_sup_hac = hc$hi,
        p_bruto_fixo = fx$p, p_bruto_hac = hc$p,
        n_testes_18 = 18L, lag_NW = lag_nw
      ) %>%
        mutate(
          p_bonf18_hac = pmin(1, p_bruto_hac * n_testes_18),
          sig_bonf18_hac = p_bonf18_hac < 0.05,
          direcao = if_else(observado > esperado, "Aumento", "Reducao")
        )
      L$mensal[[chave]] <- df_m
      

      pre_all <- df_m %>% filter(data < fim)
      for (H in JANELAS_MESES) {
        L$ajuste[[paste0(chave, "_", H)]] <- cbind(
          data.frame(cenario = cen$id, categoria = nome_cat, modelo_id = esp$id, janela_meses = H,
                     ultimo_mes_janela = format(max(tail(pre_all, H)$data), "%Y-%m"),
                     tipo = "Ajuste (dentro da amostra)"),
          resumir_janela(tail(pre_all, H), 18L)
        )
      }
      

      for (H in JANELAS_MESES) {
        inicio_teste <- fim %m-% months(H)
        treino <- dados_limpos %>% filter(data < inicio_teste)
        teste  <- dados_limpos %>% filter(data >= inicio_teste, data < fim)
        m_bt <- tryCatch(glm.nb(as.formula(f_cov), data = treino, na.action = na.exclude),
                         error = function(err) { message("  Erro backtest [", chave, " H=", H, "]: ", err$message); NULL })
        if (is.null(m_bt) || nrow(teste) == 0) next
        
        teste_cf <- teste %>% mutate(covid = 0L)
        Xt    <- model.matrix(as.formula(paste("~", rhs_cov)), data = teste_cf)
        offt  <- log(teste[[col_p]])
        th    <- m_bt$theta
        mu_t  <- as.numeric(predict(m_bt, newdata = teste_cf, type = "response"))
        Vt    <- sandwich::NeweyWest(m_bt, lag = lag_nw_de(nobs(m_bt)), prewhite = FALSE, adjust = TRUE)
        obs_t <- teste[[col_e]]
        fx_t  <- pred_fixo(mu_t, th, obs_t)
        set.seed(SEED_SIM); hc_t <- pred_sim(coef(m_bt), Vt, Xt, offt, th, obs_t)
        
        d_bt <- data.frame(
          cenario = cen$id, categoria = nome_cat, modelo_id = esp$id, janela_meses = H, data = teste$data,
          populacao = teste[[col_p]], observado = obs_t, esperado = mu_t,
          pi_inf_fixo = fx_t$lo, pi_sup_fixo = fx_t$hi, pi_inf_hac = hc_t$lo, pi_sup_hac = hc_t$hi,
          p_bruto_fixo = fx_t$p, p_bruto_hac = hc_t$p
        )
        L$bt_mens[[paste0(chave, "_", H)]] <- d_bt
        L$bt_met[[paste0(chave, "_", H)]] <- cbind(
          data.frame(cenario = cen$id, categoria = nome_cat, modelo_id = esp$id, janela_meses = H,
                     janela = paste(format(min(teste$data), "%Y-%m"), "a", format(max(teste$data), "%Y-%m")),
                     treino_ate = format(max(treino$data), "%Y-%m"), n_treino = nrow(treino),
                     tipo = "Backtest (fora da amostra)"),
          resumir_janela(d_bt, 18L)
        )
      }
      message("  OK: ", chave)
    }
  }
  lapply(L, bind_rows)
}

res <- lapply(cenarios, rodar_cenario)
names(res) <- sapply(cenarios, `[[`, "id")
emp <- function(nm) bind_rows(lapply(res, `[[`, nm))

df_mensal <- emp("mensal"); df_coef <- emp("coef"); df_lb <- emp("lb"); df_aic <- emp("aic")
df_ajuste <- emp("ajuste"); df_bt_met <- emp("bt_met"); df_bt_mens <- emp("bt_mens")


comp <- df_mensal %>%
  filter(data >= as.Date("2024-04-01")) %>%
  select(categoria, modelo_id, cenario, data, observado, esperado, taxa_esp,
         pi_inf_hac, pi_sup_hac, p_bruto_hac, p_bonf18_hac, sig_bonf18_hac) %>%
  pivot_wider(names_from = cenario,
              values_from = c(esperado, taxa_esp, pi_inf_hac, pi_sup_hac, p_bruto_hac, p_bonf18_hac, sig_bonf18_hac)) %>%
  mutate(
    dif_esperado     = esperado_SENS_MAR - esperado_BASE,
    dif_esperado_pct = round(100 * dif_esperado / esperado_BASE, 2),
    mudou_signif     = sig_bonf18_hac_BASE != sig_bonf18_hac_SENS_MAR,
    base_dentro_PI_sens = esperado_BASE >= pi_inf_hac_SENS_MAR & esperado_BASE <= pi_sup_hac_SENS_MAR
  ) %>%
  arrange(categoria, modelo_id, data)


resumo_comp <- comp %>%
  filter(data >= DATA_INTERVENCAO) %>%
  group_by(categoria, modelo_id) %>%
  summarise(
    n_meses_pos = n(),
    dif_pct_medio_esperado   = round(mean(dif_esperado_pct), 2),
    dif_pct_max_abs_esperado = round(max(abs(dif_esperado_pct)), 2),
    excesso_total_BASE     = round(sum(observado - esperado_BASE), 1),
    excesso_total_SENS_MAR = round(sum(observado - esperado_SENS_MAR), 1),
    excesso_pct_BASE       = round(100 * sum(observado - esperado_BASE) / sum(esperado_BASE), 2),
    excesso_pct_SENS_MAR   = round(100 * sum(observado - esperado_SENS_MAR) / sum(esperado_SENS_MAR), 2),
    n_sig_bonf18_BASE     = sum(sig_bonf18_hac_BASE),
    n_sig_bonf18_SENS_MAR = sum(sig_bonf18_hac_SENS_MAR),
    n_meses_mudou_signif = sum(sig_bonf18_hac_BASE != sig_bonf18_hac_SENS_MAR),
    meses_mudou_signif     = paste(format(data[sig_bonf18_hac_BASE != sig_bonf18_hac_SENS_MAR], "%Y-%m"), collapse = "; "),
    meses_sig_BASE         = paste(format(data[sig_bonf18_hac_BASE], "%Y-%m"), collapse = "; "),
    meses_sig_SENS_MAR     = paste(format(data[sig_bonf18_hac_SENS_MAR], "%Y-%m"), collapse = "; "),
    .groups = "drop"
  )

abril <- comp %>% filter(data == as.Date("2024-04-01")) %>%
  select(categoria, modelo_id, observado, esperado_BASE, esperado_SENS_MAR,
         pi_inf_hac_SENS_MAR, pi_sup_hac_SENS_MAR, p_bruto_hac_SENS_MAR,
         p_bonf18_hac_SENS_MAR, sig_bonf18_hac_SENS_MAR)

bt_comp <- df_bt_met %>%
  select(cenario, categoria, modelo_id, janela_meses, janela, MAE, RMSE, MAPE_pct, vies_pct,
         cobertura_PI95_hac_pct, largura_media_PI_hac, n_sig_bonf_hac) %>%
  arrange(categoria, modelo_id, janela_meses, cenario)

cat("\n--- Resumo BASE x SENS_MAR (pos-enchente, maio/2024 em diante) ---\n"); print(as.data.frame(resumo_comp))
cat("\n--- Abril/2024 (transicao) ---\n"); print(as.data.frame(abril))
cat("\n--- Backtest (SENS_MAR: janela termina em mar/2024) ---\n"); print(as.data.frame(bt_comp))
cat("\n--- Ljung-Box ---\n"); print(as.data.frame(df_lb))


for (nome_cat in unique(df_mensal$categoria)) {
  d <- df_mensal %>% filter(categoria == nome_cat, data >= as.Date("2022-01-01"))
  p <- ggplot(d, aes(x = data)) +
    geom_ribbon(aes(ymin = pi_inf_hac / populacao * 1e5, ymax = pi_sup_hac / populacao * 1e5, fill = cenario),
                alpha = 0.15) +
    geom_line(aes(y = taxa_obs), color = "black", linewidth = 0.8) +
    geom_line(aes(y = taxa_esp, color = cenario), linetype = "dashed", linewidth = 0.8) +
    geom_vline(xintercept = as.Date("2024-04-24"), color = "gray40", linetype = "dotted") +
    geom_vline(xintercept = DATA_INTERVENCAO, color = "orange4", linetype = "dotted") +
    facet_wrap(~modelo_id, ncol = 1) +
    scale_color_brewer(palette = "Set1") + scale_fill_brewer(palette = "Set1") +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom") +
    labs(title = paste0("Sensibilidade a abril/2024 - Severidade ", nome_cat),
         subtitle = "Preto = observado | Tracejado = contrafactual | Faixa = PI 95% (HAC) | Linhas: 24/abr e 1/mai/2024",
         x = NULL, y = "Taxa por 100 mil hab.", color = "Cenario", fill = "Cenario")
  print(p)
  ggsave(paste0("sens_abril_", tolower(nome_cat), ".png"), p, width = 9, height = 7, dpi = 300)
}

arquivo_saida <- file.path(OUTPUT_DIR, paste0("analise_", tools::file_path_sans_ext(basename(arquivo_entrada)),
                                              "_sensibilidade_abril2024.xlsx"))
write.xlsx(
  list(
    "00_Resumo_BASE_vs_SENS"   = resumo_comp,
    "01_Abril2024_transicao"   = abril,
    "02_Comparacao_mensal"     = comp,
    "03_Backtest_comparacao"   = bt_comp,
    "04_Backtest_metricas_full" = df_bt_met,
    "05_Backtest_mensal"       = df_bt_mens,
    "06_Ajuste_Ult12_24m"      = df_ajuste,
    "07_Coef_EP_NeweyWest"     = df_coef,
    "08_AIC_BIC_theta"         = df_aic,
    "09_LjungBox"              = df_lb,
    "10_Mensal_todos"          = df_mensal
  ),
  file = arquivo_saida, overwrite = TRUE
)
cat("\nArquivo exportado: ", arquivo_saida, "\n", sep = "")




