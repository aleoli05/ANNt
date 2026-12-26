#' Concentration_Diversification
#' @export
#' @param Bench_mark Name of benckmark portfolio
#' @param Fixed_N is the number of asset in the benchmark portfolio
#' @param HHi_Cut is the cut number to determine the Concentration (HH Index)
#' @param RRR_Cut is the cut number to determine the diversification
#' @param ANNt_Prob generate the portfolios with ANNt probability only. Default is "No".

#' @author Alexandre Silva de Oliveira

#' @examples
#' Concentration_Diversification(
#' Bench_mark=RM,
#' Fixed_N=500,
#' HHI_Cut=0.15,
#' RRR_Cut=1.222,
#' ANNt_Prob='Yes'
#' )
#'

#' @export
Concentration_Diversification <- function(Bench_mark=RM,
                       Fixed_N=500,
                       HHI_Cut=0.15,
                       RRR_Cut=1.222,
                       ANNt_Prob='Yes'){
# ==============================================================================
# AVALIAÇÃO DE CONCENTRAÇÃO E DIVERSIFICAÇÃO COM N_t EXATO NAS 27 JANELAS
# Entradas por carteira:
#   - ret_27:   vetor numérico de 27 retornos anualizados
#   - vol_27:   vetor numérico de 27 desvios padrão anualizados
#   - n_assets_27: vetor inteiro de 27 posições com o nº exato de ativos (1 a 40)
#   - bench_vol_27: vetor de 27 desvios padrão anualizados da Proxy de Mercado (40)
# ==============================================================================
#C:\Geral\Stock_Exchange_Europe\Data Germany\Backup_ANNt_^GDAXI_MSE_T4_Out_ANNt__0.001_Yes,1e-04_20000_Yes,20,500,Cov,0.01,0.8_2026_11_06
library(writexl)

load('~/Comparativo_RETORNOS_Horizon_Anual.rda')
load('~/Comparativo_Volatility_Horizon_Anual.rda')
load('~/Weights_Sharpe_Horizon.rda')

load('~/Weights_MKW_Horizon.rda')
load('~/Weights_Sharpe_Horizon.rda')
load('~/Weights_MF_EQ_Horizon.rda')
load('~/Weights_MF_MKW_Horizon.rda')
load('~/Weights_MF_Sharpe_Horizon.rda')
load('~/Weights_ANNt_EQ_Horizon.rda')
load('~/Weights_ANNt_MKW_Horizon.rda')
load('~/Weights_ANNt_Sharpe_Horizon.rda')
load('~/Weights_ANNt_MAX_Horizon.rda')
load('~/Weights_ANNt_PROB_Horizon.rda')


# ==============================================================================

# 1. FUNÇÃO COMPLETA COM CONVERSÃO AUTOMÁTICA DE PERCENTUAL PARA DECIMAL
# ==============================================================================

analyze_portfolio_from_df <- function(Portfolio_name, df_weights = NULL,
                                      ret_vec, vol_vec, bench_vol_vec,
                                      fixed_n = 40, periods_per_year = 1,
                                      hhi_cut = 0.15, rrr_cut = 1.225,
                                      is_benchmark = FALSE) {
  # Helper para converter automaticamente valores em pontos percentuais (ex.: -27.79 -> -0.2779)
  to_decimal <- function(x) {
    x <- as.numeric(x)
    if (max(abs(x), na.rm = TRUE) > 1.5) x / 100 else x
  }

  ret_vec       <- to_decimal(ret_vec)
  vol_vec       <- to_decimal(vol_vec)
  bench_vol_vec <- to_decimal(bench_vol_vec)

  # Caso especial: Benchmark sem data.frame de pesos (ex.: ATX Prime com 40 ativos)
  if (is.null(df_weights)) {
    n_win <- length(ret_vec)
    stopifnot(length(vol_vec) == n_win, length(bench_vol_vec) == n_win)

    mean_vol     <- mean(vol_vec, na.rm = TRUE)
    mean_bench   <- mean(bench_vol_vec, na.rm = TRUE)
    rrr          <- mean_vol / mean_bench
    geom_ann_ret <- prod(1 + ret_vec)^(periods_per_year / n_win) - 1
    sharpe_geom  <- geom_ann_ret / mean_vol
    hhi_ref      <- 1 / fixed_n

    summary_row <- data.frame(
      Portfolio      = Portfolio_name,
      Rebalances_T   = n_win,
      Assets_Min_Max = sprintf("%d", fixed_n),
      Mean_N         = round(fixed_n, 1),
      Mean_HHI       = sprintf("%.3f (%s)", hhi_ref, ifelse(hhi_ref > hhi_cut, "Above", "Below")),
      Mean_Neff      = round(fixed_n, 2),
      Mean_Max_W     = sprintf("%.1f%%", (1 / fixed_n) * 100),
      Conc_Win_Pct   = ifelse(hhi_ref > hhi_cut, "100%", "0%"),
      Geom_Ann_Ret   = sprintf("%.1f%%", geom_ann_ret * 100),
      Mean_Ann_Vol   = sprintf("%.1f%%", mean_vol * 100),
      RRR            = sprintf("%.2f (Ref)", rrr),
      Sharpe_Geom    = round(sharpe_geom, 2),
      Classification = sprintf("Market Benchmark (%d)", fixed_n),
      stringsAsFactors = FALSE
    )

    return(list(summary = summary_row, by_window = NULL))
  }

  # Caso padrão: Carteira com data.frame de pesos (pares de linhas: datas/tickers + dias/pesos)
  raw_df <- as.data.frame(df_weights, stringsAsFactors = FALSE)
  col1 <- trimws(as.character(raw_df[[1]]))

  date_rows <- which(grepl("^(\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}|\\d{1,2}[-/]\\d{1,2}[-/]\\d{4})$", col1))

  if (length(date_rows) == 0) {
    stop(sprintf(
      "Nenhuma data encontrada na primeira coluna de '%s'. Primeiros valores: %s",
      Portfolio_name, paste(head(col1, 5), collapse = " | ")
    ))
  }

  is_valid_pair <- vapply(date_rows, function(r) {
    if (r >= nrow(raw_df)) return(FALSE)
    next_val <- suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(raw_df[r + 1, 1])))))
    !is.na(next_val)
  }, FUN.VALUE = logical(1))

  valid_pairs <- date_rows[is_valid_pair]
  n_win <- length(valid_pairs)

  if (n_win == 0) {
    stop(sprintf("Datas encontradas em '%s', mas nenhuma linha seguinte numérica foi identificada.", Portfolio_name))
  }

  if (length(ret_vec) != n_win || length(vol_vec) != n_win || length(bench_vol_vec) != n_win) {
    stop(sprintf(
      "Divergência em '%s': data.frame possui %d janelas, mas ret_vec (%d), vol_vec (%d) e bench_vol_vec (%d) devem ter tamanho %d.",
      Portfolio_name, n_win, length(ret_vec), length(vol_vec), length(bench_vol_vec), n_win
    ))
  }

  win_list <- lapply(seq_len(n_win), function(idx) {
    r_tick <- valid_pairs[idx]
    r_weig <- r_tick + 1

    init_date  <- trimws(as.character(raw_df[r_tick, 1]))
    final_date <- trimws(as.character(raw_df[r_tick, 2]))
    days_count <- as.numeric(gsub(",", ".", trimws(as.character(raw_df[r_weig, 1]))))

    tickers_raw <- trimws(as.character(unlist(raw_df[r_tick, 3:ncol(raw_df)])))
    weights_str <- gsub(",", ".", trimws(as.character(unlist(raw_df[r_weig, 3:ncol(raw_df)]))))
    weights_raw <- suppressWarnings(as.numeric(weights_str))

    valid <- !is.na(tickers_raw) & tickers_raw != "" & !is.na(weights_raw)
    tickers <- tickers_raw[valid]
    weights <- weights_raw[valid]

    active <- weights > 1e-8
    weights_norm <- weights[active] / sum(weights[active])

    n_act <- length(weights_norm)
    hhi_t <- sum(weights_norm^2)

    data.frame(
      Initial_Date = init_date,
      Final_Date   = final_date,
      Days         = days_count,
      N_Listed     = length(tickers),
      N_Active     = n_act,
      HHI          = hhi_t,
      N_eff        = 1 / hhi_t,
      Max_Weight   = max(weights_norm),
      stringsAsFactors = FALSE
    )
  })

  df_win <- do.call(rbind, win_list)

  # Ordena cronologicamente (mais antiga -> mais recente) para alinhar com ret_vec e vol_vec
  df_win <- df_win[order(as.Date(df_win$Initial_Date, tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d"))), ]
  df_win$Window        <- seq_len(n_win)
  df_win$Ret_Window    <- ret_vec
  df_win$Vol_Ann       <- vol_vec
  df_win$Bench_Vol_Ann <- bench_vol_vec
  df_win$RRR_Window    <- vol_vec / bench_vol_vec
  rownames(df_win) <- NULL

  mean_N       <- mean(df_win$N_Active)
  min_N        <- min(df_win$N_Active)
  max_N        <- max(df_win$N_Active)
  mean_hhi     <- mean(df_win$HHI)
  mean_neff    <- mean(df_win$N_eff)
  mean_max_w   <- mean(df_win$Max_Weight)
  pct_conc_win <- mean(df_win$HHI > hhi_cut) * 100
  conc_label   <- ifelse(mean_hhi > hhi_cut, "Concentrated", "Unconcentrated")

  mean_vol   <- mean(vol_vec, na.rm = TRUE)
  mean_bench <- mean(bench_vol_vec, na.rm = TRUE)
  rrr        <- mean_vol / mean_bench

  div_label <- if (is_benchmark) {
    "Benchmark"
  } else {
    ifelse(rrr <= rrr_cut, "Diversified", "Undiversified")
  }

  geom_ann_ret <- prod(1 + ret_vec)^(periods_per_year / n_win) - 1
  sharpe_geom  <- geom_ann_ret / mean_vol

  classification <- if (is_benchmark) {
    sprintf("Market Benchmark (%d)", fixed_n)
  } else {
    paste(conc_label, "&", div_label)
  }

  summary_row <- data.frame(
    Portfolio      = Portfolio_name,
    Rebalances_T   = n_win,
    Assets_Min_Max = ifelse(min_N == max_N, sprintf("%d", min_N), sprintf("%d–%d", min_N, max_N)),
    Mean_N         = round(mean_N, 1),
    Mean_HHI       = sprintf("%.3f (%s)", mean_hhi, ifelse(mean_hhi > hhi_cut, "Above", "Below")),
    Mean_Neff      = round(mean_neff, 2),
    Mean_Max_W     = sprintf("%.1f%%", mean_max_w * 100),
    Conc_Win_Pct   = sprintf("%.0f%%", pct_conc_win),
    Geom_Ann_Ret   = sprintf("%.1f%%", geom_ann_ret * 100),
    Mean_Ann_Vol   = sprintf("%.1f%%", mean_vol * 100),
    RRR            = sprintf("%.2f (%s)", rrr, ifelse(is_benchmark, "Ref", ifelse(rrr <= rrr_cut, "Below", "Above"))),
    Sharpe_Geom    = round(sharpe_geom, 2),
    Classification = classification,
    stringsAsFactors = FALSE
  )

  list(summary = summary_row, by_window = df_win)
}
# ==============================================================================
# 2. CONSOLIDAÇÃO COM ATX PRIME (SEM PESOS) + TODAS AS CARTEIRAS
# ==============================================================================
if(ANNt_Prob[1]=='No'){
Concentration_Diversification <- rbind(
  analyze_portfolio_from_df(Bench_mark,    NULL,                        Comparativo_RETORNOS_Horizon_Anual[,1], Comparativo_Volatility_Horizon_Anual[,1],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut, is_benchmark = TRUE)$summary,
  analyze_portfolio_from_df("Markowitz",   Weights_MKW_Horizon,         Comparativo_RETORNOS_Horizon_Anual[,2], Comparativo_Volatility_Horizon_Anual[,2],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("Sharpe",      Weights_Sharpe_Horizon,      Comparativo_RETORNOS_Horizon_Anual[,3], Comparativo_Volatility_Horizon_Anual[,3],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("MF_EQ",       Weights_MF_EQ_Horizon,       Comparativo_RETORNOS_Horizon_Anual[,4], Comparativo_Volatility_Horizon_Anual[,4],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("MF_MKW",      Weights_MF_MKW_Horizon,      Comparativo_RETORNOS_Horizon_Anual[,5], Comparativo_Volatility_Horizon_Anual[,5],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("MF_Sharpe",   Weights_MF_Sharpe_Horizon,   Comparativo_RETORNOS_Horizon_Anual[,6], Comparativo_Volatility_Horizon_Anual[,6],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("ANNt_EQ",     Weights_ANNt_EQ_Horizon,     Comparativo_RETORNOS_Horizon_Anual[,7], Comparativo_Volatility_Horizon_Anual[,7],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("ANNt_MKW",    Weights_ANNt_MKW_Horizon,    Comparativo_RETORNOS_Horizon_Anual[,8], Comparativo_Volatility_Horizon_Anual[,8],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
  analyze_portfolio_from_df("ANNt_Sharpe", Weights_ANNt_Sharpe_Horizon, Comparativo_RETORNOS_Horizon_Anual[,9], Comparativo_Volatility_Horizon_Anual[,9],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary

)
}
if(ANNt_Prob[1]=='Yes'){
  Concentration_Diversification <- rbind(
    analyze_portfolio_from_df(Bench_mark,   NULL,                         Comparativo_RETORNOS_Horizon_Anual[,1], Comparativo_Volatility_Horizon_Anual[,1],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut, is_benchmark = TRUE)$summary,
    analyze_portfolio_from_df("Markowitz",   Weights_MKW_Horizon,         Comparativo_RETORNOS_Horizon_Anual[,2], Comparativo_Volatility_Horizon_Anual[,2],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("Sharpe",      Weights_Sharpe_Horizon,      Comparativo_RETORNOS_Horizon_Anual[,3], Comparativo_Volatility_Horizon_Anual[,3],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("MF_EQ",       Weights_MF_EQ_Horizon,       Comparativo_RETORNOS_Horizon_Anual[,4], Comparativo_Volatility_Horizon_Anual[,4],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("MF_MKW",      Weights_MF_MKW_Horizon,      Comparativo_RETORNOS_Horizon_Anual[,5], Comparativo_Volatility_Horizon_Anual[,5],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("MF_Sharpe",   Weights_MF_Sharpe_Horizon,   Comparativo_RETORNOS_Horizon_Anual[,6], Comparativo_Volatility_Horizon_Anual[,6],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("ANNt_EQ",     Weights_ANNt_EQ_Horizon,     Comparativo_RETORNOS_Horizon_Anual[,7], Comparativo_Volatility_Horizon_Anual[,7],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("ANNt_MKW",    Weights_ANNt_MKW_Horizon,    Comparativo_RETORNOS_Horizon_Anual[,8], Comparativo_Volatility_Horizon_Anual[,8],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("ANNt_Sharpe", Weights_ANNt_Sharpe_Horizon, Comparativo_RETORNOS_Horizon_Anual[,9], Comparativo_Volatility_Horizon_Anual[,9],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("ANNt_MAX",    Weights_ANNt_MAX_Horizon,    Comparativo_RETORNOS_Horizon_Anual[,10], Comparativo_Volatility_Horizon_Anual[,10],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary,
    analyze_portfolio_from_df("ANNt_PROB",   Weights_ANNt_PROB_Horizon,   Comparativo_RETORNOS_Horizon_Anual[,11], Comparativo_Volatility_Horizon_Anual[,11],Comparativo_Volatility_Horizon_Anual[,1], fixed_n=Fixed_N, hhi_cut=HHI_Cut, rrr_cut = RRR_Cut)$summary
  )
}

print(Concentration_Diversification, row.names = FALSE)



colnames(Concentration_Diversification) <- c(
  "Portfolio",
  "Rebalances (T)",
  "Assets (Min-Max)",
  "Mean N",
  "Mean HHI (Cut: 0.15)",
  "Mean N_eff",
  "Mean Max Weight",
  "% Conc. Windows",
  "Geom. Ann. Ret.",
  "Mean Ann. Vol.",
  "RRR (Cut: 1.22)",
  "Geom. Sharpe",
  "Resulting Classification"
)
View(Concentration_Diversification)
save(Concentration_Diversification, file='~/Concentration_Diversification.rda')
write_xlsx(Concentration_Diversification, "~/Concentration_Diversification.xlsx")
print(Concentration_Diversification, row.names = FALSE)

# Para gerar saída pronta para artigo em LaTeX ou Markdown:
#if (requireNamespace("knitr", quietly = TRUE)) {
#  cat("\n--- Markdown Table ---\n")
#  print(knitr::kable(Concentration_Diversification, format = "markdown", align = "lcccccccc"))
#}

}
