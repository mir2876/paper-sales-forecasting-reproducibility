# ------------------------------------------------------------------------------
# 0. PENGATURAN DIREKTORI & PEMUATAN PACKAGE
# ------------------------------------------------------------------------------
setwd("D:/Dosen/Riset/Luaran/Cauchy Paper sales/Revisi 2")

required_pkgs <- c(
  "readxl", "dplyr", "tidyr", "lubridate", "forecast", "tsintermittent",
  "PMCMRplus", "ggplot2", "ggrepel", "scales", "writexl", "openxlsx"
)
for (pkg in required_pkgs) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# ------------------------------------------------------------------------------
# 1. IMPOR DATA, AGREGASI MINGGUAN, & SCREENING SKU
# ------------------------------------------------------------------------------
data_penjualan <- read_excel("Data penjualan kertas Fix.xlsx")
data_penjualan$Tanggal <- as.Date(data_penjualan$Tanggal)

data_penjualan <- data_penjualan %>%
  mutate(
    Tahun    = year(Tanggal),
    Minggu   = isoweek(Tanggal),
    YearWeek = paste0(Tahun, "-W", sprintf("%02d", Minggu))
  )

weekly_sales <- data_penjualan %>%
  group_by(YearWeek, `Jenis Produk`) %>%
  summarise(
    Demand  = sum(Total, na.rm = TRUE),
    .groups = "drop"
  )

weekly_wide <- weekly_sales %>%
  pivot_wider(
    names_from  = `Jenis Produk`,
    values_from = Demand,
    values_fill = 0
  )

sales_data <- weekly_wide[, -1]

screening <- data.frame(
  SKU             = names(sales_data),
  Total_Demand    = sapply(sales_data, sum),
  NonZero_Periods = sapply(sales_data, function(x) sum(x > 0)),
  Zero_Periods    = sapply(sales_data, function(x) sum(x == 0))
)
screening$Percent_Zero <- round(
  100 * screening$Zero_Periods / (screening$Zero_Periods + screening$NonZero_Periods), 2
)

sku_layak    <- screening$SKU[screening$NonZero_Periods >= 5]
weekly_layak <- as.data.frame(weekly_wide[, c("YearWeek", sku_layak)])

write_xlsx(weekly_layak, "Data_Kertas_Lolos_Screening.xlsx")

# ------------------------------------------------------------------------------
# 2. KLASIFIKASI POLA PERMINTAAN ADI - CV^2 (DATA LATIH MINGGU 1-50)
# ------------------------------------------------------------------------------
initial   <- 50
h         <- 4
n_total   <- nrow(weekly_layak)
n_origins <- n_total - initial - h + 1 # 10 Rolling Origins

sales_train <- weekly_layak[1:initial, -1, drop = FALSE]

ADI <- sapply(sales_train, function(x) {
  x[is.na(x)] <- 0
  n_nonzero <- sum(x > 0)
  if (n_nonzero == 0) return(NA)
  return(length(x) / n_nonzero)
})

CV2 <- sapply(sales_train, function(x) {
  demand <- x[x > 0]
  if (length(demand) < 2) return(NA)
  return((sd(demand) / mean(demand))^2)
})

# Gunakan ambang batas konsisten dengan teks naskah (< 1.32 dan < 0.49)
kategori <- ifelse(
  ADI < 1.32 & CV2 < 0.49, "Smooth",
  ifelse(
    ADI < 1.32 & CV2 >= 0.49, "Erratic",
    ifelse(
      ADI >= 1.32 & CV2 < 0.49, "Intermittent",
      "Lumpy"
    )
  )
)

karakteristik <- data.frame(
  SKU_ID           = seq_len(ncol(sales_train)),
  SKU              = names(sales_train),
  ADI              = round(ADI, 3),
  CV2              = round(CV2, 3),
  kategori         = kategori,
  stringsAsFactors = FALSE
)

# Cek distribusi kategori (harus 0 Smooth, 1 Erratic, 16 Intermittent, 6 Lumpy)
print(table(karakteristik$kategori))
write.csv(karakteristik, "Tabel_Indeks_SKU_Figure1.csv", row.names = FALSE)

stat_deskriptif <- karakteristik %>%
  group_by(kategori) %>%
  summarise(
    Jumlah_SKU = n(),
    Mean_ADI   = round(mean(ADI, na.rm = TRUE), 2),
    Median_ADI = round(median(ADI, na.rm = TRUE), 2),
    Mean_CV2   = round(mean(CV2, na.rm = TRUE), 2),
    Median_CV2 = round(median(CV2, na.rm = TRUE), 2),
    .groups    = "drop"
  )

write_xlsx(karakteristik, "Hasil_Klasifikasi_ADI_CV2_Train50.xlsx")
write_xlsx(stat_deskriptif, "Statistik_Deskriptif_Kategori_Train50.xlsx")

# ------------------------------------------------------------------------------
# 3. VISUALISASI GRAFIK (FIGURE 1 & FIGURE 2)
# ------------------------------------------------------------------------------

# --- FIGURE 1: Scatter Plot ADI vs CV^2 ---
pdf("Figure1_ADI_CV2.pdf", width = 8, height = 6)
par(mar = c(5, 5, 4, 2))

warna_map  <- c("Smooth" = "#2ecc71", "Erratic" = "#e67e22", "Intermittent" = "#3498db", "Lumpy" = "#e74c3c")
simbol_map <- c("Smooth" = 18, "Erratic" = 15, "Intermittent" = 16, "Lumpy" = 17)

plot(
  karakteristik$ADI, karakteristik$CV2,
  col  = warna_map[karakteristik$kategori],
  pch  = simbol_map[karakteristik$kategori],
  cex  = 1.3,
  xlim = c(0.8, max(karakteristik$ADI) * 1.08),
  ylim = c(0, max(karakteristik$CV2) * 1.12),
  xlab = "Average Demand Interval (ADI)",
  ylab = expression("Squared Coefficient of Variation ("*CV^2*")"),
  main = "ADI-CV² Demand Classification of Paper SKUs",
  las  = 1
)
grid(col = "gray88", lty = "dotted")

# Garis ambang batas Syntetos-Boylan
abline(v = 1.32, lty = 2, col = "gray35", lwd = 1.5)
abline(h = 0.49, lty = 2, col = "gray35", lwd = 1.5)

# Label nomor ID SKU (1-23) dengan variasi posisi agar tidak saling bertumpuk
pos_variasi <- rep(c(3, 1, 4, 2), length.out = nrow(karakteristik))
text(
  karakteristik$ADI, karakteristik$CV2,
  labels = karakteristik$SKU_ID,
  pos    = pos_variasi,
  cex    = 0.75,
  col    = "gray15"
)

# Label kuadran
text(1.05, 0.05, "Smooth", font = 2, col = "#2ecc71", cex = 0.9)
text(1.05, max(karakteristik$CV2) * 1.05, "Erratic", font = 2, col = "#e67e22", cex = 0.9)
text(max(karakteristik$ADI) * 0.85, 0.05, "Intermittent", font = 2, col = "#3498db", cex = 0.9)
text(max(karakteristik$ADI) * 0.85, max(karakteristik$CV2) * 1.05, "Lumpy", font = 2, col = "#e74c3c", cex = 0.9)

# Legenda warna dan simbol beserta jumlah SKU per kategori
legend(
  "topright",
  legend = c("Smooth (0)", "Erratic (1)", "Intermittent (16)", "Lumpy (6)"),
  col    = warna_map,
  pch    = simbol_map,
  pt.cex = 1.2,
  title  = "Demand Category",
  bg     = "white"
)
dev.off()

# --- FIGURE 2: Time Series 50 Observasi Pertama Dupleks310 ---
n_train    <- 50
minggu_idx <- 1:n_train
sales_val  <- weekly_layak$Dupleks310[1:n_train]
yw_labels  <- weekly_layak$YearWeek[1:n_train]

pdf("Figure2_Dupleks310.pdf", width = 8.5, height = 4.5)
par(mar = c(5.5, 6.5, 4, 2))

plot(
  minggu_idx, sales_val,
  type = "o",
  pch  = 16,
  col  = "#2b5c8f",
  lwd  = 1.8,
  xaxt = "n",
  yaxt = "n",
  xlab = "",
  ylab = "",
  main = "Weekly Sales Trajectory of Dupleks310 (Weeks 1–50)"
)
grid(col = "gray88", lty = "dotted")

# Sumbu X: Indeks minggu (W1, W5, W10, dst.) + label YearWeek asli
break_idx <- c(1, seq(5, n_train, by = 5))
axis(
  1,
  at       = break_idx,
  labels   = paste0("W", break_idx, "\n(", yw_labels[break_idx], ")"),
  cex.axis = 0.75,
  padj     = 0.4
)
mtext("Time (Week Index and Calendar Week)", side = 1, line = 3.8)

# Sumbu Y: Pemisah ribuan & satuan IDR / Rp
y_ticks <- pretty(sales_val)
axis(2, at = y_ticks, labels = format(y_ticks, big.mark = ",", scientific = FALSE), las = 1, cex.axis = 0.85)
mtext("Weekly Sales Value (IDR / Rp)", side = 2, line = 5)

dev.off()

# ------------------------------------------------------------------------------
# 4. SIMULASI 10 ROLLING ORIGINS (MENGGUNAKAN $frc.out PADA crost)
# ------------------------------------------------------------------------------
raw_results   <- list()
diag_croston  <- list()
wb_detail     <- createWorkbook()
table_counter <- 2
idx           <- 1
d_idx         <- 1

for (sku in sku_layak) {
  y <- weekly_layak[[sku]]
  
  res_list_sku <- list(
    ARIMA   = data.frame(Origin = 1:n_origins, Model = character(n_origins), MAE = numeric(n_origins), MASE = numeric(n_origins), MSE = numeric(n_origins), RMSE = numeric(n_origins), ME = numeric(n_origins)),
    ETS     = data.frame(Origin = 1:n_origins, Model = character(n_origins), MAE = numeric(n_origins), MASE = numeric(n_origins), MSE = numeric(n_origins), RMSE = numeric(n_origins), ME = numeric(n_origins)),
    Croston = data.frame(Origin = 1:n_origins, Model = character(n_origins), MAE = numeric(n_origins), MASE = numeric(n_origins), MSE = numeric(n_origins), RMSE = numeric(n_origins), ME = numeric(n_origins)),
    SBA     = data.frame(Origin = 1:n_origins, Model = character(n_origins), MAE = numeric(n_origins), MASE = numeric(n_origins), MSE = numeric(n_origins), RMSE = numeric(n_origins), ME = numeric(n_origins))
  )
  
  for (origin in 1:n_origins) {
    train_end <- initial + origin - 1
    train     <- y[1:train_end]
    test      <- y[(train_end + 1):(train_end + h)]
    
    scale_in_sample <- mean(abs(diff(train)))
    if (is.na(scale_in_sample) || scale_in_sample == 0) scale_in_sample <- 1e-6
    
    # --- 1. ARIMA ---
    fit_arima <- tryCatch(auto.arima(train, stepwise = TRUE, approximation = FALSE), error = function(e) NULL)
    if (!is.null(fit_arima)) {
      fc_arima   <- as.numeric(forecast(fit_arima, h = h)$mean)
      ord        <- arimaorder(fit_arima)
      spec_arima <- paste0("ARIMA(", ord[1], ",", ord[2], ",", ord[3], ")")
    } else {
      fc_arima   <- rep(mean(train), h)
      spec_arima <- "ARIMA(0,0,0)"
    }
    err_arima <- test - fc_arima
    m_arima   <- c(MAE = mean(abs(err_arima)), MASE = mean(abs(err_arima)) / scale_in_sample, MSE = mean(err_arima^2), RMSE = sqrt(mean(err_arima^2)), ME = mean(err_arima))
    
    # --- 2. ETS ---
    fit_ets <- tryCatch(ets(train), error = function(e) NULL)
    if (!is.null(fit_ets)) {
      fc_ets   <- as.numeric(forecast(fit_ets, h = h)$mean)
      spec_ets <- fit_ets$method
    } else {
      fc_ets   <- rep(mean(train), h)
      spec_ets <- "ETS(A,N,N)"
    }
    err_ets <- test - fc_ets
    m_ets   <- c(MAE = mean(abs(err_ets)), MASE = mean(abs(err_ets)) / scale_in_sample, MSE = mean(err_ets^2), RMSE = sqrt(mean(err_ets^2)), ME = mean(err_ets))
    
    # --- 3. Croston (ambil $frc.out dan $weights) ---
    fit_croston <- tryCatch(crost(train, h = h, type = "croston", outplot = FALSE), error = function(e) NULL)
    if (!is.null(fit_croston) && !is.null(fit_croston$frc.out)) {
      fc_croston <- as.numeric(fit_croston$frc.out)
      w_crost    <- as.numeric(fit_croston$weights)
    } else {
      fc_croston <- rep(mean(train), h)
      w_crost    <- c(NA, NA)
    }
    err_croston <- test - fc_croston
    m_croston   <- c(MAE = mean(abs(err_croston)), MASE = mean(abs(err_croston)) / scale_in_sample, MSE = mean(err_croston^2), RMSE = sqrt(mean(err_croston^2)), ME = mean(err_croston))
    
    # --- 4. SBA (ambil $frc.out dan $weights) ---
    fit_sba <- tryCatch(crost(train, h = h, type = "sba", outplot = FALSE), error = function(e) NULL)
    if (!is.null(fit_sba) && !is.null(fit_sba$frc.out)) {
      fc_sba <- as.numeric(fit_sba$frc.out)
      w_sba  <- as.numeric(fit_sba$weights)
    } else {
      fc_sba <- rep(mean(train), h)
      w_sba  <- c(NA, NA)
    }
    err_sba <- test - fc_sba
    m_sba   <- c(MAE = mean(abs(err_sba)), MASE = mean(abs(err_sba)) / scale_in_sample, MSE = mean(err_sba^2), RMSE = sqrt(mean(err_sba^2)), ME = mean(err_sba))
    
    # Simpan parameter alpha dan selisih ramalan Croston vs SBA
    diag_croston[[d_idx]] <- data.frame(
      SKU              = sku,
      Origin           = origin,
      Alpha_Size_Crost = w_crost[1],
      Alpha_Int_Crost  = w_crost[2],
      Alpha_Size_SBA   = w_sba[1],
      Alpha_Int_SBA    = w_sba[2],
      Max_Diff_Fc      = max(abs(fc_croston - fc_sba))
    )
    d_idx <- d_idx + 1
    
    model_names <- c("ARIMA", "ETS", "Croston", "SBA")
    specs       <- c(spec_arima, spec_ets, "Croston", "SBA")
    metrics_mat <- rbind(m_arima, m_ets, m_croston, m_sba)
    
    for (k in seq_along(model_names)) {
      m_nm <- model_names[k]
      raw_results[[idx]] <- data.frame(
        SKU          = sku,
        Origin       = origin,
        Model_Family = m_nm,
        Spec         = specs[k],
        MAE          = metrics_mat[k, "MAE"],
        MASE         = metrics_mat[k, "MASE"],
        MSE          = metrics_mat[k, "MSE"],
        RMSE         = metrics_mat[k, "RMSE"],
        ME           = metrics_mat[k, "ME"]
      )
      idx <- idx + 1
      
      res_list_sku[[m_nm]][origin, ] <- list(
        origin, specs[k],
        metrics_mat[k, "MAE"], metrics_mat[k, "MASE"],
        metrics_mat[k, "MSE"], metrics_mat[k, "RMSE"],
        metrics_mat[k, "ME"]
      )
    }
  }
  
  sheet_name <- substr(sku, 1, 31)
  addWorksheet(wb_detail, sheet_name)
  start_row <- 1
  
  for (m_name in names(res_list_sku)) {
    df_model <- res_list_sku[[m_name]]
    model_col_name <- paste(m_name, "Model")
    colnames(df_model) <- c("Origin", model_col_name, "MAE", "MASE", "MSE", "RMSE", "ME")
    
    caption_title <- paste0("Table ", table_counter, ": ", m_name, " Model of Ten Origins from ", sku)
    writeData(wb_detail, sheet = sheet_name, x = caption_title, startRow = start_row, startCol = 1)
    writeData(wb_detail, sheet = sheet_name, x = df_model, startRow = start_row + 1, startCol = 1)
    start_row <- start_row + nrow(df_model) + 4
    table_counter <- table_counter + 1
  }
}

df_all  <- bind_rows(raw_results)
df_diag <- bind_rows(diag_croston)

cat("\n=== CEK 6 BARIS PERTAMA DIAGNOSTIK CROSTON & SBA ===\n")
print(head(df_diag))

saveWorkbook(wb_detail, "Tabel_Evaluasi_Per_SKU_Model.xlsx", overwrite = TRUE)

# ------------------------------------------------------------------------------
# 5. PEMBENTUKAN TABEL RINGKASAN 23 SKU (MAE, MASE, MSE, RMSE, ME)
# ------------------------------------------------------------------------------
metrik_list <- c("MAE", "MASE", "MSE", "RMSE", "ME")
digits_map  <- c(MAE = 3, MASE = 6, MSE = 2, RMSE = 3, ME = 2)
tabel_ringkasan_list <- list()

for (m in metrik_list) {
  d_round <- digits_map[[m]]
  
  summary_wide <- df_all %>%
    group_by(SKU, Model_Family) %>%
    summarise(Val = round(mean(.data[[m]]), d_round), .groups = "drop") %>%
    pivot_wider(names_from = Model_Family, values_from = Val) %>%
    select(SKU, ARIMA, ETS, Croston, SBA)
  
  colnames(summary_wide)[2:5] <- paste0("mean ", m, " ", c("ARIMA", "ETS", "Croston", "SBA"))
  
  winning_model <- df_all %>%
    group_by(SKU, Model_Family) %>%
    summarise(Val = mean(.data[[m]]), .groups = "drop") %>%
    mutate(Score = if (m == "ME") abs(Val) else Val) %>%
    group_by(SKU) %>%
    slice_min(order_by = Score, n = 1, with_ties = FALSE) %>%
    select(SKU, `model terbaik` = Model_Family)
  
  tabel_ringkasan_list[[m]] <- karakteristik %>%
    select(SKU, kategori) %>%
    left_join(summary_wide, by = "SKU") %>%
    left_join(winning_model, by = "SKU")
}

tabel_1_mae  <- tabel_ringkasan_list[["MAE"]]
tabel_2_mase <- tabel_ringkasan_list[["MASE"]]
tabel_3_mse  <- tabel_ringkasan_list[["MSE"]]
tabel_4_rmse <- tabel_ringkasan_list[["RMSE"]]
tabel_5_me   <- tabel_ringkasan_list[["ME"]]

perbandingan_23_sku <- karakteristik %>%
  select(SKU, kategori) %>%
  left_join(tabel_1_mae  %>% select(SKU, Best_MAE  = `model terbaik`), by = "SKU") %>%
  left_join(tabel_2_mase %>% select(SKU, Best_MASE = `model terbaik`), by = "SKU") %>%
  left_join(tabel_3_mse  %>% select(SKU, Best_MSE  = `model terbaik`), by = "SKU") %>%
  left_join(tabel_4_rmse %>% select(SKU, Best_RMSE = `model terbaik`), by = "SKU") %>%
  left_join(tabel_5_me   %>% select(SKU, Best_ME   = `model terbaik`), by = "SKU") %>%
  left_join(tabel_1_mae  %>% select(-kategori, -`model terbaik`), by = "SKU") %>%
  left_join(tabel_4_rmse %>% select(-kategori, -`model terbaik`), by = "SKU") %>%
  left_join(tabel_5_me   %>% select(-kategori, -`model terbaik`), by = "SKU")

ringkasan_bias_me <- df_all %>%
  left_join(karakteristik %>% select(SKU, kategori), by = "SKU") %>%
  group_by(kategori, Model_Family) %>%
  summarise(Mean_ME = round(mean(ME), 2), .groups = "drop") %>%
  pivot_wider(names_from = Model_Family, values_from = Mean_ME) %>%
  select(kategori, ARIMA, ETS, Croston, SBA)

bias_overall_row <- df_all %>%
  group_by(Model_Family) %>%
  summarise(Mean_ME = round(mean(ME), 2), .groups = "drop") %>%
  pivot_wider(names_from = Model_Family, values_from = Mean_ME) %>%
  mutate(kategori = "Overall (23 SKU)", .before = ARIMA)

tabel_ringkasan_bias_me <- bind_rows(bias_overall_row, ringkasan_bias_me)

# ------------------------------------------------------------------------------
# 6. UJI FRIEDMAN, KENDALL'S W, & POST-HOC NEMENYI (MAE, MASE, MSE, RMSE, |ME|)
# ------------------------------------------------------------------------------
friedman_summary_list <- list()
nemenyi_pval_list     <- list()

for (m in metrik_list) {
  tabel_input  <- tabel_ringkasan_list[[m]]
  prefix_kolom <- paste0("mean ", m, " ")
  
  mat_data <- tabel_input %>%
    select(starts_with(prefix_kolom)) %>%
    as.matrix()
  colnames(mat_data) <- c("ARIMA", "ETS", "Croston", "SBA")
  
  if (m == "ME") mat_data <- abs(mat_data)
  
  df_long <- as.data.frame(mat_data) %>%
    mutate(SKU = factor(tabel_input$SKU)) %>%
    pivot_longer(
      cols      = c("ARIMA", "ETS", "Croston", "SBA"),
      names_to  = "Model",
      values_to = "Nilai_Error"
    ) %>%
    mutate(Model = factor(Model, levels = c("ARIMA", "ETS", "Croston", "SBA"))) %>%
    as.data.frame()
  
  N <- nrow(mat_data)
  k <- ncol(mat_data)
  
  ranks      <- t(apply(mat_data, 1, rank))
  mean_ranks <- round(colMeans(ranks), 4)
  
  friedman_res <- friedman.test(mat_data)
  chi_sq       <- as.numeric(friedman_res$statistic)
  df_val       <- as.numeric(friedman_res$parameter)
  p_val        <- friedman_res$p.value
  kendall_w    <- round(chi_sq / (N * (k - 1)), 4)
  
  nemenyi_res <- frdAllPairsNemenyiTest(Nilai_Error ~ Model | SKU, data = df_long)
  p_mat       <- nemenyi_res$p.value
  
  friedman_summary_list[[m]] <- data.frame(
    Metrik            = if (m == "ME") "Abs_ME (Bias)" else m,
    Mean_Rank_ARIMA   = mean_ranks["ARIMA"],
    Mean_Rank_ETS     = mean_ranks["ETS"],
    Mean_Rank_Croston = mean_ranks["Croston"],
    Mean_Rank_SBA     = mean_ranks["SBA"],
    Friedman_ChiSq    = round(chi_sq, 4),
    Friedman_df       = df_val,
    Friedman_p_value  = round(p_val, 5),
    Kendall_W         = kendall_w
  )
  
  df_nemenyi <- as.data.frame(matrix(round(as.numeric(p_mat), 4),
                                     nrow = nrow(p_mat),
                                     ncol = ncol(p_mat)))
  colnames(df_nemenyi)   <- colnames(p_mat)
  df_nemenyi$Model       <- rownames(p_mat)
  nemenyi_pval_list[[m]] <- df_nemenyi[, c("Model", colnames(p_mat))]
}

# ------------------------------------------------------------------------------
# 7. TABEL PERANKINGAN MODEL PER SKU & MEAN RANK (MAE, MASE, MSE, RMSE, ME)
# ------------------------------------------------------------------------------
sheets_perankingan <- list()

for (m in metrik_list) {
  tabel_input  <- tabel_ringkasan_list[[m]]
  cols_model   <- c("ARIMA", "ETS", "Croston", "SBA")
  prefix_kolom <- paste0("mean ", m, " ")
  cols_target  <- paste0(prefix_kolom, cols_model)
  
  mat_error <- tabel_input %>%
    select(all_of(cols_target)) %>%
    as.matrix()
  
  if (m == "ME") mat_error <- abs(mat_error)
  
  mat_rank <- t(apply(mat_error, 1, rank))
  colnames(mat_rank) <- paste0("Rank_", cols_model)
  
  tabel_rank_per_sku <- cbind(
    tabel_input %>% select(SKU, kategori),
    as.data.frame(mat_rank)
  )
  
  mean_rank_overall <- colMeans(mat_rank)
  df_mean_overall <- data.frame(
    Metrik   = m,
    Kategori = "Overall (23 SKU)",
    ARIMA    = round(mean_rank_overall["Rank_ARIMA"], 4),
    ETS      = round(mean_rank_overall["Rank_ETS"], 4),
    Croston  = round(mean_rank_overall["Rank_Croston"], 4),
    SBA      = round(mean_rank_overall["Rank_SBA"], 4)
  )
  
  df_mean_by_kat <- tabel_rank_per_sku %>%
    group_by(kategori) %>%
    summarise(
      ARIMA   = round(mean(Rank_ARIMA), 4),
      ETS     = round(mean(Rank_ETS), 4),
      Croston = round(mean(Rank_Croston), 4),
      SBA     = round(mean(Rank_SBA), 4),
      .groups = "drop"
    ) %>%
    rename(Kategori = kategori) %>%
    mutate(Metrik = m, .before = Kategori)
  
  sheets_perankingan[[paste0("Rank_Per_SKU_", m)]]          <- tabel_rank_per_sku
  sheets_perankingan[[paste0("Mean_Rank_", m, "_Summary")]] <- bind_rows(df_mean_overall, df_mean_by_kat)
}

write_xlsx(sheets_perankingan, "Tabel_Perankingan_Per_SKU_Lengkap.xlsx")

# ------------------------------------------------------------------------------
# 8. TABEL KONTINGENSI INTEGER & UJI EKSAK FISHER STANDAR (N = 23 SKU)
# ------------------------------------------------------------------------------
kontingensi_list <- list()
fisher_list      <- list()

for (m in metrik_list) {
  tabel_input  <- tabel_ringkasan_list[[m]]
  cols_model   <- c("ARIMA", "ETS", "Croston", "SBA")
  prefix_kolom <- paste0("mean ", m, " ")
  cols_target  <- paste0(prefix_kolom, cols_model)
  
  df_error <- tabel_input %>%
    select(SKU, kategori, all_of(cols_target))
  colnames(df_error) <- c("SKU", "kategori", cols_model)
  
  # Untuk ME, gunakan besaran bias absolut |ME| terdekat dengan nol
  if (m == "ME") {
    df_error <- df_error %>%
      mutate(across(all_of(cols_model), abs))
  }
  
  # Identifikasi model terbaik unik per SKU (bilangan bulat 1 atau 0)
  df_weights <- df_error %>%
    rowwise() %>%
    mutate(
      min_val   = min(c_across(all_of(cols_model))),
      m_ties    = sum(abs(c_across(all_of(cols_model)) - min_val) < 1e-12),
      w_ARIMA   = ifelse(abs(ARIMA   - min_val) < 1e-12, 1 / m_ties, 0),
      w_ETS     = ifelse(abs(ETS     - min_val) < 1e-12, 1 / m_ties, 0),
      w_Croston = ifelse(abs(Croston - min_val) < 1e-12, 1 / m_ties, 0),
      w_SBA     = ifelse(abs(SBA     - min_val) < 1e-12, 1 / m_ties, 0)
    ) %>%
    ungroup()
  
  tabel_kontingensi <- df_weights %>%
    group_by(kategori) %>%
    summarise(
      ARIMA   = as.integer(round(sum(w_ARIMA))),
      ETS     = as.integer(round(sum(w_ETS))),
      Croston = as.integer(round(sum(w_Croston))),
      SBA     = as.integer(round(sum(w_SBA))),
      .groups = "drop"
    )
  
  semua_kategori    <- data.frame(kategori = c("Intermittent", "Lumpy", "Erratic", "Smooth"))
  tabel_4x4_lengkap <- semua_kategori %>%
    left_join(tabel_kontingensi, by = "kategori") %>%
    mutate(across(all_of(cols_model), ~ replace_na(., 0L)))
  
  tabel_4x4_dengan_total <- tabel_4x4_lengkap %>%
    rowwise() %>%
    mutate(Total_SKU = sum(c_across(all_of(cols_model)))) %>%
    ungroup()
  
  kontingensi_list[[m]] <- tabel_4x4_dengan_total
  
  mat_fisher <- as.matrix(tabel_4x4_lengkap[, cols_model])
  rownames(mat_fisher) <- tabel_4x4_lengkap$kategori
  
  # Hapus baris/kolom yang berjumlah 0 (kategori Smooth = 0)
  mat_bersih <- mat_fisher[rowSums(mat_fisher) > 0, colSums(mat_fisher) > 0, drop = FALSE]
  
  # Jalankan Uji Eksak Fisher standar (tanpa Chi-Square)
  hasil_fisher <- fisher.test(mat_bersih)
  
  fisher_list[[m]] <- data.frame(
    Metrik  = if (m == "ME") "Abs_ME" else m,
    p_value = round(hasil_fisher$p.value, 4)
  )
}

write_xlsx(
  list(
    "Kontingensi_MAE"      = kontingensi_list[["MAE"]],
    "Kontingensi_MASE"     = kontingensi_list[["MASE"]],
    "Kontingensi_MSE"      = kontingensi_list[["MSE"]],
    "Kontingensi_RMSE"     = kontingensi_list[["RMSE"]],
    "Kontingensi_ME"       = kontingensi_list[["ME"]],
    "Ringkasan_Uji_Fisher" = bind_rows(fisher_list)
  ),
  "Tabel_Kontingensi_Fisher_Standar.xlsx"
)

# ------------------------------------------------------------------------------
# 9. EKSPOR EXCEL UTAMA (Hasil_Evaluasi_Peramalan_SKU_Lengkap.xlsx)
# ------------------------------------------------------------------------------
list_of_sheets_lengkap <- list(
  "Tabel_1_MAE"                  = tabel_1_mae,
  "Tabel_2_MASE"                 = tabel_2_mase,
  "Tabel_3_MSE"                  = tabel_3_mse,
  "Tabel_4_RMSE"                 = tabel_4_rmse,
  "Tabel_5_ME"                   = tabel_5_me,
  "Perbandingan_23SKU_Semua"     = perbandingan_23_sku,
  "Ringkasan_Bias_ME_Kategori"   = tabel_ringkasan_bias_me,
  "Diagnostik_Crost_SBA"         = df_diag,
  "Kontingensi_MAE"              = kontingensi_list[["MAE"]],
  "Kontingensi_MASE"             = kontingensi_list[["MASE"]],
  "Kontingensi_MSE"              = kontingensi_list[["MSE"]],
  "Kontingensi_RMSE"             = kontingensi_list[["RMSE"]],
  "Kontingensi_ME"               = kontingensi_list[["ME"]],
  "Ringkasan_Friedman"           = bind_rows(friedman_summary_list),
  "Nemenyi_pVal_MAE"             = nemenyi_pval_list[["MAE"]],
  "Nemenyi_pVal_MASE"            = nemenyi_pval_list[["MASE"]],
  "Nemenyi_pVal_MSE"             = nemenyi_pval_list[["MSE"]],
  "Nemenyi_pVal_RMSE"            = nemenyi_pval_list[["RMSE"]],
  "Nemenyi_pVal_ME"              = nemenyi_pval_list[["ME"]]
)

write_xlsx(list_of_sheets_lengkap, "Hasil_Evaluasi_Peramalan_SKU_Lengkap.xlsx")
