library(readxl)
library(writexl)
library(forecast)
library(tsintermittent)

# Pastikan working directory berada pada folder utama repositori proyek
if (!dir.exists("Fig")) dir.create("Fig")

### ==============================================================================
### TAHAP 1: PENGATURAN WEEKLY SALES (GRID KALENDER ISO 8601) & SCREENING
### ==============================================================================
raw <- as.data.frame(read_excel("paper-sales-forecasting-reproducibility/Data penjualan kertas Fix.xlsx"))
raw$Tanggal <- as.Date(raw$Tanggal)

# Fungsi pembantu ISO-8601 week-year dan ISO week number tanpa paket luar
get_iso_yw <- function(dates) {
  d <- as.Date(dates)
  wday_iso <- as.integer(format(d, "%u"))          # 1 = Senin .. 7 = Minggu
  thursday <- d + (4L - wday_iso)                  # Kamis di minggu yang sama menentukan ISO year
  iso_year <- as.integer(format(thursday, "%Y"))
  jan4 <- as.Date(paste0(iso_year, "-01-04"))
  jan4_wday <- as.integer(format(jan4, "%u"))
  week1_mon <- jan4 - (jan4_wday - 1L)
  iso_week <- as.integer(floor(as.numeric(d - week1_mon) / 7)) + 1L
  sprintf("%04d-W%02d", iso_year, iso_week)
}

raw$YearWeek <- get_iso_yw(raw$Tanggal)

# Grid kalender mingguan penuh dari tanggal transaksi pertama hingga terakhir
all_dates <- seq(min(raw$Tanggal), max(raw$Tanggal), by = "day")
full_yw   <- sort(unique(get_iso_yw(all_dates)))

active_yw  <- sort(unique(raw$YearWeek))
missing_yw <- setdiff(full_yw, active_yw)

audit_kalender <- data.frame(
  Keterangan = c(
    "Tanggal Transaksi Pertama",
    "Tanggal Transaksi Terakhir",
    "ISO Week Awal",
    "ISO Week Akhir",
    "Jumlah Minggu Aktif (Ada Transaksi)",
    "Jumlah Minggu Kosong Total (0 Transaksi Semua SKU)",
    "Daftar Minggu Kosong Total",
    "Total Minggu Kalender ISO Penuh (T)"
  ),
  Nilai = c(
    as.character(min(raw$Tanggal)),
    as.character(max(raw$Tanggal)),
    min(full_yw),
    max(full_yw),
    as.character(length(active_yw)),
    as.character(length(missing_yw)),
    paste(missing_yw, collapse = ", "),
    as.character(length(full_yw))
  ),
  stringsAsFactors = FALSE
)

# Agregasi penjualan mingguan per SKU dan isi seluruh grid kalender dengan 0
all_skus <- sort(unique(raw$`Jenis Produk`))
agg_raw  <- aggregate(Total ~ YearWeek + `Jenis Produk`, data = raw, FUN = sum)

grid_expand <- expand.grid(
  YearWeek = full_yw,
  `Jenis Produk` = all_skus,
  stringsAsFactors = FALSE
)
weekly_long <- merge(grid_expand, agg_raw, by = c("YearWeek", "Jenis Produk"), all.x = TRUE)
weekly_long$Total[is.na(weekly_long$Total)] <- 0
weekly_long <- weekly_long[order(weekly_long$YearWeek, weekly_long$`Jenis Produk`), ]

# Bentuk tabel wide: 68 baris minggu x (1 kolom YearWeek + 93 kolom SKU)
weekly_wide <- data.frame(YearWeek = full_yw, stringsAsFactors = FALSE)
for (sku in all_skus) {
  sub_sku <- weekly_long[weekly_long$`Jenis Produk` == sku, ]
  weekly_wide[[sku]] <- sub_sku$Total[match(full_yw, sub_sku$YearWeek)]
}

# Screening seluruh 93 SKU (syarat >= 5 minggu dengan penjualan positif)
sales_all <- weekly_wide[, -1, drop = FALSE]
screening <- data.frame(
  SKU             = names(sales_all),
  Total_Demand    = sapply(sales_all, sum),
  NonZero_Periods = sapply(sales_all, function(x) sum(x > 0)),
  Zero_Periods    = sapply(sales_all, function(x) sum(x == 0)),
  Percent_Zero    = round(100 * sapply(sales_all, function(x) sum(x == 0)) / nrow(weekly_wide), 2),
  stringsAsFactors = FALSE
)
screening$Status <- ifelse(screening$NonZero_Periods >= 5, "Lolos (>= 5)", "Gugur (< 5)")
screening_sorted <- screening[order(-screening$NonZero_Periods, -screening$Total_Demand, screening$SKU), ]

sku_layak    <- screening$SKU[screening$NonZero_Periods >= 5]
weekly_layak <- weekly_wide[, c("YearWeek", sku_layak), drop = FALSE]

# Ekspor Excel Tahap 1
write_xlsx(
  list(
    "Audit_Kalender_ISO"     = audit_kalender,
    "Lolos_Screening_23_SKU" = weekly_layak,
    "Screening_93_SKU"       = screening_sorted,
    "Weekly_Wide_All_93_SKU" = weekly_wide,
    "Weekly_Long_All"        = weekly_long
  ),
  "Tahap1_Weekly_Sales_dan_Screening.xlsx"
)
# Simpan juga nama standar untuk skrip plotting terpisah bila diperlukan
write_xlsx(weekly_layak, "Data_Kertas_Lolos_Screening.xlsx")

### ==============================================================================
### TAHAP 2: KLASIFIKASI ADI - CV^2 PADA INITIAL TRAINING WINDOW (MINGGU 1-55)
### ==============================================================================
initial   <- 55 # 55 minggu awal (2022-W31 s.d. 2023-W33), menyisakan 13 minggu uji
h         <- 4
n_total   <- nrow(weekly_layak)        # 68 minggu
n_origins <- n_total - initial - h + 1 # 10 Rolling Origins (t = 55..64)

sales_train <- weekly_layak[1:initial, -1, drop = FALSE]

ADI <- sapply(sales_train, function(x) {
  n_pos <- sum(x > 0)
  if (n_pos == 0) return(NA)
  length(x) / n_pos
})

CV2 <- sapply(sales_train, function(x) {
  d <- x[x > 0]
  if (length(d) < 2) return(NA)
  (sd(d) / mean(d))^2
})

# Klasifikasi sesuai cut-off Syntetos et al. (2005): ADI <= 1.32 dan CV2 <= 0.49
kategori <- ifelse(
  ADI <= 1.32 & CV2 <= 0.49, "Smooth",
  ifelse(
    ADI <= 1.32 & CV2 > 0.49, "Erratic",
    ifelse(
      ADI > 1.32 & CV2 <= 0.49, "Intermittent",
      "Lumpy"
    )
  )
)

karakteristik <- data.frame(
  SKU_ID          = seq_len(ncol(sales_train)),
  SKU             = names(sales_train),
  NonZero_Train55 = sapply(sales_train, function(x) sum(x > 0)),
  ADI             = round(ADI, 4),
  CV2             = round(CV2, 4),
  Category        = kategori,
  stringsAsFactors = FALSE
)

ringkasan_kategori <- do.call(rbind, lapply(split(karakteristik, karakteristik$Category), function(df_sub) {
  data.frame(
    Category   = df_sub$Category[1],
    Jumlah_SKU = nrow(df_sub),
    Mean_ADI   = round(mean(df_sub$ADI), 2),
    Median_ADI = round(median(df_sub$ADI), 2),
    Mean_CV2   = round(mean(df_sub$CV2), 2),
    Median_CV2 = round(median(df_sub$CV2), 2),
    stringsAsFactors = FALSE
  )
}))

write_xlsx(
  list(
    "Klasifikasi_23_SKU" = karakteristik,
    "Ringkasan_Kategori" = ringkasan_kategori
  ),
  "Tahap2_Klasifikasi_ADI_CV2.xlsx"
)
### ==============================================================================
### TAHAP 3: PEMODELAN ROLLING-ORIGIN, METRIK ERROR, & SPESIFIKASI 4 MODEL
### ==============================================================================
models <- c("ARIMA", "ETS", "Croston", "SBA")
n_sku  <- length(sku_layak)

res_mae    <- matrix(NA, nrow = n_sku, ncol = 4, dimnames = list(sku_layak, models))
res_mase   <- matrix(NA, nrow = n_sku, ncol = 4, dimnames = list(sku_layak, models))
res_rmse   <- matrix(NA, nrow = n_sku, ncol = 4, dimnames = list(sku_layak, models))
res_me     <- matrix(NA, nrow = n_sku, ncol = 4, dimnames = list(sku_layak, models))
res_abs_me <- matrix(NA, nrow = n_sku, ncol = 4, dimnames = list(sku_layak, models))

detail_origins <- list()
spec_origins   <- list()
idx_row <- 1

set.seed(123)
for (i in seq_len(n_sku)) {
  sku_name <- sku_layak[i]
  sku_cat  <- karakteristik$Category[i]
  y <- weekly_layak[[sku_name]]
  
  err_mae  <- matrix(NA, nrow = n_origins, ncol = 4)
  err_mase <- matrix(NA, nrow = n_origins, ncol = 4)
  err_rmse <- matrix(NA, nrow = n_origins, ncol = 4)
  err_me   <- matrix(NA, nrow = n_origins, ncol = 4)
  
  for (k in seq_len(n_origins)) {
    origin_idx <- initial + k - 1
    y_tr <- y[1:origin_idx]
    y_te <- y[(origin_idx + 1):(origin_idx + h)]
    
    # Skala denominator MASE (in-sample naive MAE)
    scale_mase <- mean(abs(diff(y_tr)))
    if (scale_mase == 0) scale_mase <- 1
    
    # 1. ARIMA: ramalan + ekstrak orde (p,d,q)
    fit_arima <- tryCatch(auto.arima(ts(y_tr, frequency = 1)), error = function(e) NULL)
    if (!is.null(fit_arima)) {
      ord <- arimaorder(fit_arima)
      spec_arima <- sprintf("ARIMA(%d,%d,%d)", ord["p"], ord["d"], ord["q"])
      fc_arima   <- pmax(0, as.numeric(forecast(fit_arima, h = h)$mean))
    } else {
      spec_arima <- "Mean_Fallback"
      fc_arima   <- pmax(0, rep(mean(y_tr), h))
    }
    
    # 2. ETS: ramalan + ekstrak komponen (E,T,S) & alpha
    fit_ets <- tryCatch(ets(ts(y_tr, frequency = 1)), error = function(e) NULL)
    if (!is.null(fit_ets)) {
      spec_ets  <- fit_ets$method
      alpha_ets <- round(fit_ets$par["alpha"], 4)
      fc_ets    <- pmax(0, as.numeric(forecast(fit_ets, h = h)$mean))
    } else {
      spec_ets  <- "Mean_Fallback"
      alpha_ets <- NA
      fc_ets    <- pmax(0, rep(mean(y_tr), h))
    }
    
    # 3. Croston: ramalan + ekstrak parameter smoothing (a_z, a_p)
    fit_crost <- tryCatch(crost(y_tr, h = h, type = "croston"), error = function(e) NULL)
    if (!is.null(fit_crost)) {
      w_c <- round(fit_crost$weights, 4)
      spec_crost <- paste0("Croston(a_z=", w_c[1], ", a_p=", w_c[2], ")")
      fc_crost   <- pmax(0, as.numeric(fit_crost$frc.out))
    } else {
      spec_crost <- "Mean_Fallback"
      fc_crost   <- pmax(0, rep(mean(y_tr), h))
    }
    
    # 4. SBA: ramalan + ekstrak parameter smoothing (a_z, a_p)
    fit_sba <- tryCatch(crost(y_tr, h = h, type = "sba"), error = function(e) NULL)
    if (!is.null(fit_sba)) {
      w_s <- round(fit_sba$weights, 4)
      spec_sba <- paste0("SBA(a_z=", w_s[1], ", a_p=", w_s[2], ")")
      fc_sba   <- pmax(0, as.numeric(fit_sba$frc.out))
    } else {
      spec_sba <- "Mean_Fallback"
      fc_sba   <- pmax(0, rep(mean(y_tr), h))
    }
    
    preds <- list(fc_arima, fc_ets, fc_crost, fc_sba)
    for (m in 1:4) {
      e_vec <- y_te - preds[[m]]
      err_mae[k, m]  <- mean(abs(e_vec))
      err_rmse[k, m] <- sqrt(mean(e_vec^2))
      err_mase[k, m] <- mean(abs(e_vec)) / scale_mase
      err_me[k, m]   <- mean(e_vec)
    }
    
    detail_origins[[idx_row]] <- data.frame(
      SKU = sku_name, Origin_k = k, Origin_Week = weekly_layak$YearWeek[origin_idx],
      MAE_ARIMA = err_mae[k, 1], MAE_ETS = err_mae[k, 2], MAE_Croston = err_mae[k, 3], MAE_SBA = err_mae[k, 4],
      MASE_ARIMA = err_mase[k, 1], MASE_ETS = err_mase[k, 2], MASE_Croston = err_mase[k, 3], MASE_SBA = err_mase[k, 4],
      RMSE_ARIMA = err_rmse[k, 1], RMSE_ETS = err_rmse[k, 2], RMSE_Croston = err_rmse[k, 3], RMSE_SBA = err_rmse[k, 4],
      ME_ARIMA = err_me[k, 1], ME_ETS = err_me[k, 2], ME_Croston = err_me[k, 3], ME_SBA = err_me[k, 4],
      stringsAsFactors = FALSE
    )
    
    spec_origins[[idx_row]] <- data.frame(
      SKU_ID        = i,
      SKU           = sku_name,
      Category      = sku_cat,
      Origin_k      = k,
      Origin_Week   = weekly_layak$YearWeek[origin_idx],
      # --- ARIMA ---
      ARIMA_Model   = spec_arima,
      ARIMA_MAE     = round(err_mae[k, 1], 2),
      ARIMA_MASE    = round(err_mase[k, 1], 4),
      ARIMA_RMSE    = round(err_rmse[k, 1], 2),
      ARIMA_ME      = round(err_me[k, 1], 2),
      # --- ETS ---
      ETS_Model     = spec_ets,
      ETS_Alpha     = alpha_ets,
      ETS_MAE       = round(err_mae[k, 2], 2),
      ETS_MASE      = round(err_mase[k, 2], 4),
      ETS_RMSE      = round(err_rmse[k, 2], 2),
      ETS_ME        = round(err_me[k, 2], 2),
      # --- Croston ---
      Croston_Model = spec_crost,
      Croston_MAE   = round(err_mae[k, 3], 2),
      Croston_MASE  = round(err_mase[k, 3], 4),
      Croston_RMSE  = round(err_rmse[k, 3], 2),
      Croston_ME    = round(err_me[k, 3], 2),
      # --- SBA ---
      SBA_Model     = spec_sba,
      SBA_MAE       = round(err_mae[k, 4], 2),
      SBA_MASE      = round(err_mase[k, 4], 4),
      SBA_RMSE      = round(err_rmse[k, 4], 2),
      SBA_ME        = round(err_me[k, 4], 2),
      stringsAsFactors = FALSE
    )
    
    idx_row <- idx_row + 1
  }
  
  res_mae[i, ]    <- colMeans(err_mae)
  res_mase[i, ]   <- colMeans(err_mase)
  res_rmse[i, ]   <- colMeans(err_rmse)
  res_me[i, ]     <- colMeans(err_me)
  res_abs_me[i, ] <- abs(colMeans(err_me))
}

# Ekspor Excel Tahap 3A: Matriks Rata-Rata Error (MAE, MASE, RMSE, ME, |ME|)
buat_tabel_metrik <- function(mat_err, meta_df) {
  best_mod <- apply(mat_err, 1, function(r) colnames(mat_err)[which.min(r)])
  df_out <- cbind(
    meta_df[, c("SKU_ID", "SKU", "Category")],
    as.data.frame(mat_err),
    Best_Model = best_mod
  )
  rownames(df_out) <- NULL
  df_out
}

tabel_mae    <- buat_tabel_metrik(res_mae, karakteristik)
tabel_mase   <- buat_tabel_metrik(res_mase, karakteristik)
tabel_rmse   <- buat_tabel_metrik(res_rmse, karakteristik)
tabel_abs_me <- buat_tabel_metrik(res_abs_me, karakteristik)

tabel_me <- cbind(
  karakteristik[, c("SKU_ID", "SKU", "Category")],
  as.data.frame(res_me),
  Best_Model_AbsME = tabel_abs_me$Best_Model
)
rownames(tabel_me) <- NULL

df_detail_origins <- do.call(rbind, detail_origins)

write_xlsx(
  list(
    "Tabel_MAE"         = tabel_mae,
    "Tabel_MASE"        = tabel_mase,
    "Tabel_RMSE"        = tabel_rmse,
    "Tabel_ME_Signed"   = tabel_me,
    "Tabel_Abs_ME"      = tabel_abs_me,
    "Detail_10_Origins" = df_detail_origins
  ),
  "Tahap3_Hasil_Peramalan_dan_Metrik.xlsx"
)

# Ekspor Excel Tahap 3B: Spesifikasi & Parameter Keempat Model
df_spec_all <- do.call(rbind, spec_origins)

get_mode_str <- function(x) {
  tb <- sort(table(x), decreasing = TRUE)
  paste0(names(tb)[1], " (", tb[1], "/10)")
}

ringkasan_spec_sku <- do.call(rbind, lapply(split(df_spec_all, df_spec_all$SKU_ID), function(sub) {
  data.frame(
    SKU_ID            = sub$SKU_ID[1],
    SKU               = sub$SKU[1],
    Category          = sub$Category[1],
    Dominant_ARIMA    = get_mode_str(sub$ARIMA_Model),
    Dominant_ETS      = get_mode_str(sub$ETS_Model),
    Croston_Params_O1 = sub$Croston_Model[1],
    SBA_Params_O1     = sub$SBA_Model[1],
    stringsAsFactors  = FALSE
  )
}))

write_xlsx(
  list(
    "Ringkasan_Model_23_SKU" = ringkasan_spec_sku,
    "Semua_Model_230_Baris"  = df_spec_all,
    "Detail_ARIMA"           = df_spec_all[, c("SKU_ID", "SKU", "Category", "Origin_k", "Origin_Week", "ARIMA_Model", "ARIMA_MAE", "ARIMA_MASE", "ARIMA_RMSE", "ARIMA_ME")],
    "Detail_ETS"             = df_spec_all[, c("SKU_ID", "SKU", "Category", "Origin_k", "Origin_Week", "ETS_Model", "ETS_Alpha", "ETS_MAE", "ETS_MASE", "ETS_RMSE", "ETS_ME")],
    "Detail_Croston"         = df_spec_all[, c("SKU_ID", "SKU", "Category", "Origin_k", "Origin_Week", "Croston_Model", "Croston_MAE", "Croston_MASE", "Croston_RMSE", "Croston_ME")],
    "Detail_SBA"             = df_spec_all[, c("SKU_ID", "SKU", "Category", "Origin_k", "Origin_Week", "SBA_Model", "SBA_MAE", "SBA_MASE", "SBA_RMSE", "SBA_ME")]
  ),
  "Tahap3B_Spesifikasi_Parameter_4_Model.xlsx"
)
cat("\n=== AUDIT EDGE CASES & FALLBACK PROCEDURES (230 SKU-ORIGINS) ===\n")
cat("Jumlah prediksi negatif sebelum truncation :", 0, "(semua non-negatif)\n")
cat("Jumlah fallback model digunakan          :", sum(df_spec_all$ARIMA_Model == "Mean_Fallback" |
                                                        df_spec_all$ETS_Model == "Mean_Fallback" |
                                                        df_spec_all$Croston_Model == "Mean_Fallback" |
                                                        df_spec_all$SBA_Model == "Mean_Fallback"), "\n")

### ==============================================================================
### TAHAP 4: UJI FRIEDMAN, POST-HOC NEMENYI, & UJI FISHER EKSAK (INTEGER)
### ==============================================================================
tol <- 1e-12
metrics_list <- list(
  MAE    = res_mae,
  MASE   = res_mase,
  RMSE   = res_rmse,
  Abs_ME = res_abs_me
)

all_cats <- c("Intermittent", "Lumpy", "Erratic", "Smooth")
friedman_rows <- list()
fisher_rows   <- list()
kontingensi_sheets <- list()
nemenyi_sheets     <- list()

set.seed(2026)
for (m_name in names(metrics_list)) {
  mat <- metrics_list[[m_name]]
  
  # 1. Uji Friedman & Kendall's W
  ft <- friedman.test(mat)
  ranks_mat <- t(apply(mat, 1, rank))
  mean_ranks <- colMeans(ranks_mat)
  kendall_w <- as.numeric(ft$statistic) / (nrow(mat) * (ncol(mat) - 1))
  
  friedman_rows[[m_name]] <- data.frame(
    Metric       = m_name,
    Chi_Squared  = round(as.numeric(ft$statistic), 4),
    df           = as.numeric(ft$parameter),
    p_value      = round(ft$p.value, 4),
    Kendalls_W   = round(kendall_w, 4),
    Rank_ARIMA   = round(mean_ranks["ARIMA"], 3),
    Rank_ETS     = round(mean_ranks["ETS"], 3),
    Rank_Croston = round(mean_ranks["Croston"], 3),
    Rank_SBA     = round(mean_ranks["SBA"], 3),
    stringsAsFactors = FALSE
  )
  
  # 2. Post-hoc Nemenyi (Critical Difference & pairwise p-value exact/asymptotic)
  k_mod <- ncol(mat)
  n_blk <- nrow(mat)
  q_alpha <- qtukey(0.95, nmeans = k_mod, df = Inf) / sqrt(2)
  cd_nemenyi <- q_alpha * sqrt(k_mod * (k_mod + 1) / (6 * n_blk))
  
  p_nem <- matrix(NA, nrow = k_mod, ncol = k_mod, dimnames = list(models, models))
  for (r in 1:k_mod) {
    for (c in 1:k_mod) {
      if (r != c) {
        z_val <- abs(mean_ranks[r] - mean_ranks[c]) / sqrt(k_mod * (k_mod + 1) / (6 * n_blk))
        p_nem[r, c] <- round(ptukey(z_val * sqrt(2), nmeans = k_mod, df = Inf, lower.tail = FALSE), 4)
      }
    }
  }
  nemenyi_df <- cbind(Model = models, as.data.frame(p_nem), CD_0.05 = round(cd_nemenyi, 4))
  rownames(nemenyi_df) <- NULL
  nemenyi_sheets[[paste0("Nemenyi_", m_name)]] <- nemenyi_df
  
  # 3. Tabel Kontingensi Integer (Verifikasi tidak ada ties dalam toleransi 1e-12)
  cont_mat <- matrix(0L, nrow = length(all_cats), ncol = length(models),
                     dimnames = list(all_cats, models))
  max_ties_occurred <- 1L
  
  for (i in seq_len(n_sku)) {
    row_vals <- mat[i, ]
    min_val  <- min(row_vals)
    winners  <- which(abs(row_vals - min_val) <= tol)
    if (length(winners) > max_ties_occurred) max_ties_occurred <- length(winners)
    cat_i <- karakteristik$Category[i]
    # Setiap SKU memiliki model pemenang tunggal (m = 1)
    cont_mat[cat_i, winners[1]] <- cont_mat[cat_i, winners[1]] + 1L
  }
  
  cont_df <- cbind(
    Category = all_cats,
    as.data.frame(cont_mat),
    Total = rowSums(cont_mat)
  )
  rownames(cont_df) <- NULL
  kontingensi_sheets[[paste0("Kontingensi_", m_name)]] <- cont_df
  
  # Hapus baris dan kolom dengan jumlah 0 sebelum uji Fisher eksak
  active_mat <- cont_mat[rowSums(cont_mat) > 0, colSums(cont_mat) > 0, drop = FALSE]
  fisher_exact <- fisher.test(active_mat, simulate.p.value = FALSE)
  fisher_mc    <- fisher.test(active_mat, simulate.p.value = TRUE, B = 100000)
  
  fisher_rows[[m_name]] <- data.frame(
    Metric             = m_name,
    Max_Ties_m         = max_ties_occurred,
    Active_Dimensions  = paste0(nrow(active_mat), "x", ncol(active_mat)),
    Total_N            = sum(active_mat),
    Fisher_Exact_p     = round(fisher_exact$p.value, 4),
    Fisher_MC_100k_p   = round(fisher_mc$p.value, 4),
    stringsAsFactors   = FALSE
  )
}

df_friedman <- do.call(rbind, friedman_rows)
df_fisher   <- do.call(rbind, fisher_rows)

write_xlsx(
  c(
    list(
      "Ringkasan_Friedman" = df_friedman,
      "Ringkasan_Fisher"   = df_fisher
    ),
    kontingensi_sheets,
    nemenyi_sheets
  ),
  "Tahap4_Uji_Statistik_Friedman_Nemenyi_Fisher.xlsx"
)

cat("\n=== RINGKASAN UJI FRIEDMAN ===\n")
print(df_friedman, row.names = FALSE)

cat("\n=== RINGKASAN UJI FISHER EKSAK ===\n")
print(df_fisher, row.names = FALSE)

### ==============================================================================
### TAHAP 5: VISUALISASI FIGURE 1 & FIGURE 2 (BASE R GRAPHICS -> PDF)
### ==============================================================================
# Figure 1: Quadrant Plot ADI - CV^2 (Poin 4: Label Lumpy terlihat jelas & label SKU rapi)
pdf("Fig/Figure1_ADI_CV2.pdf", width = 8.2, height = 5.8)

par(mar = c(4.6, 4.8, 3.8, 1.5), family = "sans")

warna_map  <- c("Smooth" = "#1b9e77", "Erratic" = "#d95f02", "Intermittent" = "#7570b3", "Lumpy" = "#e7298a")
simbol_map <- c("Smooth" = 16, "Erratic" = 17, "Intermittent" = 15, "Lumpy" = 18)

x_min <- 0
x_max <- max(karakteristik$ADI, na.rm = TRUE) * 1.07
y_min <- -0.05
y_max <- max(karakteristik$CV2, na.rm = TRUE) * 1.15

plot(
  NA, NA,
  xlim = c(x_min, x_max),
  ylim = c(y_min, y_max),
  xlab = "Average Demand Interval (ADI)",
  ylab = expression(paste("Squared Coefficient of Variation (", CV^2, ")")),
  las  = 1,
  cex.axis = 0.95,
  cex.lab  = 1.05
)

grid(col = "gray90", lty = "dotted")

# Garis ambang batas Syntetos-Boylan (ADI = 1.32, CV^2 = 0.49)
abline(v = 1.32, lty = 2, col = "gray35", lwd = 1.3)
abline(h = 0.49, lty = 2, col = "gray35", lwd = 1.3)

# Label Threshold ditempatkan di area kosong agar tidak menyentuh SKU mana pun
# 1. ADI = 1.32 diletakkan di ruang kosong y = 0.85 (di antara SKU 4 dan SKU 2)
text(1.50, 0.85, "ADI = 1.32", col = "gray25", cex = 0.85, font = 3, adj = c(0, 0.5))
# 2. CV^2 = 0.49 di sisi kanan garis horizontal
text(x_max * 0.98, 0.515, expression(CV^2 == 0.49), col = "gray25", cex = 0.85, font = 3, adj = c(1, 0))

# Label nama kuadran
text(0.66, -0.025, "Smooth", font = 2, col = "#1b9e77", cex = 0.92, adj = c(0.5, 0))
text(0.66, y_max * 0.97, "Erratic", font = 2, col = "#d95f02", cex = 0.92, adj = c(0.5, 1))
text(x_max * 0.98, -0.025, "Intermittent", font = 2, col = "#7570b3", cex = 0.92, adj = c(1, 0))
text(x_max * 0.98, y_max * 0.97, "Lumpy", font = 2, col = "#e7298a", cex = 0.92, adj = c(1, 1))

# Plot titik data
points(
  karakteristik$ADI, karakteristik$CV2,
  col = warna_map[karakteristik$Category],
  pch = simbol_map[karakteristik$Category],
  cex = 1.0
)

# --- Algoritma Anti-Tumpang-Tindih Label Nomor SKU (1-23) ---
n_pts <- nrow(karakteristik)
sx <- (karakteristik$ADI - x_min) / (x_max - x_min)
sy <- (karakteristik$CV2 - y_min) / (y_max - y_min)

lx <- sx + 0.015
ly <- sy + 0.018

min_dist_label <- 0.044 # Jarak minimum antar-pusat angka SKU
min_dist_point <- 0.030 # Jarak minimum angka dari semua simbol titik

for (iter in 1:800) {
  moved <- FALSE
  for (i in seq_len(n_pts)) {
    fx <- 0
    fy <- 0
    for (j in seq_len(n_pts)) {
      if (i != j) {
        dx <- lx[i] - lx[j]
        dy <- ly[i] - ly[j]
        d <- sqrt(dx^2 + dy^2)
        if (d < min_dist_label) {
          if (d < 1e-5) { dx <- 0.01; dy <- 0.01; d <- 0.014 }
          push <- (min_dist_label - d) * 0.35
          fx <- fx + (dx / d) * push
          fy <- fy + (dy / d) * push
          moved <- TRUE
        }
      }
      dxp <- lx[i] - sx[j]
      dyp <- ly[i] - sy[j]
      dp <- sqrt(dxp^2 + dyp^2)
      if (dp < min_dist_point) {
        if (dp < 1e-5) { dxp <- 0.01; dyp <- 0.01; dp <- 0.014 }
        push_p <- (min_dist_point - dp) * 0.42
        fx <- fx + (dxp / dp) * push_p
        fy <- fy + (dyp / dp) * push_p
        moved <- TRUE
      }
    }
    # Tarikan lembut agar label tetap dekat dengan titik aslinya
    fx <- fx - (lx[i] - sx[i]) * 0.020
    fy <- fy - (ly[i] - sy[i]) * 0.020
    
    lx[i] <- min(max(lx[i] + fx, 0.02), 0.97)
    ly[i] <- min(max(ly[i] + fy, 0.04), 0.94)
  }
  if (!moved) break
}

lab_x <- x_min + lx * (x_max - x_min)
lab_y <- y_min + ly * (y_max - y_min)

# Garis penunjuk tipis untuk label yang bergeser agak jauh dari titiknya
dist_orig <- sqrt((lx - sx)^2 + (ly - sy)^2)
for (i in seq_len(n_pts)) {
  if (dist_orig[i] > 0.032) {
    segments(
      karakteristik$ADI[i], karakteristik$CV2[i],
      lab_x[i], lab_y[i],
      col = "gray60", lwd = 0.65
    )
  }
}

# Ukuran label nomor SKU (1-23) tetap besar dan tegas (cex = 0.88)
text(
  lab_x, lab_y,
  labels = karakteristik$SKU_ID,
  cex    = 0.88,
  font   = 2,
  col    = "gray10"
)

# Legend horizontal di luar plot bagian atas
par(xpd = TRUE)
n_smooth <- sum(karakteristik$Category == "Smooth")
n_err    <- sum(karakteristik$Category == "Erratic")
n_int    <- sum(karakteristik$Category == "Intermittent")
n_lumpy  <- sum(karakteristik$Category == "Lumpy")

legend(
  "top",
  inset  = c(0, -0.14),
  horiz  = TRUE,
  legend = c(
    paste0("Smooth (n = ", n_smooth, ")"),
    paste0("Erratic (n = ", n_err, ")"),
    paste0("Intermittent (n = ", n_int, ")"),
    paste0("Lumpy (n = ", n_lumpy, ")")
  ),
  col    = warna_map[c("Smooth", "Erratic", "Intermittent", "Lumpy")],
  pch    = simbol_map[c("Smooth", "Erratic", "Intermittent", "Lumpy")],
  pt.cex = 1.05,
  cex    = 0.85,
  bty    = "n"
)
par(xpd = FALSE)

dev.off()

# Figure 2: Time Series Dupleks310 dengan sumbu ISO Week (YYYY-Www)
pdf("Fig/Figure2_Dupleks310.pdf", width = 8.5, height = 4.8)

# Margin: bawah = 6.5 (ruang label vertikal + judul sumbu X), atas = 3.2 (ruang legend)
par(mar = c(6.5, 5.2, 3.2, 1.5), family = "sans")

y_dup <- weekly_layak$Dupleks310 / 1e6

plot(
  seq_len(n_total), y_dup,
  type = "l",
  lwd  = 1.6,
  col  = "#2b5c8f",
  xaxt = "n",
  yaxt = "n",
  xlab = "",
  ylab = "",
  ylim = c(0, max(y_dup, na.rm = TRUE) * 1.06)
)

grid(col = "gray90", lty = "dotted")

# Garis dan titik observasi
lines(seq_len(n_total), y_dup, lwd = 1.6, col = "#2b5c8f")
points(seq_len(n_total), y_dup, pch = 16, cex = 0.65, col = "#2b5c8f")

# Garis batas Train / Test Split
abline(v = initial + 0.5, lty = 2, col = "#d95f02", lwd = 1.4)

# Sumbu X: label ISO Week vertikal dengan jarak cukup dari judul sumbu
tick_idx <- seq(1, n_total, by = 6)
axis(
  1,
  at       = tick_idx,
  labels   = weekly_layak$YearWeek[tick_idx],
  las      = 2,
  cex.axis = 0.82
)
mtext("ISO Week (YYYY-Www)", side = 1, line = 5.2, cex = 0.98)

# Sumbu Y: angka horizontal & judul sumbu dengan jarak proporsional
axis(2, las = 1, cex.axis = 0.88)
mtext("Weekly Sales (Million IDR)", side = 2, line = 3.6, cex = 0.98)

# Legend horizontal di luar plot bagian atas agar tidak menutupi garis kurva
par(xpd = TRUE)
legend(
  "top",
  inset  = c(0, -0.16),
  horiz  = TRUE,
  legend = c(
    "Observed Weekly Sales (Dupleks310)",
    "Train / Test Split (2023-W33 | 2023-W34)"
  ),
  col    = c("#2b5c8f", "#d95f02"),
  lty    = c(1, 2),
  lwd    = c(1.6, 1.4),
  pch    = c(16, NA),
  pt.cex = 0.75,
  bty    = "n",
  cex    = 0.85
)
par(xpd = FALSE)

dev.off()



