# ANALISIS MORTALITAS TA - LAPORAN DAN PAPER REVISI
# RStudio: buka skrip, periksa file_excel, lalu jalankan dengan Source.
# Terminal: Rscript SkripTA-Final-Revisi.R "D:/TA/DATA POP - Indo.xlsx" "D:/TA/Hasil_TA_Final_Revisi"
# install.packages(c("readxl", "writexl", "StMoMo", "rpart", "rpart.plot",
#                    "ranger", "gbm", "ggplot2"))
library(readxl)
library(writexl)
library(StMoMo)
library(rpart)
library(rpart.plot)
library(ranger)
library(gbm)
library(ggplot2)

# Input data dan folder output ----
# Urutan analisis mengikuti Bab IV. Nomor gambar dan tabel mengikuti PAPER TA.docx.
# Model RH memakai data 1950-2023. Testing 2009-2023 dipakai untuk pemilihan
# hyperparameter dan evaluasi kecocokan historis. Keluaran tambahan tetap disimpan.
args <- commandArgs(trailingOnly = TRUE)
file_excel <- "D:/TA/DATA POP - Indo.xlsx"
if (length(args) >= 1) file_excel <- args[1]
if (!file.exists(file_excel) && interactive()) file_excel <- file.choose()
if (!file.exists(file_excel)) stop("File input tidak ditemukan: ", file_excel)

folder_hasil <- file.path(dirname(file_excel), "Hasil_TA_Final_Revisi")
if (length(args) >= 2) folder_hasil <- args[2]
folder <- file.path(folder_hasil, "Gambar")
dir.create(folder, recursive = TRUE, showWarnings = FALSE)
tampilkan_plot <- interactive()  # FALSE jika hanya ingin menyimpan gambar

tabel_laporan <- list()
seed <- 123L
set.seed(seed)
usia <- 0:100
tahun <- 1950:2023
tipe_png <- if (capabilities("cairo")) "cairo" else getOption("bitmapType")
angka <- function(x, digit) {
  formatC(x, digits = digit, format = "f", decimal.mark = ",")
}

# Simpan grafik ggplot dan tampilkan di panel Plots saat memakai RStudio.
simpan_ggplot <- function(grafik, nama, lebar, tinggi) {
  if (tampilkan_plot) print(grafik)
  ggsave(file.path(folder, nama), grafik,
         width = lebar, height = tinggi, dpi = 300, bg = "white")
}

# Grafik R dasar dijalankan pada perangkat PNG dan pada panel Plots.
simpan_plot <- function(nama, lebar, tinggi, gambar) {
  png(file.path(folder, nama), width = lebar, height = tinggi,
      units = "in", res = 300, type = tipe_png, bg = "white")
  tryCatch(gambar(), finally = invisible(dev.off()))
  if (tampilkan_plot) {
    pengaturan_awal <- par(no.readonly = TRUE)
    tryCatch(gambar(), finally = {
      layout(matrix(1))
      par(pengaturan_awal)
    })
  }
}


# Fungsi sederhana untuk menampilkan dan menyimpan tabel sesuai nomor Bab IV.
catat_tabel <- function(nama, tabel) {
  cat("\n", nama, "\n", sep = "")
  print(tabel, row.names = FALSE, digits = 11)
  tabel_laporan[[nama]] <<- tabel
  invisible(tabel)
}

# Pasangkan usia dan tahun satu per satu agar contoh selalu sama dengan laporan.
ambil_observasi <- function(data, daftar_usia, daftar_tahun) {
  observasi <- NULL
  for (k in c("Male", "Female")) {
    for (i in seq_along(daftar_usia)) {
      baris <- data[data$sex == k & data$age == daftar_usia[i] &
                      data$year == daftar_tahun[i], ]
      stopifnot(nrow(baris) == 1)
      observasi <- rbind(observasi, baris)
    }
  }
  observasi$Jenis_kelamin <- ifelse(observasi$sex == "Male", "Laki-laki", "Perempuan")
  rownames(observasi) <- NULL
  observasi
}

tabel_metrik <- function(evaluasi) {
  data.frame(Data = rownames(evaluasi), RMSE_CF = evaluasi[, "RMSE_cf"],
             RMSE_CDR = evaluasi[, "RMSE_m"], RMSLE = evaluasi[, "RMSLE_m"],
             MAPE = evaluasi[, "MAPE_D"], row.names = NULL)
}

# 4.1 Eksplorasi data jumlah kematian dan eksposur ----
kelamin_data <- c("Male", "Female")
label_kelamin <- c("Laki-laki", "Perempuan")
data_input <- list()
data <- data.frame()

for (i in seq_along(kelamin_data)) {
  kelamin <- kelamin_data[i]
  kematian <- read_excel(file_excel, sheet = paste0("DEATH_", toupper(kelamin)))
  eksposur <- read_excel(file_excel, sheet = paste0("POP_", toupper(kelamin)))
  for (tabel in list(kematian, eksposur)) {
    stopifnot(ncol(tabel) == 104, identical(as.integer(tabel$Year), tahun),
              all(vapply(tabel[4:104], is.numeric, logical(1))))
  }
  Dxt <- t(as.matrix(kematian[4:104]))
  Ext <- t(as.matrix(eksposur[4:104]))
  dimnames(Dxt) <- dimnames(Ext) <- list(usia, tahun)
  data_input[[kelamin]] <- list(Dxt = Dxt, Ext = Ext)

  baris <- expand.grid(age = usia, year = tahun)
  baris$sex <- kelamin
  baris$death <- as.vector(Dxt)
  baris$exposure <- as.vector(Ext)
  data <- rbind(data, baris)
}

data$Kelamin <- factor(data$sex, kelamin_data, label_kelamin)
stopifnot(nrow(data) == length(kelamin_data) * length(usia) * length(tahun))
print(table(data$Kelamin))
print(summary(data[c("death", "exposure")]))
print(colSums(is.na(data[c("death", "exposure")])))

palet_heatmap <- c("#173B7A", "#3CA9D8", "#F5E663", "#F28E2B", "#B22222")
tema <- theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), strip.text = element_text(face = "bold"))
tema_cdr <- theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank())

grafik_kematian <- ggplot(data, aes(year, age, fill = death)) +
  geom_tile() + facet_wrap(~ Kelamin, nrow = 1) +
  scale_fill_gradientn(colours = palet_heatmap, trans = "log1p") +
  labs(x = "Tahun", y = "Usia", fill = "Kematian") + tema
simpan_ggplot(grafik_kematian, "Gambar_01_Heatmap_Kematian.png", 9, 4.5)

grafik_eksposur <- ggplot(data, aes(year, age, fill = exposure)) +
  geom_tile() + facet_wrap(~ Kelamin, nrow = 1) +
  scale_fill_gradientn(colours = palet_heatmap) +
  labs(x = "Tahun", y = "Usia", fill = "Eksposur") + tema
simpan_ggplot(grafik_eksposur, "Gambar_02_Heatmap_Eksposur.png", 9, 4.5)

# 4.2 CDR aktual dan cohort ----
data$m_actual <- data$death / data$exposure
data$cohort <- data$year - data$age
contoh_aktual <- ambil_observasi(data, c(0, 70, 20), c(1950, 1986, 2023))
catat_tabel("Tabel_02_CDR_Aktual", contoh_aktual[c(
  "Jenis_kelamin", "age", "year", "death", "exposure", "m_actual"
)])
catat_tabel("Tambahan_Contoh_Cohort", contoh_aktual[c("Jenis_kelamin", "age", "year", "cohort")])
print(range(data$cohort))

palet_usia <- c("#B2182B", "#B65C00", "#18794E", "#1464A5", "#542788")
grafik_cdr_aktual <- ggplot(data, aes(year, m_actual, group = age, colour = age)) +
  geom_line(linewidth = 0.36) + facet_wrap(~ Kelamin, nrow = 1) +
  scale_colour_gradientn(colours = palet_usia, breaks = seq(0, 100, 25)) +
  scale_x_continuous(breaks = c(1950, 1970, 1990, 2010, 2023)) +
  labs(x = "Tahun", y = "CDR aktual", colour = "Usia") + tema_cdr
simpan_ggplot(grafik_cdr_aktual, "Gambar_03_CDR_Aktual.png", 10, 4.5)

# Versi usia pada sumbu x untuk rujukan narasi eksplorasi.
grafik_cdr_aktual_usia <- ggplot(data, aes(age, m_actual, group = year, colour = year)) +
  geom_line(linewidth = 0.36) + facet_wrap(~ Kelamin, nrow = 1) +
  scale_colour_gradientn(colours = palet_usia, breaks = c(1950, 1970, 1990, 2010, 2023)) +
  labs(x = "Usia", y = "CDR aktual", colour = "Tahun") + tema_cdr
simpan_ggplot(grafik_cdr_aktual_usia, "Tambahan_CDR_Aktual_menurut_Usia.png", 10, 4.5)

# 4.3 Pemodelan mortalitas Renshaw-Habermann ----
# Estimasi dilakukan terpisah dan memakai data seluruh tahun 1950-2023.

hasil_rh <- list()
for (kelamin in c("Male", "Female")) {
  Dxt <- data_input[[kelamin]]$Dxt
  Ext <- data_input[[kelamin]]$Ext
  wxt <- genWeightMat(ages = usia, years = tahun)

  LCfit <- fit(lc(link = "log"), Dxt = Dxt, Ext = Ext,
               ages = usia, years = tahun, ages.fit = usia, wxt = wxt)
  RHfit <- fit(rh(link = "log", cohortAgeFun = "1"), Dxt = Dxt, Ext = Ext,
               ages = usia, years = tahun, ages.fit = usia, wxt = wxt,
               start.ax = LCfit$ax, start.bx = LCfit$bx, start.kt = LCfit$kt)
  stopifnot(isTRUE(LCfit$conv), isTRUE(RHfit$conv))
  cat("\nJumlah baris usia dan kolom tahun untuk", kelamin, "\n")
  print(dim(Dxt))
  print(c(NA_kematian = sum(is.na(Dxt)), NA_eksposur = sum(is.na(Ext))))
  cat("Iterasi LC:", LCfit$fittingModel$iter, "\n")
  cat("Iterasi RH:", RHfit$fittingModel$iter, "\n")
  mhat_RH <- fitted(RHfit, type = "rates")

  data_kelamin <- expand.grid(age = usia, year = tahun)
  data_kelamin$sex <- kelamin
  data_kelamin$cohort <- data_kelamin$year - data_kelamin$age
  data_kelamin$correction <- as.vector(Dxt / (Ext * mhat_RH))
  data_kelamin$m_actual <- as.vector(Dxt / Ext)
  data_kelamin$m_RH <- as.vector(mhat_RH)
  data_kelamin$death <- as.vector(Dxt)
  data_kelamin$exposure <- as.vector(Ext)
  hasil_rh[[kelamin]] <- list(model = RHfit, lc = LCfit, data = data_kelamin)
}


# 4.3.1 Contoh Lee-Carter dengan efek periode dan bukti konvergensi RH.
contoh_lc <- data.frame()
konvergensi <- data.frame()
for (i in seq_along(kelamin_data)) {
  kelamin <- kelamin_data[i]
  lc_fit <- hasil_rh[[kelamin]]$lc
  rh_fit <- hasil_rh[[kelamin]]$model
  data_20 <- subset(hasil_rh[[kelamin]]$data, age == 20)

  # Tahan beta dan kappa pada hasil LC, lalu hitung kembali alpha.
  beta_lc <- as.numeric(lc_fit$bx["20", 1])
  kappa_lc <- as.numeric(lc_fit$kt[1, as.character(data_20$year)])
  eksposur_periode <- data_20$exposure * exp(beta_lc * kappa_lc)
  alpha_hitung <- log(sum(data_20$death) / sum(eksposur_periode))
  stopifnot(abs(alpha_hitung - lc_fit$ax["20"]) < 1e-5)
  baris_2023 <- which(data_20$year == 2023)
  contoh_lc <- rbind(contoh_lc, data.frame(
    Jenis_kelamin = label_kelamin[i], Usia = 20, Tahun = 2023,
    Eksposur_2023 = data_20$exposure[baris_2023], Beta_LC = beta_lc,
    Kappa_2023 = kappa_lc[baris_2023], Eksposur_2023_Disesuaikan = eksposur_periode[baris_2023],
    Kematian_Total = sum(data_20$death), Eksposur_Disesuaikan_Total = sum(eksposur_periode),
    Alpha_Hitung = alpha_hitung, Alpha_LC = unname(lc_fit$ax["20"])
  ))
  konvergensi <- rbind(konvergensi, data.frame(
    Jenis_kelamin = label_kelamin[i],
    Iterasi_LC = lc_fit$fittingModel$iter, Konvergen_LC = lc_fit$fittingModel$converged,
    Iterasi_RH = rh_fit$fittingModel$iter, Konvergen_RH = rh_fit$fittingModel$converged,
    Jumlah_Beta_RH = sum(rh_fit$bx, na.rm = TRUE),
    Jumlah_Kappa_RH = sum(rh_fit$kt, na.rm = TRUE),
    Jumlah_Gamma_RH = sum(rh_fit$gc, na.rm = TRUE)
  ))
}
catat_tabel("Tambahan_Contoh_LC", contoh_lc)
catat_tabel("Tambahan_Konvergensi_RH", konvergensi)

# Parameter akhir Lee-Carter yang menjadi nilai awal RH.
catat_tabel("Tabel_03_Parameter_Awal_LC",
            contoh_lc[c("Jenis_kelamin", "Alpha_LC", "Beta_LC", "Kappa_2023")])

# Grafik parameter RH tanpa superskrip komponen periode.
for (i in seq_along(kelamin_data)) {
  kelamin <- kelamin_data[i]
  fit_rh <- hasil_rh[[kelamin]]$model
  nama_file <- sprintf("Gambar_%02d_Parameter_RH_%s.png", i + 3, kelamin)
  simpan_plot(nama_file, 10, 4.1, function() {
    par(mfrow = c(1, 4), mar = c(4, 3.6, 2.5, 1))
    plot(fit_rh$ages, fit_rh$ax, type = "l", xlab = "Usia", ylab = "",
         main = expression(alpha[a]))
    plot(fit_rh$ages, fit_rh$bx[, 1], type = "l", xlab = "Usia", ylab = "",
         main = expression(beta[a]))
    plot(fit_rh$years, fit_rh$kt[1, ], type = "l", xlab = "Tahun", ylab = "",
         main = expression(kappa[t]))
    plot(fit_rh$cohorts, fit_rh$gc, type = "l", xlab = "Cohort", ylab = "",
         main = expression(gamma[c]))
  })
}

# Simpan parameter dan CDR hasil estimasi RH
RH_male <- hasil_rh$Male$model
RH_female <- hasil_rh$Female$model
parameter_usia <- data.frame(
  age = usia,
  ax_male = as.numeric(RH_male$ax), bx_male = as.numeric(RH_male$bx),
  ax_female = as.numeric(RH_female$ax), bx_female = as.numeric(RH_female$bx)
)
parameter_periode <- data.frame(
  year = tahun,
  kt_male = as.numeric(RH_male$kt), kt_female = as.numeric(RH_female$kt)
)
parameter_cohort <- data.frame(
  cohort = RH_male$cohorts,
  gc_male = as.numeric(RH_male$gc), gc_female = as.numeric(RH_female$gc)
)

data_ml <- rbind(hasil_rh$Male$data, hasil_rh$Female$data)
data_ml$sex <- factor(data_ml$sex, levels = c("Male", "Female"))
data_ml$D_harapan <- data_ml$exposure * data_ml$m_RH
data_ml$residual <- with(data_ml, (death - D_harapan) / sqrt(D_harapan))
print(head(parameter_usia))
print(head(parameter_periode))
print(head(parameter_cohort))
print(head(data_ml))

# Buat tabel dan perhitungan pengamatan yang sama dengan laporan.
contoh_rh <- ambil_observasi(data_ml, c(0, 70, 20), c(1950, 1986, 2023))
contoh_rh$alpha <- contoh_rh$beta <- contoh_rh$kappa <- contoh_rh$gamma <- NA_real_
for (i in seq_len(nrow(contoh_rh))) {
  model_rh <- hasil_rh[[as.character(contoh_rh$sex[i])]]$model
  a <- as.character(contoh_rh$age[i])
  t <- as.character(contoh_rh$year[i])
  c <- as.character(contoh_rh$cohort[i])
  contoh_rh$alpha[i] <- model_rh$ax[a]
  contoh_rh$beta[i] <- model_rh$bx[a, 1]
  contoh_rh$kappa[i] <- model_rh$kt[1, t]
  contoh_rh$gamma[i] <- model_rh$gc[c]
}
contoh_rh$CDR_hitung <- with(contoh_rh, exp(alpha + beta * kappa + gamma))
stopifnot(max(abs(contoh_rh$CDR_hitung - contoh_rh$m_RH)) < 1e-10)
catat_tabel("Tabel_04_Parameter_dan_CDR_RH", contoh_rh[c(
  "Jenis_kelamin", "age", "year", "alpha", "beta", "kappa", "gamma", "m_RH"
)])
print(subset(contoh_rh, sex == "Male" & age == 20 & year == 2023), digits = 12)

write_xlsx(
  list(Parameter_Age = parameter_usia, Parameter_Period = parameter_periode,
       Parameter_Cohort = parameter_cohort),
  file.path(folder_hasil, "Parameter_RH_Male_Female.xlsx")
)
write_xlsx(data_ml, file.path(folder_hasil, "Hasil_CDR_dan_Residual_RH.xlsx"))
save(hasil_rh, data_ml, parameter_usia, parameter_periode, parameter_cohort,
     file = file.path(folder_hasil, "Hasil_RH.RData"))


# Permukaan 3D CDR Renshaw-Habermann untuk seluruh periode 1950-2023.
tahun_rh_3d <- sort(unique(data_ml$year))
usia_rh_3d <- sort(unique(data_ml$age))
batas_rh_3d <- range(data_ml$m_RH, finite = TRUE)
warna_rh_3d <- rep(
  hcl.colors(length(usia_rh_3d) - 1, palette = "Plasma", rev = TRUE),
  each = length(tahun_rh_3d) - 1
)
permukaan_rh_3d <- list()
for (kelamin in c("Male", "Female")) {
  data_rh_3d <- subset(data_ml, sex == kelamin)
  stopifnot(!anyDuplicated(data_rh_3d[c("year", "age")]))
  z_rh_3d <- matrix(NA_real_, length(tahun_rh_3d), length(usia_rh_3d))
  posisi <- cbind(match(data_rh_3d$year, tahun_rh_3d),
                  match(data_rh_3d$age, usia_rh_3d))
  z_rh_3d[posisi] <- data_rh_3d$m_RH
  stopifnot(all(is.finite(z_rh_3d)))
  permukaan_rh_3d[[kelamin]] <- z_rh_3d
}
simpan_plot("Gambar_06_CDR_RH_3D_1950_2023.png", 11, 5.2, function() {
  par(mfrow = c(1, 2), mar = c(1.5, 1.4, 1.6, 1.1))
  for (kelamin in c("Male", "Female")) {
    persp(
      x = tahun_rh_3d, y = usia_rh_3d, z = permukaan_rh_3d[[kelamin]],
      xlim = range(tahun_rh_3d), ylim = range(usia_rh_3d), zlim = batas_rh_3d,
      theta = 40, phi = 25, expand = 0.65, ticktype = "detailed", nticks = 4,
      col = warna_rh_3d, border = "grey55", lwd = 0.2, shade = 0.15,
      xlab = "Tahun", ylab = "Usia", zlab = "CDR",
      cex.axis = 0.75, cex.lab = 0.95
    )
    mtext(if (kelamin == "Male") "Laki-laki" else "Perempuan",
          side = 3, line = 0.1, font = 2)
  }
})


# Pelengkap: CDR RH dalam bentuk garis menurut tahun dan menurut usia.
data_rh_garis <- data_ml
data_rh_garis$Kelamin <- factor(data_rh_garis$sex, kelamin_data, label_kelamin)
grafik_rh_tahun <- ggplot(data_rh_garis, aes(year, m_RH, group = age, colour = age)) +
  geom_line(linewidth = 0.36) + facet_wrap(~ Kelamin, nrow = 1) +
  scale_colour_gradientn(colours = palet_usia, breaks = seq(0, 100, 25)) +
  scale_x_continuous(breaks = c(1950, 1970, 1990, 2010, 2023)) +
  labs(x = "Tahun", y = "CDR hasil estimasi RH", colour = "Usia") + tema_cdr
simpan_ggplot(grafik_rh_tahun, "Tambahan_CDR_RH_menurut_Tahun.png", 10, 4.5)

grafik_rh_usia <- ggplot(data_rh_garis, aes(age, m_RH, group = year, colour = year)) +
  geom_line(linewidth = 0.36) + facet_wrap(~ Kelamin, nrow = 1) +
  scale_colour_gradientn(colours = palet_usia, breaks = c(1950, 1970, 1990, 2010, 2023)) +
  labs(x = "Usia", y = "CDR hasil estimasi RH", colour = "Tahun") + tema_cdr
simpan_ggplot(grafik_rh_usia, "Tambahan_CDR_RH_menurut_Usia.png", 10, 4.5)

# 4.3.3 Residual Pearson ----
data <- data_ml
data$Kelamin <- factor(data$sex, kelamin_data, label_kelamin)
catat_tabel("Tabel_05_Residual_Pearson", contoh_rh[c("Jenis_kelamin", "age", "year", "death", "D_harapan", "residual")])


grafik_residual <- ggplot(data, aes(year, age, fill = residual)) +
  geom_raster() + facet_wrap(~ Kelamin) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#456DA8", midpoint = 0,
                       na.value = "grey90") +
  labs(x = "Tahun", y = "Usia (tahun)", fill = "Residual\nPearson") + tema
simpan_ggplot(grafik_residual, "Gambar_07_Residual_Pearson_RH.png", 9, 5)


# 4.4 Pembentukan faktor koreksi mortalitas ----
catat_tabel("Tabel_06_Faktor_Koreksi", contoh_rh[c("Jenis_kelamin", "age", "year", "death", "D_harapan", "correction")])
# Faktor koreksi aktual

grafik_faktor_koreksi <- ggplot(data, aes(year, age, fill = correction)) +
  geom_raster() +
  facet_wrap(~ Kelamin, nrow = 1) +
  scale_fill_gradient2(
    low = "#456DA8", mid = "white", high = "#B2182B", midpoint = 1,
    breaks = c(0.6, 0.8, 1, 1.2, 1.4, 1.6, 1.8),
    labels = function(x) angka(x, 1), na.value = "grey90"
  ) +
  labs(x = "Tahun", y = "Usia (tahun)", fill = "Faktor\nkoreksi") +
  scale_x_continuous(breaks = c(1960, 1980, 2000, 2020)) +
  scale_y_continuous(breaks = seq(0, 100, 25)) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    strip.text = element_text(face = "bold"),
    panel.spacing = grid::unit(0.5, "cm")
  )
simpan_ggplot(grafik_faktor_koreksi, "Gambar_08_Faktor_Koreksi_Aktual.png", 9, 4.4)


# Data training dan testing ----
valid <- with(data_ml,
  !is.na(sex) & is.finite(age) & is.finite(year) & is.finite(cohort) &
  is.finite(correction) & correction >= 0 &
  is.finite(m_actual) & m_actual >= 0 &
  is.finite(m_RH) & m_RH > 0
)
kolom_ml <- c("sex", "age", "year", "cohort", "correction", "m_actual", "m_RH")
data_train <- data_ml[valid & data_ml$year <= 2008, kolom_ml]
data_test <- data_ml[valid & data_ml$year >= 2009, kolom_ml]
stopifnot(nrow(data_train) == 11918, nrow(data_test) == 3030)
data_ml_bermasalah <- data_ml[!valid, ]
print(c(data_awal = nrow(data_ml), baris_bermasalah = nrow(data_ml_bermasalah),
        training = nrow(data_train), testing = nrow(data_test)))
print(range(data_train$year))
print(range(data_test$year))
print(table(data_train$sex))
print(table(data_test$sex))
save(data_train, data_test, data_ml_bermasalah,
     file = file.path(folder_hasil, "Data_Training_dan_Testing.RData"))

formula_ml <- correction ~ sex + age + year + cohort

# Fungsi evaluasi untuk ketiga metode ----
hitung_skor <- function(data, pred_cf) {
  m_pred <- data$m_RH * pred_cf
  if (length(m_pred) != nrow(data) || any(!is.finite(m_pred)) || any(m_pred < 0)) {
    stop("Prediksi mortalitas tidak valid.")
  }
  positif <- data$m_actual > 0
  c(
    RMSE_cf = sqrt(mean((data$correction - pred_cf)^2)),
    RMSE_m = sqrt(mean((data$m_actual - m_pred)^2)),
    # RMSLE log langsung sesuai Persamaan (16) Levantesi dan Pizzorusso (2019).
    RMSLE_m = if (all(positif & m_pred > 0)) {
      sqrt(mean((log(data$m_actual) - log(m_pred))^2))
    } else {
      NA_real_
    },
    MAPE_D = 100 * mean(abs(data$m_actual[positif] - m_pred[positif]) / data$m_actual[positif]),
    n_MAPE = sum(positif)
  )
}
nama_skor <- c("RMSE_cf", "RMSE_m", "RMSLE_m", "MAPE_D", "n_MAPE")
kolom_training <- paste0(nama_skor, "_training")
kolom_testing <- paste0(nama_skor, "_testing")


# Ranking berdasarkan skor CDR testing
# Untuk RF dan GB, jika total seri, urutkan dari RMSE CDR testing terkecil.
ranking_grid <- function(grid) {
  stopifnot(all(is.finite(grid$RMSE_m_testing)),
            all(is.finite(grid$RMSLE_m_testing)),
            all(is.finite(grid$MAPE_D_testing)))
  grid$Rank_RMSE_m <- rank(grid$RMSE_m_testing, ties.method = "min")
  grid$Rank_RMSLE_m <- rank(grid$RMSLE_m_testing, ties.method = "min")
  grid$Rank_MAPE_D <- rank(grid$MAPE_D_testing, ties.method = "min")
  grid$Total_Peringkat <- grid$Rank_RMSE_m + grid$Rank_RMSLE_m + grid$Rank_MAPE_D
  grid[order(grid$Total_Peringkat, grid$RMSE_m_testing), ]
}

boxplot_rmse <- function(grid, parameter, baris, kolom) {
  par(mfrow = c(baris, kolom), mar = c(3.4, 4.5, 0.7, 0.8),
      mgp = c(2.2, 0.55, 0), las = 1)
  rmse <- grid$RMSE_m_testing
  tick <- pretty(range(rmse), n = 5)
  for (nama in parameter) {
    nilai <- sort(unique(grid[[nama]]))
    label <- format(nilai, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    grup <- factor(grid[[nama]], levels = nilai, labels = sub("\\.", ",", label))
    boxplot(rmse ~ grup, xlab = nama, ylab = "", ylim = range(c(rmse, tick)),
            yaxt = "n", col = "grey90", pch = 1, outcex = 0.65)
    axis(2, at = tick, labels = angka(tick, 5), cex.axis = 0.78)
    mtext("RMSE testing", side = 2, line = 3.2, las = 0, cex = 0.8)
  }
}


# 4.5.1 Kandidat pemisah Decision Tree pada simpul awal ----
# Hitung jumlah kuadrat selisih di sekitar rata-rata pada setiap cabang.
jumlah_kuadrat <- function(x) sum((x - mean(x))^2)
cat("Rata-rata CF dan jumlah kuadrat sebelum pemisahan:\n")
print(c(rata_CF = mean(data_train$correction), jumlah_kuadrat = jumlah_kuadrat(data_train$correction)))

kandidat_split <- data.frame()
for (variabel in c("age", "year", "cohort", "sex")) {
  nilai <- sort(unique(data_train[[variabel]]))
  if (variabel == "sex") {
    pemisah <- NA_real_
  } else {
    pemisah <- (head(nilai, -1) + tail(nilai, -1)) / 2
  }
  for (titik in pemisah) {
    if (variabel == "sex") {
      kiri <- data_train$sex == "Male"
    } else {
      kiri <- data_train[[variabel]] < titik
    }
    kanan <- !kiri
    if (sum(kiri) < 5 || sum(kanan) < 5) next
    cf_kiri <- data_train$correction[kiri]
    cf_kanan <- data_train$correction[kanan]
    kandidat_split <- rbind(kandidat_split, data.frame(
      Variabel = variabel, Titik_tengah = titik, n_kiri = sum(kiri), n_kanan = sum(kanan),
      CF_kiri = mean(cf_kiri), CF_kanan = mean(cf_kanan),
      JK_kiri = jumlah_kuadrat(cf_kiri), JK_kanan = jumlah_kuadrat(cf_kanan),
      JK_gabungan = jumlah_kuadrat(cf_kiri) + jumlah_kuadrat(cf_kanan)
    ))
  }
}
stopifnot(nrow(kandidat_split) == 315)

pilihan_split <- data.frame()
nama_variabel_dt <- c(age = "Usia", year = "Tahun", cohort = "Cohort", sex = "Jenis kelamin")
for (variabel in names(nama_variabel_dt)) {
  kandidat <- subset(kandidat_split, Variabel == variabel)
  pilihan <- kandidat[which.min(kandidat$JK_gabungan), ]
  nama <- unname(nama_variabel_dt[variabel])
  aturan <- if (variabel == "sex") "Laki-laki dan perempuan" else {
    titik <- angka(pilihan$Titik_tengah, 1)
    paste(nama, "<", titik, "dan >=", titik)
  }
  pilihan_split <- rbind(pilihan_split, data.frame(
    Variabel = nama, Kandidat = nrow(kandidat), Pemisahan_terbaik = aturan,
    Jumlah_kuadrat_selisih = pilihan$JK_gabungan
  ))
}

pemisah_tahun <- subset(kandidat_split, Variabel == "year")$Titik_tengah
daftar_pemisah <- data.frame()
for (awal in seq(1, length(pemisah_tahun), by = 10)) {
  akhir <- min(awal + 9, length(pemisah_tahun))
  daftar_pemisah <- rbind(daftar_pemisah, data.frame(
    Pemisah_ke = paste0(awal, "-", akhir),
    Titik_tengah = paste(angka(pemisah_tahun[awal:akhir], 1), collapse = ", ")
  ))
}
catat_tabel("Tambahan_Kandidat_Pemisah_Tahun", daftar_pemisah)

# Tiga kandidat cohort pertama dan tiga terakhir setelah diurutkan menurut SSE.
pemisah_cohort <- subset(kandidat_split, Variabel == "cohort")
pemisah_cohort <- pemisah_cohort[order(pemisah_cohort$JK_gabungan), ]
pemisah_cohort$Peringkat <- seq_len(nrow(pemisah_cohort))
tabel_sse_cohort <- data.frame(
  Peringkat = as.character(pemisah_cohort$Peringkat),
  Batas = angka(pemisah_cohort$Titik_tengah, 1),
  SSE_Kiri = angka(pemisah_cohort$JK_kiri, 6),
  SSE_Kanan = angka(pemisah_cohort$JK_kanan, 6),
  SSE_Gabungan = angka(pemisah_cohort$JK_gabungan, 6)
)
jeda <- tabel_sse_cohort[1, ]
jeda[1, ] <- "..."
catat_tabel("Tabel_07_Kandidat_Cohort",
            rbind(head(tabel_sse_cohort, 3), jeda, tail(tabel_sse_cohort, 3)))
catat_tabel("Tabel_08_Pemisah_Terbaik_DT", pilihan_split)
catat_tabel("Tambahan_Contoh_Split_Cohort", subset(
  kandidat_split, Variabel == "cohort" & Titik_tengah %in% c(1967.5, 1968.5, 1969.5)
))
write_xlsx(
  list(Semua_Variabel = kandidat_split, Cohort_Urut_SSE = pemisah_cohort,
       Pemisah_Terbaik = pilihan_split),
  file.path(folder_hasil, "Semua_Kandidat_Pemisah_DT.xlsx")
)


# 4.5.2 Pemilihan, prediksi, dan evaluasi Decision Tree ----
grid_dt <- expand.grid(
  cp = c(0.0001, 0.001, 0.005),
  minsplit = c(10, 20, 40, 60, 100),
  maxdepth = c(2, 4, 6, 8, 10),
  minbucket = c(5, 10, 20),
  KEEP.OUT.ATTRS = FALSE
)

# Dipakai saat grid search dan saat membentuk ulang model terpilih.
fit_dt <- function(p) {
  rpart(formula_ml, data = data_train, method = "anova",
        control = rpart.control(cp = p$cp, minsplit = p$minsplit,
          maxdepth = p$maxdepth, minbucket = p$minbucket, xval = 0))
}
for (i in seq_len(nrow(grid_dt))) {
  model_dt <- fit_dt(grid_dt[i, ])
  pred_training <- predict(model_dt, newdata = data_train)
  pred_testing <- predict(model_dt, newdata = data_test)
  grid_dt[i, kolom_training] <- as.list(hitung_skor(data_train, pred_training))
  grid_dt[i, kolom_testing] <- as.list(hitung_skor(data_test, pred_testing))
  grid_dt$n_daun[i] <- sum(model_dt$frame$var == "<leaf>")
}


# Urutkan grid dan bentuk ulang model Decision_Tree terpilih
hasil_grid_dt <- ranking_grid(grid_dt)
# Pilih pohon lebih sederhana jika total peringkat sama.
# Pada kelompok setara, gunakan minsplit dan minbucket terkecil, lalu cp terbesar.
urutan_dt <- with(hasil_grid_dt, order(
  Total_Peringkat, n_daun, maxdepth, minsplit, minbucket, -cp, RMSE_m_testing
))
hasil_grid_dt <- hasil_grid_dt[urutan_dt, ]
rownames(hasil_grid_dt) <- NULL
best_dt <- hasil_grid_dt[1, ]
catat_tabel("Tabel_09_Top5_DT", head(hasil_grid_dt, 5)[c(
  "cp", "minsplit", "maxdepth", "minbucket", "Rank_RMSE_m",
  "Rank_RMSLE_m", "Rank_MAPE_D", "Total_Peringkat"
)])
print(best_dt)

DTfit <- fit_dt(best_dt)
cf_dt_train <- predict(DTfit, newdata = data_train)
cf_dt_test <- predict(DTfit, newdata = data_test)

hasil_dt_train <- data_train
hasil_dt_test <- data_test
hasil_dt_train$correction_DT <- cf_dt_train
hasil_dt_test$correction_DT <- cf_dt_test
hasil_dt_train$m_DT <- data_train$m_RH * cf_dt_train
hasil_dt_test$m_DT <- data_test$m_RH * cf_dt_test
evaluasi_dt <- rbind(
  Training = hitung_skor(data_train, cf_dt_train),
  Testing = hitung_skor(data_test, cf_dt_test)
)
print(evaluasi_dt)
print(head(hasil_dt_test))


# Simpan hasil Decision_Tree
save(DTfit, formula_ml, hasil_grid_dt, best_dt, evaluasi_dt,
     hasil_dt_train, hasil_dt_test, file = file.path(folder_hasil, "Hasil_Decision_Tree.RData"))
write_xlsx(
  list(Semua_Kombinasi = hasil_grid_dt,
       Ranking_RMSE = hasil_grid_dt[order(hasil_grid_dt$RMSE_m_testing), ],
       Ranking_RMSLE = hasil_grid_dt[order(hasil_grid_dt$RMSLE_m_testing), ],
       Ranking_MAPE = hasil_grid_dt[order(hasil_grid_dt$MAPE_D_testing), ],
       Hyperparameter_Terbaik = best_dt,
       Evaluasi = data.frame(Data = rownames(evaluasi_dt), evaluasi_dt, row.names = NULL),
       Hasil_Training = hasil_dt_train, Hasil_Testing = hasil_dt_test),
  file.path(folder_hasil, "Hasil_Decision_Tree.xlsx")
)
simpan_plot("Gambar_09_Boxplot_RMSE_DT.png", 8, 5.2, function() {
  boxplot_rmse(grid_dt, c("cp", "minsplit", "maxdepth", "minbucket"), 2, 2)
})


simpan_plot("Gambar_10_Pohon_DT.png", 8, 3.2, function() {
  rpart.plot(DTfit, type = 4, extra = 1, digits = 7, roundint = FALSE,
             fallen.leaves = TRUE, box.palette = "Greys", shadow.col = 0)
})


contoh_dt <- ambil_observasi(hasil_dt_test, c(0, 70, 20), c(2009, 2016, 2023))
catat_tabel("Tambahan_Observasi_DT", contoh_dt[c(
  "Jenis_kelamin", "age", "year", "cohort", "correction_DT", "m_RH", "m_DT"
)])
catat_tabel("Tabel_10_Evaluasi_DT", tabel_metrik(evaluasi_dt))
cat("\nJumlah daun DT:", sum(DTfit$frame$var == "<leaf>"), "\n")
print(DTfit)


# 4.6.1 Ilustrasi bootstrap Random Forest ----
# Baris kedua menggambarkan satu pengamatan lengkap yang dapat terambil kembali.
# Indeks di bawah adalah contoh cara pengambilan dengan R, bukan indeks internal ranger.
print(data_train[2, ], digits = 10)
set.seed(seed)
indeks_bootstrap <- sample(seq_len(nrow(data_train)), nrow(data_train), replace = TRUE)
print(head(data.frame(Urutan_pengambilan = seq_along(indeks_bootstrap),
                      Baris_training = indeks_bootstrap), 10))
print(c(Jumlah_sampel = length(indeks_bootstrap), Baris_unik = length(unique(indeks_bootstrap)),
        Frekuensi_baris_2 = sum(indeks_bootstrap == 2)))


# 4.6.2 Pemilihan, prediksi, dan evaluasi Random Forest ----
grid_rf <- expand.grid(
  mtry = 1:4,
  num.trees = c(50, 100, 150, 300, 500),
  min.node.size = c(10, 20, 30, 40, 50),
  KEEP.OUT.ATTRS = FALSE
)
fit_rf <- function(p, importance = "none") {
  ranger(formula_ml, data = data_train,
         mtry = p$mtry, num.trees = p$num.trees, min.node.size = p$min.node.size,
         splitrule = "variance", replace = TRUE, sample.fraction = 1,
         respect.unordered.factors = "partition", seed = seed,
         num.threads = 1, importance = importance)
}
for (i in seq_len(nrow(grid_rf))) {
  model_rf <- fit_rf(grid_rf[i, ])
  pred_training <- predict(model_rf, data = data_train, num.threads = 1)$predictions
  pred_testing <- predict(model_rf, data = data_test, num.threads = 1)$predictions
  grid_rf[i, kolom_training] <- as.list(hitung_skor(data_train, pred_training))
  grid_rf[i, kolom_testing] <- as.list(hitung_skor(data_test, pred_testing))

  # Pada daun, kedua ID simpul anak bernilai nol.
  jumlah_daun <- integer(model_rf$num.trees)
  for (j in seq_len(model_rf$num.trees)) {
    anak <- model_rf$forest$child.nodeIDs[[j]]
    jumlah_daun[j] <- sum(anak[[1]] == 0 & anak[[2]] == 0)
  }
  grid_rf$Median_Daun[i] <- median(jumlah_daun)
  if (i %% 10 == 0) message("Random Forest: ", i, "/", nrow(grid_rf))
}


# Urutkan grid dan bentuk ulang model Random_Forest terpilih
hasil_grid_rf <- ranking_grid(grid_rf)
best_rf <- hasil_grid_rf[1, ]
catat_tabel("Tabel_11_Top5_RF", head(hasil_grid_rf, 5)[c(
  "mtry", "num.trees", "min.node.size", "Rank_RMSE_m",
  "Rank_RMSLE_m", "Rank_MAPE_D", "Total_Peringkat"
)])
print(best_rf)

RFfit <- fit_rf(best_rf, importance = "permutation")
cf_rf_train <- predict(RFfit, data = data_train, num.threads = 1)$predictions
cf_rf_test <- predict(RFfit, data = data_test, num.threads = 1)$predictions

hasil_rf_train <- data_train
hasil_rf_test <- data_test
hasil_rf_train$correction_RF <- cf_rf_train
hasil_rf_test$correction_RF <- cf_rf_test
hasil_rf_train$m_RF <- data_train$m_RH * cf_rf_train
hasil_rf_test$m_RF <- data_test$m_RH * cf_rf_test
evaluasi_rf <- rbind(
  Training = hitung_skor(data_train, cf_rf_train),
  Testing = hitung_skor(data_test, cf_rf_test)
)
print(evaluasi_rf)
print(head(hasil_rf_test))

# Contoh prediksi laki-laki usia 20 tahun pada 2023
contoh_rf <- subset(hasil_rf_test, sex == "Male" & age == 20 & year == 2023)
stopifnot(nrow(contoh_rf) == 1)
semua_cf <- as.numeric(predict(RFfit, data = contoh_rf, predict.all = TRUE,
                               num.threads = 1)$predictions)
stopifnot(isTRUE(all.equal(mean(semua_cf), contoh_rf$correction_RF)))
prediksi_pohon <- data.frame(Pohon = seq_along(semua_cf), Faktor_Koreksi = semua_cf)
print(prediksi_pohon[c(1, nrow(prediksi_pohon)), ])
print(mean(semua_cf))
print(contoh_rf)

penting <- sort(RFfit$variable.importance)
feature_importance <- data.frame(Variabel = names(penting), Importance = as.numeric(penting))
print(feature_importance)
# Contoh awal, tengah, dan akhir periode testing pada kedua jenis kelamin.
contoh_rf_tabel <- ambil_observasi(hasil_rf_test, c(0, 70, 20), c(2009, 2016, 2023))
prediksi_contoh_rf <- predict(RFfit, data = contoh_rf_tabel, predict.all = TRUE,
                             num.threads = 1)$predictions
contoh_rf_tabel$Pohon_1 <- prediksi_contoh_rf[, 1]
contoh_rf_tabel$Pohon_Tengah <- prediksi_contoh_rf[, ceiling(RFfit$num.trees / 2)]
contoh_rf_tabel$Elipsis <- "..."
contoh_rf_tabel$Pohon_Terakhir <- prediksi_contoh_rf[, RFfit$num.trees]
contoh_rf_tabel$CF_Rata_rata <- rowMeans(prediksi_contoh_rf)
stopifnot(max(abs(contoh_rf_tabel$CF_Rata_rata - contoh_rf_tabel$correction_RF)) < 1e-12)
catat_tabel("Tabel_12_Prediksi_RF", contoh_rf_tabel[c(
  "Jenis_kelamin", "age", "year", "Pohon_1", "Elipsis", "Pohon_Terakhir", "CF_Rata_rata", "m_RF"
)])
catat_tabel("Tambahan_RF_Pohon_Tengah", contoh_rf_tabel[c(
  "Jenis_kelamin", "age", "year", "Pohon_1", "Pohon_Tengah",
  "Pohon_Terakhir", "CF_Rata_rata", "m_RF"
)])
catat_tabel("Tabel_13_Evaluasi_RF", tabel_metrik(evaluasi_rf))
cat("Jumlah prediksi semua pohon pada pengamatan contoh:", sum(semua_cf), "\n")
catat_tabel("Tambahan_Importance_RF", feature_importance)

# Simpan hasil Random_Forest
save(RFfit, formula_ml, hasil_grid_rf, best_rf, evaluasi_rf,
     hasil_rf_train, hasil_rf_test, file = file.path(folder_hasil, "Hasil_Random_Forest.RData"))
write_xlsx(
  list(Semua_Kombinasi = hasil_grid_rf,
       Ranking_RMSE = hasil_grid_rf[order(hasil_grid_rf$RMSE_m_testing), ],
       Ranking_RMSLE = hasil_grid_rf[order(hasil_grid_rf$RMSLE_m_testing), ],
       Ranking_MAPE = hasil_grid_rf[order(hasil_grid_rf$MAPE_D_testing), ],
       Hyperparameter_Terbaik = best_rf,
       Evaluasi = data.frame(Data = rownames(evaluasi_rf), evaluasi_rf, row.names = NULL),
       Hasil_Training = hasil_rf_train, Hasil_Testing = hasil_rf_test, Prediksi_Per_Pohon = prediksi_pohon, Feature_Importance = feature_importance),
  file.path(folder_hasil, "Hasil_Random_Forest.xlsx")
)
simpan_plot("Gambar_11_Boxplot_RMSE_RF.png", 9, 3.1, function() {
  boxplot_rmse(grid_rf, c("mtry", "num.trees", "min.node.size"), 1, 3)
})


# Struktur pohon Random Forest dan feature importance tambahan ----
nama_var <- c(age = "Usia", year = "Tahun", cohort = "Cohort")
gambar_pohon <- function(nomor, kedalaman = 4) {
  p <- treeInfo(RFfit, nomor)
  p$x <- p$y <- NA_real_
  p$label <- ""
  p$potong <- FALSE
  urutan <- 0L
  susun <- function(id, level) {
    i <- match(id, p$nodeID)
    p$y[i] <<- -level
    if (p$terminal[i] || level == kedalaman) {
      urutan <<- urutan + 1L
      p$x[i] <<- urutan
      p$potong[i] <<- !p$terminal[i]
      p$label[i] <<- if (p$terminal[i]) paste0("CF\n", angka(p$prediction[i], 6)) else "..."
    } else {
      kiri <- susun(p$leftChild[i], level + 1L)
      kanan <- susun(p$rightChild[i], level + 1L)
      p$x[i] <<- (kiri + kanan) / 2
      v <- p$splitvarName[i]
      if (v == "sex") {
        idx <- as.integer(strsplit(as.character(p$splitval[i]), ",", fixed = TRUE)[[1]])
        # splitval menyimpan kategori di kanan. Label menanyakan kategori kiri,
        # sehingga jawaban Ya konsisten di cabang kiri tanpa menukar cabang.
        kat <- levels(data_train$sex)[-idx]
        p$label[i] <<- paste(ifelse(kat == "Male", "Laki-laki", "Perempuan"), collapse = "/")
        p$label[i] <<- paste0(p$label[i], "?")
      } else {
        p$label[i] <<- paste0(nama_var[[v]], "\n\u2264 ", angka(as.numeric(p$splitval[i]), 1), "?")
      }
    }
    p$x[i]
  }
  susun(0L, 0L)
  plot.new()
  ruang <- if (nomor == 1) 0.55 else 1.1
  plot.window(c(1 - ruang, urutan + ruang), c(min(p$y, na.rm = TRUE) - 0.36, 0.68), xaxs = "i")
  text((urutan + 1)/2, 0.51, paste("Pohon ke-", nomor, sep = ""), font = 2, cex = 1.1)
  for (i in which(!is.na(p$x) & !p$potong & !p$terminal)) {
    anak <- match(c(p$leftChild[i], p$rightChild[i]), p$nodeID)
    jawaban <- c("Ya", "Tidak")
    for (j in 1:2) {
      y1 <- p$y[i] - 0.18
      y2 <- p$y[anak[j]] + 0.18
      x1 <- p$x[i]
      x2 <- p$x[anak[j]]
      segments(x1, y1, x2, y2, lwd = 0.8, col = "grey35")
      xm <- (x1 + x2) / 2
      ym <- (y1 + y2) / 2
      w <- strwidth(jawaban[j], cex = 0.91) / 2 + 0.03
      rect(xm-w, ym-0.075, xm+w, ym+0.075, col = "white", border = NA)
      text(xm, ym, jawaban[j], cex = 0.91)
    }
  }
  for (i in which(!is.na(p$x))) {
    if (!p$potong[i]) {
      l <- strsplit(p$label[i], "\n", fixed = TRUE)[[1]]
      w <- max(strwidth(l, cex = 1.03))/2 + if (nomor == 1) 0.075 else 0.08
      rect(p$x[i]-w, p$y[i]-0.18, p$x[i]+w, p$y[i]+0.18,
           col = if (p$terminal[i]) "grey94" else "white", border = "grey35")
    }
    text(p$x[i], p$y[i], p$label[i], cex = 1.03)
  }
  text((urutan + 1) / 2, min(p$y, na.rm = TRUE) - 0.25,
       paste("Prediksi pohon lengkap =", angka(semua_cf[nomor], 6)), cex = 0.78)
}
simpan_plot("Gambar_12_Pohon_RF.png", 10, 3.7, function() {
  layout(matrix(1:3, nrow = 1), widths = c(4.5, 0.5, 4))
  par(mar = rep(0.14, 4))
  gambar_pohon(1, kedalaman = 2)
  plot.new()
  text(0.5, 0.55, "...", cex = 1.45)
  gambar_pohon(RFfit$num.trees, kedalaman = 4)
})

# Grafik feature importance untuk laporan TA.
simpan_plot("Tambahan_Importance_RF.png", 7.2, 3.5, function() {
  par(mar = c(4.1, 7.2, 0.7, 1.2), las = 1)
  label <- c(nama_var, sex = "Jenis kelamin")
  nilai <- penting * 1e4
  posisi <- barplot(nilai, horiz = TRUE, names.arg = label[names(penting)],
                    col = "grey80", xlim = c(min(0, nilai), max(nilai) * 1.25),
                    xlab = "Kenaikan MSE faktor koreksi (satuan 0,0001)")
  text(nilai, posisi, angka(nilai, 3), pos = ifelse(nilai < 0, 2, 4), cex = 0.85)
})


# 4.7 Pemodelan faktor koreksi Gradient Boosting ----
grid_gb <- expand.grid(
  shrinkage = c(0.001, 0.01, 0.05, 0.1),
  n.trees = c(50, 100, 150, 300, 500),
  interaction.depth = c(2, 4, 6, 8),
  KEEP.OUT.ATTRS = FALSE
)
fit_gb <- function(p, jumlah_pohon) {
  set.seed(seed)
  gbm(formula_ml, data = data_train, distribution = "gaussian",
      shrinkage = p$shrinkage, interaction.depth = p$interaction.depth,
      n.trees = jumlah_pohon, n.minobsinnode = 10,
      bag.fraction = 1, train.fraction = 1, cv.folds = 0, verbose = FALSE)
}

# Untuk tiap pasangan shrinkage dan depth, latih 500 pohon sekali.
# Prediksi diambil setelah 50, 100, 150, 300, dan 500 pohon.
kelompok_gb <- unique(grid_gb[c("shrinkage", "interaction.depth")])
for (i in seq_len(nrow(kelompok_gb))) {
  p <- kelompok_gb[i, ]
  baris <- which(grid_gb$shrinkage == p$shrinkage &
                    grid_gb$interaction.depth == p$interaction.depth)
  jumlah_pohon <- grid_gb$n.trees[baris]
  model_gb <- fit_gb(p, max(jumlah_pohon))
  pred_training <- predict(model_gb, newdata = data_train, n.trees = jumlah_pohon, type = "response")
  pred_testing <- predict(model_gb, newdata = data_test, n.trees = jumlah_pohon, type = "response")
  for (j in seq_along(baris)) {
    grid_gb[baris[j], kolom_training] <- as.list(hitung_skor(data_train, pred_training[, j]))
    grid_gb[baris[j], kolom_testing] <- as.list(hitung_skor(data_test, pred_testing[, j]))
  }
  message("Gradient Boosting: ", i, "/", nrow(kelompok_gb), " kelompok")
}


# Urutkan grid dan bentuk ulang model Gradient_Boosting terpilih
hasil_grid_gb <- ranking_grid(grid_gb)
best_gb <- hasil_grid_gb[1, ]
print(best_gb)

GBfit <- fit_gb(best_gb, best_gb$n.trees)
cf_gb_train <- predict(GBfit, newdata = data_train, n.trees = best_gb$n.trees, type = "response")
cf_gb_test <- predict(GBfit, newdata = data_test, n.trees = best_gb$n.trees, type = "response")

hasil_gb_train <- data_train
hasil_gb_test <- data_test
hasil_gb_train$correction_GB <- cf_gb_train
hasil_gb_test$correction_GB <- cf_gb_test
hasil_gb_train$m_GB <- data_train$m_RH * cf_gb_train
hasil_gb_test$m_GB <- data_test$m_RH * cf_gb_test
evaluasi_gb <- rbind(
  Training = hitung_skor(data_train, cf_gb_train),
  Testing = hitung_skor(data_test, cf_gb_test)
)
print(evaluasi_gb)
print(head(hasil_gb_test))

# Perubahan MSE training dan prediksi contoh untuk setiap iterasi GB
iterasi <- 0:GBfit$n.trees
mse <- c(mean((data_train$correction - GBfit$initF)^2), GBfit$train.error)
contoh_gb <- subset(hasil_gb_test, sex == "Male" & age == 20 & year == 2023)
gb_contoh <- c(GBfit$initF, as.numeric(predict(GBfit, contoh_gb, n.trees = iterasi[-1])))
hasil_iterasi_gb <- data.frame(Iterasi = iterasi, MSE_Training = mse,
                               Prediksi_CF_Contoh = gb_contoh)
print(head(hasil_iterasi_gb))
print(tail(hasil_iterasi_gb))
# Tambahan TA: kontribusi pohon pada pengamatan contoh.
contoh_gb_tabel <- ambil_observasi(hasil_gb_test, c(0, 70, 20), c(2009, 2016, 2023))
contoh_gb_iterasi <- subset(contoh_gb_tabel, age == 20 & year == 2023)
contoh_iterasi_gb <- data.frame()
for (i in seq_len(nrow(contoh_gb_iterasi))) {
  nilai <- c(GBfit$initF, as.numeric(predict(
    GBfit, newdata = contoh_gb_iterasi[i, ], n.trees = iterasi[-1], type = "response"
  )))
  contoh_iterasi_gb <- rbind(contoh_iterasi_gb, data.frame(
    Jenis_kelamin = contoh_gb_iterasi$Jenis_kelamin[i],
    Iterasi = iterasi, Prediksi_sebelum = c(NA_real_, head(nilai, -1)),
    Kontribusi_pohon = c(NA_real_, diff(nilai)), Prediksi_setelah = nilai
  ))
}
nomor_pohon_ringkas <- unique(c(0, head(iterasi[-1], 5), tail(iterasi[-1], 5)))
hasil_iterasi_pilihan <- subset(contoh_iterasi_gb, Iterasi %in% nomor_pohon_ringkas)
catat_tabel("Tambahan_Iterasi_GB_L", subset(hasil_iterasi_pilihan, Jenis_kelamin == "Laki-laki"))
# Pada total peringkat yang sama, tabel mengikuti urutan depth dan jumlah pohon.
# Pengurutan ini hanya untuk tampilan, bukan untuk pemilihan best_gb.
tampilan_grid_gb <- hasil_grid_gb[order(hasil_grid_gb$Total_Peringkat,
  hasil_grid_gb$interaction.depth, hasil_grid_gb$n.trees, hasil_grid_gb$shrinkage), ]
catat_tabel("Tabel_14_Top5_GB", head(tampilan_grid_gb, 5)[c(
  "shrinkage", "n.trees", "interaction.depth", "Rank_RMSE_m",
  "Rank_RMSLE_m", "Rank_MAPE_D", "Total_Peringkat"
)])
catat_tabel("Tambahan_Iterasi_GB_LP", hasil_iterasi_pilihan)

# Nilai rata-rata residual di daun sebelum dikalikan shrinkage.
pohon_1_gb <- pretty.gbm.tree(GBfit, i.tree = 1)
pohon_2_gb <- pretty.gbm.tree(GBfit, i.tree = 2)
print(pohon_1_gb)
print(pohon_2_gb)
cat("Rata-rata residual contoh pohon 1 dan 2:",
    diff(gb_contoh[1:3]) / best_gb$shrinkage, "\n")
catat_tabel("Tabel_15_Prediksi_GB", contoh_gb_tabel[c(
  "Jenis_kelamin", "age", "year", "correction_GB", "m_RH", "m_GB"
)])
catat_tabel("Tabel_16_Evaluasi_GB", tabel_metrik(evaluasi_gb))
catat_tabel("Tambahan_MSE_GB", hasil_iterasi_gb)

# Simpan hasil Gradient_Boosting
save(GBfit, formula_ml, hasil_grid_gb, best_gb, evaluasi_gb,
     hasil_gb_train, hasil_gb_test, file = file.path(folder_hasil, "Hasil_Gradient_Boosting.RData"))
write_xlsx(
  list(Semua_Kombinasi = hasil_grid_gb,
       Ranking_RMSE = hasil_grid_gb[order(hasil_grid_gb$RMSE_m_testing), ],
       Ranking_RMSLE = hasil_grid_gb[order(hasil_grid_gb$RMSLE_m_testing), ],
       Ranking_MAPE = hasil_grid_gb[order(hasil_grid_gb$MAPE_D_testing), ],
       Hyperparameter_Terbaik = best_gb,
       Evaluasi = data.frame(Data = rownames(evaluasi_gb), evaluasi_gb, row.names = NULL),
       Hasil_Training = hasil_gb_train, Hasil_Testing = hasil_gb_test, Per_Iterasi = hasil_iterasi_gb,
       Iterasi_Contoh_LP = contoh_iterasi_gb),
  file.path(folder_hasil, "Hasil_Gradient_Boosting.xlsx")
)
simpan_plot("Gambar_13_Boxplot_RMSE_GB.png", 9, 3.1, function() {
  boxplot_rmse(grid_gb, c("shrinkage", "n.trees", "interaction.depth"), 1, 3)
})

simpan_plot("Gambar_15_MSE_Iterasi_GB.png", 7.2, 3.5, function() {
  par(mar = c(4, 5.9, 0.8, 1.1), mgp = c(2.5, 0.65, 0), las = 1)
  tick <- pretty(range(mse), n = 5)
  plot(iterasi, mse, type = "l", lwd = 1.6, ylim = range(c(tick, mse)),
       xlab = "Iterasi (jumlah pohon)", ylab = "", yaxt = "n")
  axis(2, at = tick, labels = angka(tick, 6), cex.axis = 0.85)
  mtext("MSE faktor koreksi (training)", side = 2, line = 4.35, las = 0)
  ujung <- c(1L, length(mse))
  points(iterasi[ujung], mse[ujung], pch = 19, cex = 0.8)
  text(iterasi[ujung], mse[ujung], angka(mse[ujung], 9), pos = c(4, 2), cex = 0.85)
})

# Ilustrasi pohon pertama dan terakhir Gradient Boosting ----
# Prediction pada daun sudah dikalikan shrinkage oleh gbm.
# Cabang khusus nilai hilang tidak digambar karena prediktor di sini lengkap.
gambar_pohon_gb <- function(nomor) {
  pohon <- pretty.gbm.tree(GBfit, i.tree = nomor)
  pohon$x <- pohon$tingkat <- NA_real_
  pohon$label <- ""
  urutan <- 0L
  nama_variabel <- c(sex = "Jenis kelamin", age = "Usia", year = "Tahun", cohort = "Cohort")
  susun <- function(i, tingkat) {
    pohon$tingkat[i] <<- tingkat
    if (pohon$SplitVar[i] == -1) {
      urutan <<- urutan + 1L
      pohon$x[i] <<- urutan
      pohon$label[i] <<- paste0(
        "n = ", pohon$Weight[i], "\n",
        ifelse(pohon$Prediction[i] >= 0, "+", ""), angka(pohon$Prediction[i], 9)
      )
    } else {
      kiri <- susun(pohon$LeftNode[i] + 1L, tingkat + 1L)
      kanan <- susun(pohon$RightNode[i] + 1L, tingkat + 1L)
      pohon$x[i] <<- (kiri + kanan) / 2
      indeks <- pohon$SplitVar[i] + 1L
      variabel <- GBfit$var.names[indeks]
      batas_split <- pohon$SplitCodePred[i]
      if (variabel == "sex") {
        level_kiri <- GBfit$var.levels[[indeks]][GBfit$c.splits[[batas_split + 1L]] == -1]
        kategori <- ifelse(level_kiri == "Male", "Laki-laki", "Perempuan")
        pohon$label[i] <<- paste0(paste(kategori, collapse = " / "), "?")
      } else {
        pohon$label[i] <<- paste0(nama_variabel[[variabel]], " < ", angka(batas_split, 1), "?")
      }
    }
    pohon$x[i]
  }
  susun(1L, 0L)
  tampil <- which(!is.na(pohon$x))
  kedalaman <- max(pohon$tingkat[tampil])
  plot.new()
  plot.window(c(0.35, urutan + 0.65), c(-kedalaman - 0.75, 0.85), xaxs = "i")
  text((urutan + 1) / 2, 0.62, paste0("Pohon ke-", nomor), font = 2)
  for (i in tampil[pohon$SplitVar[tampil] >= 0]) {
    anak <- c(pohon$LeftNode[i], pohon$RightNode[i]) + 1L
    for (j in 1:2) {
      x <- pohon$x[i]
      y <- -pohon$tingkat[i]
      xa <- pohon$x[anak[j]]
      ya <- -pohon$tingkat[anak[j]]
      segments(x, y - 0.17, xa, ya + 0.17, col = "grey40")
      jawaban <- c("Ya", "Tidak")[j]
      tengah <- (x + xa) / 2
      tinggi <- (y + ya) / 2
      lebar <- strwidth(jawaban, cex = 0.8) / 2 + 0.045
      rect(tengah - lebar, tinggi - 0.07, tengah + lebar, tinggi + 0.07,
           border = NA, col = "white")
      text(tengah, tinggi, jawaban, cex = 0.8)
    }
  }
  for (i in tampil) {
    label <- strsplit(pohon$label[i], "\n", fixed = TRUE)[[1]]
    w <- max(strwidth(label, cex = 0.87)) / 2 + 0.085
    x <- pohon$x[i]
    y <- -pohon$tingkat[i]
    rect(x - w, y - 0.17, x + w, y + 0.17, border = "grey35",
         col = if (pohon$SplitVar[i] < 0) "grey93" else "white")
    text(x, y, pohon$label[i], cex = 0.87)
  }
}
simpan_plot("Gambar_14_Pohon_GB.png", 9, 4.1, function() {
  par(mfrow = c(1, 2), mar = rep(0.25, 4), oma = c(1.4, 0, 0, 0))
  gambar_pohon_gb(1)
  gambar_pohon_gb(GBfit$n.trees)
  mtext("Angka pada daun adalah perubahan prediksi faktor koreksi setelah shrinkage.",
        side = 1, outer = TRUE, line = 0.2, cex = 0.9)
})


# Gabungkan CDR hasil model untuk evaluasi ----
hasil_train <- data_train
hasil_test <- data_test
hasil_train$m_DT <- hasil_dt_train$m_DT
hasil_train$m_RF <- hasil_rf_train$m_RF
hasil_train$m_GB <- hasil_gb_train$m_GB
hasil_test$m_DT <- hasil_dt_test$m_DT
hasil_test$m_RF <- hasil_rf_test$m_RF
hasil_test$m_GB <- hasil_gb_test$m_GB

peringkat_grid <- list(DT = hasil_grid_dt, RF = hasil_grid_rf, GB = hasil_grid_gb)
best <- list(DT = best_dt, RF = best_rf, GB = best_gb)

# Hitung metrik dan ranking gabungan untuk empat model ----
nama_model <- c("RH", "RH + Decision Tree", "RH + Random Forest", "RH + Gradient Boosting")
cf_train <- list(rep(1, nrow(data_train)), cf_dt_train, cf_rf_train, cf_gb_train)
cf_test <- list(rep(1, nrow(data_test)), cf_dt_test, cf_rf_test, cf_gb_test)
evaluasi_train <- data.frame(Model = nama_model, RMSE = NA_real_, RMSLE = NA_real_, MAPE = NA_real_)
evaluasi_test <- evaluasi_train
kolom <- c("RMSE_m", "RMSLE_m", "MAPE_D")
for (i in seq_along(nama_model)) {
  skor_training <- hitung_skor(data_train, cf_train[[i]])[kolom]
  skor_testing <- hitung_skor(data_test, cf_test[[i]])[kolom]
  evaluasi_train[i, c("RMSE", "RMSLE", "MAPE")] <- as.list(skor_training)
  evaluasi_test[i, c("RMSE", "RMSLE", "MAPE")] <- as.list(skor_testing)
  if (i > 1) {
    pilihan <- best[[i - 1]]
    stopifnot(isTRUE(all.equal(unname(skor_training),
      unlist(pilihan[paste0(kolom, "_training")], use.names = FALSE), tolerance = 1e-10)),
      isTRUE(all.equal(unname(skor_testing),
      unlist(pilihan[paste0(kolom, "_testing")], use.names = FALSE), tolerance = 1e-10)))
  }
}
evaluasi_test$Rank_RMSE <- rank(evaluasi_test$RMSE, ties.method = "min")
evaluasi_test$Rank_RMSLE <- rank(evaluasi_test$RMSLE, ties.method = "min")
evaluasi_test$Rank_MAPE <- rank(evaluasi_test$MAPE, ties.method = "min")
evaluasi_test$Total_Peringkat <- with(evaluasi_test, Rank_RMSE + Rank_RMSLE + Rank_MAPE)
evaluasi_test <- evaluasi_test[order(evaluasi_test$Total_Peringkat, evaluasi_test$RMSE), ]


print(evaluasi_train, row.names = FALSE)
print(evaluasi_test, row.names = FALSE)

# CDR dan perubahan relatif pada periode testing ----
hasil_test$rel_DT <- 100 * (hasil_test$m_DT / hasil_test$m_RH - 1)
hasil_test$rel_RF <- 100 * (hasil_test$m_RF / hasil_test$m_RH - 1)
hasil_test$rel_GB <- 100 * (hasil_test$m_GB / hasil_test$m_RH - 1)
observasi <- data.frame(
  sex = rep(c("Male", "Female"), each = 3),
  age = c(0, 20, 70, 0, 20, 70),
  year = c(2009, 2023, 2021, 2009, 2023, 2021)
)
contoh_cdr <- merge(observasi, hasil_test, sort = FALSE)
urutan_kelamin <- match(contoh_cdr$sex, levels(data_test$sex))
contoh_cdr <- contoh_cdr[order(urutan_kelamin, contoh_cdr$age),
                        c("sex", "age", "year", "cohort", "m_actual", "m_RH",
                          "m_DT", "m_RF", "m_GB", "rel_DT", "rel_RF", "rel_GB")]
print(contoh_cdr)

# Simpan ringkasan evaluasi, contoh observasi, dan seluruh CDR per baris
hasil_ta <- list(
  data_ml = data_ml, rh = hasil_rh,
  train = hasil_train, test = hasil_test,
  grids = peringkat_grid,
  best = best, models = list(DT = DTfit, RF = RFfit, GB = GBfit),
  evaluasi_train = evaluasi_train, evaluasi_test = evaluasi_test,
  seed = seed, session = sessionInfo()
)
saveRDS(hasil_ta, file.path(folder_hasil, "Hasil_Model_TA.rds"))
save(hasil_train, hasil_test, contoh_cdr, evaluasi_train, evaluasi_test,
     best_dt, best_rf, best_gb, file = file.path(folder_hasil, "Hasil_Evaluasi_Model.RData"))
write_xlsx(
  list(Perbandingan_Testing = evaluasi_test, Evaluasi_Training = evaluasi_train,
       Best_DT = best_dt, Best_RF = best_rf, Best_GB = best_gb,
       Grid_DT = hasil_grid_dt, Grid_RF = hasil_grid_rf, Grid_GB = hasil_grid_gb,
       Contoh_Observasi = contoh_cdr, CDR_Training = hasil_train, CDR_Testing = hasil_test),
  file.path(folder_hasil, "Grid_dan_Perbandingan_Model.xlsx")
)
write.csv2(contoh_cdr, file.path(folder_hasil, "Contoh_Observasi_CDR.csv"), row.names = FALSE)


# 4.8 CDR aktual dan hasil model pada data testing ----
nama_cdr <- c("Aktual", "RH", "RH + DT", "RH + RF", "RH + GB")
kolom_cdr <- c("m_actual", "m_RH", "m_DT", "m_RF", "m_GB")
batas_cdr <- range(as.matrix(hasil_test[kolom_cdr]))

# Satu permukaan: baris matriks adalah tahun dan kolomnya usia.
gambar_permukaan_cdr <- function(data, kelamin, kolom, label, batas) {
  x <- data[data$sex == kelamin, ]
  tahun_plot <- sort(unique(x$year))
  usia_plot <- sort(unique(x$age))
  stopifnot(!anyDuplicated(x[c("year", "age")]))
  z <- matrix(NA_real_, nrow = length(tahun_plot), ncol = length(usia_plot))
  posisi <- cbind(match(x$year, tahun_plot), match(x$age, usia_plot))
  z[posisi] <- x[[kolom]]
  stopifnot(all(is.finite(z)))
  warna <- rep(hcl.colors(length(usia_plot) - 1, "Plasma", rev = TRUE),
               each = length(tahun_plot) - 1)
  persp(tahun_plot, usia_plot, z, zlim = batas, theta = 40, phi = 25,
        expand = 0.65, ticktype = "detailed", nticks = 4, col = warna,
        border = "grey55", lwd = 0.22, shade = 0.15, xlab = "Tahun",
        ylab = "Usia", zlab = "CDR", cex.axis = 0.72, cex.lab = 0.92)
  mtext(label, side = 3, line = 0.15, font = 2)
}

for (i in seq_along(kelamin_data)) {
  kelamin <- kelamin_data[i]
  nama_png <- sprintf("Gambar_%02d_CDR_Testing_3D_%s.png", 15 + i, kelamin)
  simpan_plot(nama_png, 11, 7.3, function() {
    par(mfrow = c(2, 3), mar = c(1.2, 1.3, 1.6, 0.9))
    for (j in seq_along(kolom_cdr)) {
      gambar_permukaan_cdr(hasil_test, kelamin, kolom_cdr[j], nama_cdr[j], batas_cdr)
    }
  })
}
contoh_puncak <- ambil_observasi(hasil_test, 100, 2020)
contoh_puncak$Estimasi_Terendah <- apply(contoh_puncak[kolom_cdr[-1]], 1, min)
contoh_puncak$Estimasi_Tertinggi <- apply(contoh_puncak[kolom_cdr[-1]], 1, max)
catat_tabel("Tambahan_CDR_Usia_100_2020", contoh_puncak[c(
  "Jenis_kelamin", "age", "year", kolom_cdr, "Estimasi_Terendah", "Estimasi_Tertinggi"
)])

# 4.8.1 Scatterplot per metode, enam panel periode testing (2 kolom x 3 baris).


data_plot <- hasil_test


awal_periode <- c(2009, 2012, 2014, 2017, 2019, 2022)
akhir_periode <- c(2011, 2013, 2016, 2018, 2021, 2023)
label_periode <- paste0(awal_periode, "\u2013", akhir_periode)

data_plot$periode <- cut(
  data_plot$year,
  breaks = c(2008, akhir_periode),
  labels = label_periode
)
data_plot$tahun_panel <- factor(
  data_plot$year - awal_periode[as.integer(data_plot$periode)] + 1,
  levels = 1:3,
  labels = c("Pertama", "Kedua", "Ketiga")
)
data_plot$jenis_kelamin <- factor(
  data_plot$sex,
  levels = c("Male", "Female"),
  labels = c("Laki-laki", "Perempuan")
)

kolom_model <- c("m_RH", "m_DT", "m_RF", "m_GB")
nama_model <- c("RH", "RH + DT", "RH + RF", "RH + GB")
model_lengkap <- c("RH", "RH + Decision Tree", "RH + Random Forest", "RH + Gradient Boosting")
indeks_model_terpilih <- match(evaluasi_test$Model[1], model_lengkap)
stopifnot(!is.na(indeks_model_terpilih))
batas_atas <- ceiling(10 * max(as.matrix(data_plot[c("m_actual", kolom_model)]))) / 10
titik_sumbu <- seq(0, batas_atas, by = 0.2)
label_sumbu <- sub("\\.", ",", format(titik_sumbu, trim = TRUE))
label_sumbu[1] <- "0"

stopifnot(
  nrow(data_plot) == 3030,
  all(table(data_plot$periode) > 0),
  !anyNA(data_plot$jenis_kelamin)
)

for (i in seq_along(kolom_model)) {
  data_plot$prediksi <- data_plot[[kolom_model[i]]]

  grafik <- ggplot(
    data_plot,
    aes(m_actual, prediksi, colour = tahun_panel, shape = jenis_kelamin)
  ) +
    geom_point(size = 0.83, alpha = 0.52) +
    geom_abline(
      slope = 1, intercept = 0, linetype = "dashed",
      colour = "grey35", linewidth = 0.4
    ) +
    facet_wrap(~ periode, ncol = 2, nrow = 3) +
    scale_x_continuous(breaks = titik_sumbu, labels = label_sumbu) +
    scale_y_continuous(breaks = titik_sumbu, labels = label_sumbu) +
    scale_colour_manual(values = c("#17649F", "#BC4029", "#206D4E")) +
    scale_shape_manual(values = c(16, 17)) +
    coord_fixed(xlim = c(0, batas_atas), ylim = c(0, batas_atas)) +
    labs(
      x = "CDR aktual",
      y = paste("CDR hasil", nama_model[i]),
      colour = "Tahun dalam panel",
      shape = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold")
    )

  titik_plot <- ggplot_build(grafik)$data[[1]]
  stopifnot(nrow(titik_plot) == 3030, length(unique(titik_plot$PANEL)) == 6)

  nama_scatter <- if (i == indeks_model_terpilih) {
    "Gambar_20_Scatter_CDR_Model_Terpilih.png"
  } else {
    paste0("Tambahan_Scatter_CDR_", kolom_model[i], ".png")
  }
  simpan_ggplot(grafik, nama_scatter, 7.5, 10.6)
}

# Diagnostik tambahan menurut tahun dan besar CDR.
batas_bawah <- quantile(hasil_test$m_actual, 0.25)
batas_atas <- quantile(hasil_test$m_actual, 0.75)
diagnostik_scatter <- data.frame()
skor_tahunan <- data.frame()
for (i in seq_along(kolom_model)) {
  selisih <- hasil_test[[kolom_model[i]]] - hasil_test$m_actual
  persen_absolut <- 100 * abs(selisih / hasil_test$m_actual)
  skor <- aggregate(
    cbind(MAPE = persen_absolut, MSE = selisih^2),
    by = list(Tahun = hasil_test$year), FUN = mean
  )
  skor$RMSE <- sqrt(skor$MSE)
  skor$Model <- nama_model[i]
  skor_tahunan <- rbind(skor_tahunan, skor)
  diagnostik_scatter <- rbind(diagnostik_scatter, data.frame(
    Model = nama_model[i],
    MAPE_Kuartil_Bawah = mean(persen_absolut[hasil_test$m_actual <= batas_bawah]),
    MAPE_Kuartil_Atas = mean(persen_absolut[hasil_test$m_actual > batas_atas]),
    Tahun_MAPE_Terendah = skor$Tahun[which.min(skor$MAPE)], MAPE_Terendah = min(skor$MAPE),
    Tahun_RMSE_Terendah = skor$Tahun[which.min(skor$RMSE)], RMSE_Terendah = min(skor$RMSE)
  ))
}
catat_tabel("Tambahan_Diagnostik_Scatter", diagnostik_scatter)
tabel_laporan$Tambahan_Skor_Tahunan <- skor_tahunan

# Perbandingan akhir memakai usia 70 tahun pada 2021.
# Tabel contoh masing-masing metode sebelumnya memakai usia 70 pada 2016.
contoh_perbandingan <- ambil_observasi(hasil_test, c(0, 20, 70), c(2009, 2023, 2021))
catat_tabel("Tambahan_CDR_Semua_Model", contoh_perbandingan[c(
  "Jenis_kelamin", "age", "year", kolom_cdr
)])
catat_tabel("Tabel_17_Perubahan_Relatif", contoh_perbandingan[c(
  "Jenis_kelamin", "age", "year", "rel_DT", "rel_RF", "rel_GB"
)])
print(subset(contoh_perbandingan, sex == "Male" & age == 20 & year == 2023),
      digits = 11, row.names = FALSE)

# 4.8.2 Distribusi perubahan relatif terhadap RH.
d <- hasil_test
d$Jenis_kelamin <- factor(d$sex, kelamin_data, label_kelamin)
kolom_rel <- c("rel_DT", "rel_RF", "rel_GB")
rel <- data.frame()
rentang_rel <- data.frame()
for (i in seq_along(kolom_rel)) {
  nilai <- d[[kolom_rel[i]]]
  rel <- rbind(rel, data.frame(year = d$year, age = d$age,
    Jenis_kelamin = d$Jenis_kelamin, Model = nama_cdr[i + 2], Nilai = nilai))
  rentang_rel <- rbind(rentang_rel, data.frame(
    Model = nama_cdr[i + 2], Minimum = min(nilai), Maksimum = max(nilai),
    Menurun = sum(nilai < 0), Meningkat = sum(nilai > 0)
  ))
}
rel$Model <- factor(rel$Model, levels = nama_cdr[3:5])
catat_tabel("Tambahan_Rentang_Perubahan", rentang_rel)


tema_heatmap <- theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), strip.text = element_text(face = "bold", size = 10),
        strip.text.y = element_text(angle = 0),
        panel.spacing = grid::unit(0.11, "in"), legend.position = "right",
        plot.margin = margin(5, 8, 4, 3))
heatmap <- function(x) {
  ggplot(x, aes(year, age, fill = Nilai)) + geom_raster() +
    facet_grid(Model ~ Jenis_kelamin) +
    scale_x_continuous(breaks = c(2009, 2013, 2017, 2021, 2023), expand = c(0, 0)) +
    scale_y_continuous(breaks = c(0, 50, 100), expand = c(0, 0)) +
    labs(x = "Tahun", y = "Usia (tahun)") + tema_heatmap
}
batas <- ceiling(max(abs(rel$Nilai)))
# Perbanyak gradasi di sekitar nol agar perubahan kecil juga terlihat.
batas <- max(batas, 2)
titik_warna <- c(-batas, -1, -0.42, -0.34, 0, 0.34, 0.42, 1, batas)
palet_relatif <- c("#67001F", "#9D1634", "#D94841", "#F7B5A3", "#FFFFFF",
                  "#ABD4E6", "#408AB6", "#2166AC", "#053061")
grafik_heatmap_relatif <- heatmap(rel) +
  scale_fill_gradientn(
    colours = palet_relatif,
    values = (titik_warna + batas) / (2 * batas),
    limits = c(-batas, batas),
    labels = function(x) format(x, trim = TRUE, decimal.mark = ","),
    name = "Perubahan\nrelatif (%)",
    guide = guide_colourbar(nbin = 500)
  ) +
  theme(panel.spacing.x = grid::unit(0.28, "in"))
simpan_ggplot(grafik_heatmap_relatif, "Gambar_18_Heatmap_Perubahan_Relatif.png", 8, 4.9)


# 4.9 Evaluasi gabungan untuk laki-laki dan perempuan ----
# Semua skor memakai seluruh pengamatan tiap periode secara langsung.
nama_pendek <- setNames(c("RH", "RH + DT", "RH + RF", "RH + GB"),
                        c("RH", "RH + Decision Tree", "RH + Random Forest",
                          "RH + Gradient Boosting"))
tabel_train <- evaluasi_train
tabel_test <- evaluasi_test
tabel_train$Model <- unname(nama_pendek[tabel_train$Model])
tabel_test$Model <- unname(nama_pendek[tabel_test$Model])
catat_tabel("Tabel_18_Training_Gabungan", tabel_train)
catat_tabel("Tabel_19_Testing_Gabungan", tabel_test)

# Penurunan relatif tiap metrik terhadap RH. MAPE juga tersedia dalam poin persentase.
pembanding_rh <- tabel_test[tabel_test$Model == "RH", ]
perbaikan <- data.frame(
  Model = tabel_test$Model,
  Penurunan_RMSE_persen = 100 * (1 - tabel_test$RMSE / pembanding_rh$RMSE),
  Penurunan_RMSLE_persen = 100 * (1 - tabel_test$RMSLE / pembanding_rh$RMSLE),
  Penurunan_MAPE_persen = 100 * (1 - tabel_test$MAPE / pembanding_rh$MAPE),
  Penurunan_MAPE_poin = pembanding_rh$MAPE - tabel_test$MAPE
)
catat_tabel("Tambahan_Perbaikan_terhadap_RH", perbaikan)


model <- c("RH", "RH + DT", "RH + RF", "RH + GB")
metrik <- c("RMSE", "RMSLE", "MAPE")
gabungan <- data.frame()
for (i in seq_along(metrik)) {
  gabungan <- rbind(
    gabungan,
    data.frame(Periode = "Training", Model = nama_pendek[evaluasi_train$Model],
               Metrik = metrik[i], Skor = evaluasi_train[[metrik[i]]]),
    data.frame(Periode = "Testing", Model = nama_pendek[evaluasi_test$Model],
               Metrik = metrik[i], Skor = evaluasi_test[[metrik[i]]])
  )
}
gabungan$Periode <- factor(gabungan$Periode, c("Training", "Testing"))
gabungan$Metrik <- factor(gabungan$Metrik, metrik)
gabungan$Model <- factor(gabungan$Model, rev(model))
gabungan$Label <- ifelse(
  gabungan$Metrik == "MAPE",
  paste0(formatC(gabungan$Skor, format = "f", digits = 2, decimal.mark = ","), "%"),
  formatC(gabungan$Skor, format = "f", digits = 5, decimal.mark = ",")
)

grafik <- ggplot(gabungan, aes(Skor, Model, fill = Model)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = Label), hjust = -0.12, size = 3) +
  facet_grid(Periode ~ Metrik, scales = "free_x") +
  scale_fill_manual(
    values = setNames(c("#646F7A", "#1B7B7A", "#285D9F", "#A75022"), model),
    guide = "none"
  ) +
  scale_x_continuous(
    n.breaks = 3,
    expand = expansion(mult = c(0, 0.29)),
    labels = scales::label_number(decimal.mark = ",")
  ) +
  labs(x = "Nilai metrik", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold"),
    panel.spacing.x = grid::unit(0.24, "in")
  )

simpan_ggplot(grafik, "Gambar_19_Evaluasi_Gabungan.png", 8.6, 4.1)


# Tabel hyperparameter diambil dari grid yang benar-benar diuji.
ringkasan_grid <- data.frame()
for (metode in names(peringkat_grid)) {
  grid <- peringkat_grid[[metode]]
  parameter <- switch(metode,
    DT = c("cp", "minsplit", "maxdepth", "minbucket"),
    RF = c("mtry", "num.trees", "min.node.size"),
    GB = c("shrinkage", "n.trees", "interaction.depth")
  )
  for (nama in parameter) {
    nilai <- format(sort(unique(grid[[nama]])), scientific = FALSE,
                    trim = TRUE, decimal.mark = ",", drop0trailing = TRUE)
    ringkasan_grid <- rbind(ringkasan_grid, data.frame(
      Metode = metode, Hyperparameter = nama,
      Nilai = paste(nilai, collapse = if (nama == "cp") "; " else ", "),
      Jumlah_Kombinasi = nrow(grid)
    ))
  }
}
catat_tabel("Grid_Hyperparameter", ringkasan_grid)

# Susun lembar utama sesuai nomor tabel paper.
nama_tabel <- names(tabel_laporan)
tabel_paper <- sort(nama_tabel[startsWith(nama_tabel, "Tabel_")])
urutan_tabel <- c("Grid_Hyperparameter", tabel_paper)
tabel_laporan <- tabel_laporan[c(urutan_tabel, setdiff(nama_tabel, urutan_tabel))]
write_xlsx(tabel_laporan, file.path(folder_hasil, "Tabel_dan_Contoh_Bab_IV.xlsx"))
save(tabel_laporan, file = file.path(folder_hasil, "Tabel_dan_Contoh_Bab_IV.RData"))
cat("\nSelesai. Folder hasil:", normalizePath(folder_hasil), "\n")
