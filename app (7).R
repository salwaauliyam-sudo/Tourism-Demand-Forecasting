library(shiny)
library(plotly)
library(DT)
library(bslib)

# ---- 1. DATA ------------------------------------------------
source("data_jurnal_pariwisata.R", local = TRUE, encoding = "UTF-8")

bulan <- function(y, m) {
  mm  <- match(m, month.abb)
  out <- rep(as.Date(NA), length(mm))
  ok  <- !is.na(mm) & !is.na(y)
  out[ok] <- as.Date(sprintf("%04d-%02d-01", as.integer(y[ok]), mm[ok]))
  out
}

d1 <- intern1_thailand_hw;       d1$Tanggal <- bulan(d1$Year, d1$Month)
d2 <- intern2_singapore_sarima;  d2$Tanggal <- bulan(d2$Year, d2$Month)
d3 <- intern3_india_fta
d4 <- intern4_singapore_arfima;  d4$Tanggal <- bulan(d4$Year, d4$Month)
d5 <- intern5_eu27_combined

l1 <- lokal1_selecta_winters;    l1$Tanggal <- bulan(l1$Year, l1$Month)
l2 <- lokal2_watu_dodol
l2_tahunan <- l2[l2$Record_Type == "Annual_Summary", ]
l2_tahunan$Tahun <- as.integer(l2_tahunan$Period)
l2_bulanan <- l2[l2$Record_Type == "Monthly_Forecast", ]
l2_bulanan$Tanggal <- bulan(l2_bulanan$Year, l2_bulanan$Month)
l3 <- lokal3_kaltim_arima;       l3$Tanggal <- bulan(l3$Year, l3$Month)
l4 <- lokal4_museum_fts;         l4$Tanggal <- bulan(l4$Year, l4$Month)
l5 <- lokal5_wisman_brown

daftar_df <- list(
  intern1 = d1, intern2 = d2, intern3 = d3, intern4 = d4, intern5 = d5,
  lokal1 = l1, lokal2 = l2, lokal3 = l3, lokal4 = l4, lokal5 = l5
)
ds_keys <- names(daftar_df)

# ---- 2. TRANSLATIONS ---------------------------------------
# add(key, english, indonesian)
.tab <- new.env()
add <- function(k, en, id) assign(k, c(en = en, id = id), envir = .tab)
TT  <- function(k, l = "en") {
  v <- get0(k, envir = .tab, inherits = FALSE)
  if (is.null(v)) return(k)
  unname(v[[l]])
}

# -- navigation
add("nav_summary", "Summary", "Ringkasan")
add("nav_data",    "Data", "Data")
add("nav_viz",     "Visualization", "Visualisasi")
add("nav_reg",     "Regression", "Regresi")
add("nav_biz",     "Business Opportunities", "Peluang Bisnis")
add("nav_int",     "International", "Internasional")
add("nav_loc",     "Local (Indonesia)", "Lokal (Indonesia)")
add("nav_dtbl",    "Data table", "Tabel data")
add("nav_dstat",   "Descriptive statistics", "Statistik deskriptif")
add("tagline",     "Tourism demand forecasting \u00b7 10 journals", "Peramalan permintaan pariwisata \u00b7 10 jurnal")
add("win_title",   "Tourism Forecasting Dashboard", "Dashboard Peramalan Pariwisata")
add("footer",      "Tourism Forecasting Dashboard v3.0 &nbsp;|&nbsp; Data: 10 research journals (2008\u20132025)",
                   "Dashboard Peramalan Pariwisata v3.0 &nbsp;|&nbsp; Data: 10 jurnal penelitian (2008\u20132025)")
add("lang_label",  "Language", "Bahasa")

add("s_i1", "1 \u00b7 Thailand (Holt-Winters)", "1 \u00b7 Thailand (Holt-Winters)")
add("s_i2", "2 \u00b7 Singapore (SARIMA)", "2 \u00b7 Singapura (SARIMA)")
add("s_i3", "3 \u00b7 India (Seasonal FTA)", "3 \u00b7 India (Musiman FTA)")
add("s_i4", "4 \u00b7 Singapore (ARFIMA)", "4 \u00b7 Singapura (ARFIMA)")
add("s_i5", "5 \u00b7 EU-27 (Combined)", "5 \u00b7 EU-27 (Gabungan)")
add("s_l1", "1 \u00b7 Selecta (Winters)", "1 \u00b7 Selecta (Winters)")
add("s_l2", "2 \u00b7 Grand Watu Dodol", "2 \u00b7 Grand Watu Dodol")
add("s_l3", "3 \u00b7 East Kalimantan (ARIMA)", "3 \u00b7 Kalimantan Timur (ARIMA)")
add("s_l4", "4 \u00b7 Mulawarman Museum (FTS)", "4 \u00b7 Museum Mulawarman (FTS)")
add("s_l5", "5 \u00b7 Indonesia Visitors (Brown)", "5 \u00b7 Wisman Indonesia (Brown)")

add("ds_intern1", "International 1 - Thailand (Holt-Winters)", "Internasional 1 - Thailand (Holt-Winters)")
add("ds_intern2", "International 2 - Singapore (SARIMA)", "Internasional 2 - Singapura (SARIMA)")
add("ds_intern3", "International 3 - India (Seasonal FTA)", "Internasional 3 - India (Musiman FTA)")
add("ds_intern4", "International 4 - Singapore (ARFIMA)", "Internasional 4 - Singapura (ARFIMA)")
add("ds_intern5", "International 5 - EU-27 (Combined)", "Internasional 5 - EU-27 (Gabungan)")
add("ds_lokal1",  "Local 1 - Selecta (Winters)", "Lokal 1 - Selecta (Winters)")
add("ds_lokal2",  "Local 2 - Grand Watu Dodol", "Lokal 2 - Grand Watu Dodol")
add("ds_lokal3",  "Local 3 - East Kalimantan (ARIMA)", "Lokal 3 - Kalimantan Timur (ARIMA)")
add("ds_lokal4",  "Local 4 - Mulawarman Museum (FTS)", "Lokal 4 - Museum Mulawarman (FTS)")
add("ds_lokal5",  "Local 5 - Indonesia Visitors (Brown)", "Lokal 5 - Wisman Indonesia (Brown)")

# -- summary
add("sum_title", "Summary of 10 Tourism Demand Forecasting Journals", "Ringkasan 10 Jurnal Mengenai Tourism Demand Forecasting")
add("sum_p1", "This dashboard summarises 10 articles on tourism forecasting \u2014 5 international and 5 Indonesian. All use monthly or annual visitor data, with 72 to 210 monthly observations where stated.",
              "Dashboard ini merangkum 10 artikel tentang peramalan jumlah wisatawan, terdiri dari 5 artikel luar negeri dan 5 artikel Indonesia. Semuanya memakai data kunjungan wisatawan bulanan atau tahunan, dengan 72 sampai 210 data bulanan bila disebutkan.")
add("sum_p2", "The most common methods are Holt-Winters and ARIMA/SARIMA. Other methods include ARFIMA, combined models, fuzzy time series, and decomposition.",
              "Metode yang paling sering dipakai adalah Holt-Winters dan ARIMA/SARIMA. Ada juga beberapa metode lain, yaitu ARFIMA, model gabungan, fuzzy time series, dan dekomposisi.")
add("sum_p3", "Results show no single best method. SARIMA is most accurate for Singapore, while Holt-Winters leads for India and Grand Watu Dodol. Reported MAPE values range from 3\u20137%. Seasonal patterns and COVID-19 impacts are key considerations.",
              "Hasilnya menunjukkan tidak ada metode yang selalu terbaik. SARIMA paling akurat di Singapura, sedangkan Holt-Winters paling akurat di India dan Grand Watu Dodol. MAPE yang tercantum jelas berkisar 3\u20137%. Pola musiman dan dampak COVID-19 perlu diperhatikan saat meramal.")
add("st_j",  "Journals", "Jurnal")
add("st_jd", "5 international + 5 Indonesian", "5 internasional + 5 Indonesia")
add("st_n",  "Monthly observations", "Data bulanan")
add("st_nd", "where stated (72\u2013210)", "bila disebutkan (72\u2013210)")
add("st_m",  "Methods compared", "Metode dibandingkan")
add("st_md", "HW, ARIMA, ARFIMA, FTS, ...", "HW, ARIMA, ARFIMA, FTS, ...")
add("st_a",  "Reported MAPE", "MAPE yang dilaporkan")
add("st_ad", "typical range", "kisaran umum")
add("sum_tbl", "Journal comparison table", "Tabel perbandingan jurnal")

# -- data tab
add("data_title", "Data Explorer", "Tampilan Data")
add("data_desc",  "Select a dataset to view the full table and descriptive statistics.", "Pilih dataset untuk melihat tabel lengkap dan statistik deskriptifnya.")
add("data_pick",  "Select dataset", "Pilih dataset")
add("data_dl",    "Download CSV", "Unduh CSV")
add("data_rows",  "Rows", "Jumlah baris")
add("data_cols",  "Columns", "Jumlah kolom")
add("data_num",   "Numeric columns", "Kolom numerik")
add("data_na",    "Missing cells (NA)", "Sel kosong (NA)")
add("no_numeric", "No numeric columns", "Tidak ada kolom numerik")
add("tbl_data",   "Data table", "Tabel data")
add("year_range", "Year range", "Rentang tahun")

# -- viz headers
add("title_i1", "Thailand \u2014 Holt-Winters", "Thailand \u2014 Holt-Winters")
add("desc_i1",  "Malaysian tourist arrivals to Thailand: full dataset vs. excluding COVID (2020-2022).", "Peramalan kedatangan wisatawan Malaysia ke Thailand, data lengkap vs tanpa periode COVID (2020-2022).")
add("title_i2", "Singapore \u2014 SARIMA", "Singapura \u2014 SARIMA")
add("desc_i2",  "Model prediction with confidence intervals.", "Prediksi model beserta interval kepercayaan.")
add("title_i3", "India \u2014 Seasonal FTA", "India \u2014 Pola Musiman FTA")
add("desc_i3",  "Total foreign tourist arrivals per year and quarterly share.", "Total kedatangan wisatawan asing per tahun dan proporsi per kuartal.")
add("title_i4", "Singapore \u2014 ARFIMA", "Singapura \u2014 ARFIMA")
add("desc_i4",  "Actual arrivals vs ARFIMA, combined, and SARIMA forecasts.", "Perbandingan data aktual dengan forecast ARFIMA, gabungan, dan SARIMA.")
add("title_i5", "EU-27 \u2014 Combined Forecasting", "EU-27 \u2014 Peramalan Gabungan")
add("desc_i5",  "Model ranking by rank-sum (lower is better).", "Peringkat model berdasarkan rank-sum (semakin kecil semakin baik).")
add("title_l1", "Selecta Recreation Park, Batu \u2014 Winters", "Taman Rekreasi Selecta, Kota Batu \u2014 Winters")
add("desc_l1",  "Actual vs forecast tourists, and seasonal index.", "Jumlah wisatawan aktual vs forecast, dan indeks musiman.")
add("title_l2", "Grand Watu Dodol, Banyuwangi \u2014 Holt-Winters Multiplicative", "Grand Watu Dodol, Banyuwangi \u2014 Holt-Winters Multiplicative")
add("desc_l2",  "Annual historical summary and 2024 monthly forecast.", "Ringkasan historis tahunan dan forecast bulanan 2024.")
add("title_l3", "East Kalimantan \u2014 ARIMA", "Kalimantan Timur \u2014 ARIMA")
add("desc_l3",  "Domestic tourists: actual, ARIMA forecast, and confidence intervals.", "Wisatawan nusantara: aktual, forecast ARIMA, dan interval kepercayaan.")
add("title_l4", "Mulawarman Museum \u2014 Fuzzy Time Series", "Museum Mulawarman \u2014 Fuzzy Time Series")
add("desc_l4",  "Actual vs forecast for domestic or foreign tourists.", "Aktual vs forecast untuk wisatawan domestik atau asing.")
add("title_l5", "Indonesia Foreign Visitors \u2014 Brown's DES", "Wisman Indonesia \u2014 Brown's DES")
add("desc_l5",  "Actual vs forecast with alpha 0.6 and 0.9 by origin country.", "Aktual vs forecast dengan alpha 0,6 dan 0,9 per negara asal.")
add("l2_note",  "Data note: Historical_Monthly_Max for 2019 is 2,611 (less than its mean, 11,829). Likely a typo for 26,111 \u2014 please verify against the original journal.",
                "Catatan data: nilai Historical_Monthly_Max tahun 2019 adalah 2.611 (lebih kecil dari rata-ratanya, 11.829). Kemungkinan salah ketik dari 26.111 - mohon dicek ke jurnal asli.")

# -- controls
add("i2_cl",   "Confidence level", "Tingkat kepercayaan")
add("i5_metric", "Metric type", "Jenis metrik")
add("l4_type", "Tourist type", "Jenis wisatawan")
add("l4_dom",  "Domestic", "Domestik")
add("l4_for",  "Foreign", "Asing")
add("l5_country", "Origin country", "Negara asal")
add("c_my", "Malaysia", "Malaysia")
add("c_in", "India", "India")
add("c_at", "Austria", "Austria")
add("c_kr", "South Korea", "Korea Selatan")

# -- KPI labels
add("k_mape_full", "MAPE - complete data", "MAPE - data lengkap")
add("k_mase_full", "MASE - complete data", "MASE - data lengkap")
add("k_mape_excl", "MAPE - excl. COVID", "MAPE - tanpa COVID")
add("k_mase_excl", "MASE - excl. COVID", "MASE - tanpa COVID")
add("k_method", "Method", "Metode")
add("k_best_model", "Best model", "Model terbaik")
add("k_mape", "MAPE", "MAPE")
add("k_mape_hw", "MAPE Holt-Winters", "MAPE Holt-Winters")
add("k_mape_sarima", "MAPE SARIMA", "MAPE SARIMA")
add("k_mae_hw", "MAE Holt-Winters", "MAE Holt-Winters")
add("k_mae_sarima", "MAE SARIMA", "MAE SARIMA")
add("k_mape_arfima", "MAPE ARFIMA", "MAPE ARFIMA")
add("k_mape_comb", "MAPE Combined", "MAPE Gabungan")
add("k_best_rank", "Best total rank-sum", "Total rank-sum terbaik")
add("k_n_models", "Number of models", "Jumlah model")
add("k_region", "Region", "Wilayah")
add("k_mad", "Overall MAD", "Overall MAD")
add("k_dest", "Destination", "Destinasi")
add("k_best_mape", "Best MAPE", "MAPE terbaik")
add("k_best_mse", "Best MSE", "MSE terbaik")
add("k_mape_decomp", "Decomposition MAPE", "MAPE dekomposisi")
add("k_mse_decomp", "Decomposition MSE", "MSE dekomposisi")
add("k_acc", "Accuracy", "Akurasi")
add("k_mape_dom", "MAPE domestic", "MAPE domestik")
add("k_mape_for", "MAPE foreign", "MAPE asing")
add("k_a06", "MAPE alpha 0.6", "MAPE alpha 0,6")
add("k_a09", "MAPE alpha 0.9", "MAPE alpha 0,9")
add("k_avg_a06", "Avg. MAPE alpha 0.6 (all countries)", "Rata-rata MAPE alpha 0,6 (semua negara)")
add("k_best_in", "Best model -", "Model terbaik -")

# -- chart texts
add("pt_i1", "Forecast of Malaysian tourists to Thailand", "Forecast wisatawan Malaysia ke Thailand")
add("sr_full", "Complete dataset", "Data lengkap")
add("sr_excl", "Excluding COVID 2020-2022", "Tanpa COVID 2020-2022")
add("y_visitors", "Number of tourists", "Jumlah wisatawan")
add("pt_i2", "SARIMA prediction with confidence interval", "Prediksi SARIMA dengan interval kepercayaan")
add("sr_ci_pref", "Interval", "Interval")
add("sr_pred", "Model prediction", "Prediksi model")
add("y_arr", "Tourist arrivals", "Kedatangan wisatawan")
add("pt_i3", "Total foreign tourist arrivals in India per year", "Total kedatangan wisatawan asing India per tahun")
add("pt_i3b", "Quarterly share of arrivals (%)", "Proporsi kedatangan per kuartal (%)")
add("y_pct", "Percent", "Persen")
add("q1", "Q1 (Jan-Mar)", "Q1 (Jan-Mar)")
add("q2", "Q2 (Apr-Jun)", "Q2 (Apr-Jun)")
add("q3", "Q3 (Jul-Sep)", "Q3 (Jul-Sep)")
add("q4", "Q4 (Oct-Dec)", "Q4 (Okt-Des)")
add("pt_i4", "Singapore arrivals: actual vs forecast", "Kedatangan wisatawan Singapura: aktual vs forecast")
add("sr_actual", "Actual", "Aktual")
add("sr_arfima", "ARFIMA", "ARFIMA")
add("sr_comb", "Combined", "Gabungan")
add("sr_sarima", "SARIMA", "SARIMA")
add("y_arrivals", "Arrivals", "Kedatangan")
add("pt_i4b", "MAPE comparison (tranquil period)", "Perbandingan MAPE (periode tenang)")
add("pt_i5", "Total rank-sum per model (lower is better)", "Total rank-sum per model (lebih kecil = lebih baik)")
add("rank_w", "Rank", "Peringkat")
add("pt_i5b", "Rank-sum by horizon and group", "Rank-sum per horizon dan kelompok")
add("r3nr", "3-mo non-residents", "3 bln non-residen")
add("r6nr", "6-mo non-residents", "6 bln non-residen")
add("r3r",  "3-mo residents", "3 bln residen")
add("r6r",  "6-mo residents", "6 bln residen")
add("x_rs", "Total rank-sum", "Total rank-sum")
add("y_rs", "Rank-sum", "Rank-sum")
add("pt_l1", "Selecta tourists: actual vs forecast", "Wisatawan Selecta: aktual vs forecast")
add("sr_fc", "Forecast", "Forecast")
add("pt_l1b", "Seasonal index (St)", "Indeks musiman (St)")
add("sr_seas", "Seasonal index", "Indeks musiman")
add("y_index", "Index", "Indeks")
add("pt_l2", "Historical summary per year", "Ringkasan historis per tahun")
add("sr_mean", "Monthly mean", "Rata-rata bulanan")
add("sr_max", "Monthly maximum", "Maksimum bulanan")
add("sr_min", "Monthly minimum", "Minimum bulanan")
add("pt_l2b", "2024 monthly forecast (Holt-Winters Multiplicative)", "Forecast bulanan 2024 (Holt-Winters Multiplicative)")
add("y_tourists", "Tourists", "Wisatawan")
add("x_year", "Year", "Tahun")
add("pt_l3", "Domestic tourists in East Kalimantan", "Wisatawan nusantara Kalimantan Timur")
add("sr_ci", "Confidence interval", "Interval kepercayaan")
add("sr_arima", "ARIMA forecast", "Forecast ARIMA")
add("pt_l4d", "Domestic visitors - Mulawarman Museum", "Wisatawan domestik Museum Mulawarman")
add("pt_l4f", "Foreign visitors - Mulawarman Museum", "Wisatawan asing Museum Mulawarman")
add("sr_ad", "Actual domestic", "Aktual domestik")
add("sr_af", "Actual foreign", "Aktual asing")
add("sr_fts", "FTS forecast", "Forecast FTS")
add("pt_l5", "Visitors from %s to Indonesia", "Wisman dari %s ke Indonesia")
add("sr_a06", "Forecast alpha 0.6", "Forecast alpha 0,6")
add("sr_a09", "Forecast alpha 0.9", "Forecast alpha 0,9")
add("y_wisman", "Foreign visitors", "Jumlah wisman")

# -- regression (static labels)
add("reg_title", "Linear Regression Analysis", "Analisis Regresi Linear")
add("reg_desc", "Select a dataset, Y variable (to predict), and one or more X variables. \"t (time index)\" is the period order (1, 2, 3, ...) to capture trend.",
                "Pilih dataset, variabel Y (yang diprediksi), dan satu atau lebih variabel X. \"t (indeks waktu)\" adalah urutan periode (1, 2, 3, ...) untuk melihat tren.")
add("reg_ds", "Dataset", "Dataset")
add("reg_y", "Y variable (to predict)", "Variabel Y (diprediksi)")
add("reg_x", "X variable(s) (multiple allowed)", "Variabel X (boleh lebih dari satu)")
add("t_index", "t (time index)", "t (indeks waktu)")
add("t_short", "t (period order)", "t (urutan periode)")
add("reg_r2", "R-squared", "R kuadrat")
add("reg_adj", "Adjusted R-squared", "R kuadrat disesuaikan")
add("reg_rmse", "RMSE", "RMSE")
add("reg_obs", "Observations", "Jumlah observasi")
add("reg_fp", "F-test p-value", "p-value uji F")
add("reg_interp", "Interpretation", "Interpretasi")
add("reg_coef", "Coefficient table", "Tabel koefisien")
add("reg_pred", "Predict a new value", "Prediksi nilai baru")
add("reg_note", "Note: regression shows statistical associations, not causality. For time-series data, residuals may be autocorrelated, so p-values should be interpreted with caution.",
                "Catatan: regresi menunjukkan hubungan statistik, bukan sebab-akibat. Pada data deret waktu, residual bisa saling berkorelasi sehingga p-value perlu ditafsirkan hati-hati.")
add("reg_pred_na", "New-value prediction is available when the regression uses exactly one X variable.", "Prediksi nilai baru tersedia jika regresi memakai satu variabel X.")

# -- business (static labels)
add("biz_title", "Business Opportunities", "Peluang Bisnis")
add("biz_desc", "Seasonal patterns and trends are computed from the journal data. Business forms suggested are recommendations based on data patterns, not findings from the journals themselves.",
                "Pola musiman dan tren dihitung dari data jurnal. Bentuk bisnis yang disarankan adalah rekomendasi berdasarkan pola data dan analisis umum, bukan hasil dari jurnal.")
add("biz_pick", "Select destination / journal", "Pilih destinasi / jurnal")
add("biz_peak", "Peak month", "Bulan puncak")
add("biz_trough", "Lowest month", "Bulan terendah")
add("biz_peak_q", "Peak quarter", "Kuartal puncak")
add("biz_trough_q", "Lowest quarter", "Kuartal terendah")
add("biz_top", "Largest market", "Pasar terbesar")
add("biz_bot", "Smallest market", "Pasar terkecil")
add("biz_ratio", "Peak : trough ratio", "Rasio puncak : terendah")
add("biz_trend", "Average trend", "Tren rata-rata")
add("biz_rek", "Data-based recommendations", "Rekomendasi berdasarkan data")
add("biz_form", "Potential business forms", "Bentuk bisnis yang berpeluang")
add("biz_sum", "Business opportunity summary \u2014 all destinations", "Ringkasan peluang bisnis semua destinasi")
add("biz_rank_msg", "The EU-27 journal contains model rankings, not a time series per period. See Visualization > International > EU-27 for model rankings.",
                    "Jurnal EU-27 berisi peringkat model, bukan deret waktu per periode. Lihat Visualisasi > Internasional > EU-27 untuk peringkat modelnya.")

# ---- 3. HELPERS --------------------------------------------
fmt <- function(x, d = 2, l = "en") {
  if (length(x) == 0 || is.na(x)) return("-")
  bm <- if (l == "en") "," else "."
  dm <- if (l == "en") "." else ","
  format(round(as.numeric(x), d), big.mark = bm, decimal.mark = dm,
         nsmall = d, trim = TRUE)
}

COL <- list(navy = "#1e3a8a", blue = "#2563eb", teal = "#0d9488",
            green = "#16a34a", amber = "#d97706", red = "#dc2626", slate = "#475569")

hero <- function(icon, title, sub, badge = NULL) {
  div(class = "hero",
    div(class = "hero-icon", icon),
    div(class = "hero-text", h2(title), p(sub)),
    if (!is.null(badge)) div(class = "hero-badge", badge))
}

kpi <- function(label, value) {
  cls <- if (nchar(value) > 22) "kpi-val kpi-small" else "kpi-val"
  div(class = "kpi", div(class = "kpi-bar"),
      div(class = "kpi-body", div(class = "kpi-label", label), div(class = cls, value)))
}
kpi_row <- function(...) div(class = "kpi-grid", ...)

stat_card <- function(big, label, sub) {
  div(class = "stat", div(class = "stat-big", big),
      div(class = "stat-label", label), div(class = "stat-sub", sub))
}

section <- function(txt) h5(class = "section-label", txt)

tata <- function(p, judul, y = "", dtick = NULL) {
  xa <- list(title = "", gridcolor = "#eef2f7")
  if (!is.null(dtick)) xa$dtick <- dtick
  layout(p,
    title = list(text = judul, x = 0.01, font = list(size = 15, family = "Inter, sans-serif", color = "#0f172a")),
    hovermode = "x unified", xaxis = xa,
    yaxis = list(title = y, gridcolor = "#eef2f7"),
    legend = list(orientation = "h", y = -0.2),
    margin = list(t = 55),
    font = list(family = "Inter, sans-serif"),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}

garis <- function(df, series, judul, y = "", x = "Tanggal", dtick = NULL) {
  pal <- c(COL$blue, COL$amber, COL$teal, COL$red)
  i <- 0
  p <- Reduce(function(p, nm) {
    i <<- i + 1
    add_trace(p, x = df[[x]], y = df[[series[[nm]]]], name = nm, type = "scatter",
              mode = "lines+markers", line = list(color = pal[(i - 1) %% 4 + 1]),
              marker = list(size = 5, color = pal[(i - 1) %% 4 + 1]))
  }, names(series), plot_ly())
  tata(p, judul, y, dtick)
}

dt_lang <- function(l) {
  if (l == "id") list(search = "Cari:", lengthMenu = "Tampilkan _MENU_ data",
                      info = "Menampilkan _START_ s.d. _END_ dari _TOTAL_ data",
                      infoEmpty = "Tidak ada data", zeroRecords = "Data tidak ditemukan",
                      emptyTable = "Tidak ada data",
                      paginate = list(first = "Awal", last = "Akhir", `next` = "Berikut", previous = "Sebelum"))
  else list()
}
tabel <- function(df, l, page = 10) {
  datatable(df, rownames = FALSE, class = "stripe hover compact",
            options = list(pageLength = page, scrollX = TRUE, language = dt_lang(l)))
}

saring <- function(df, rentang) df[!is.na(df$Year) & df$Year >= rentang[1] & df$Year <= rentang[2], ]

year_slider <- function(id, df) {
  sliderInput(id, "Year range", min = min(df$Year, na.rm = TRUE), max = max(df$Year, na.rm = TRUE),
              value = range(df$Year, na.rm = TRUE), step = 1, sep = "", width = "100%")
}

viz_panel <- function(id, controls = NULL, plot2 = FALSE, note = FALSE) {
  tagList(
    uiOutput(paste0(id, "_hdr")),
    if (!is.null(controls)) div(class = "ctrl", controls),
    uiOutput(paste0(id, "_kpi")),
    div(class = "card-box", plotlyOutput(paste0(id, "_plot"), height = "420px")),
    if (plot2) div(class = "card-box", plotlyOutput(paste0(id, "_plot2"), height = "360px")),
    if (note) uiOutput(paste0(id, "_note")),
    uiOutput(paste0(id, "_tblhdr")),
    div(class = "card-box", DTOutput(paste0(id, "_tabel")))
  )
}

statistik <- function(df, l) {
  num <- df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
  if (ncol(num) == 0) return(data.frame(Message = TT("no_numeric", l)))
  aman <- function(f, v) suppressWarnings(as.numeric(f(v, na.rm = TRUE)))
  out <- data.frame(
    Variable = names(num),
    N        = vapply(num, function(v) as.numeric(sum(!is.na(v))), numeric(1)),
    Missing  = vapply(num, function(v) as.numeric(sum(is.na(v))), numeric(1)),
    Mean     = vapply(num, function(v) aman(mean, v), numeric(1)),
    SD       = vapply(num, function(v) aman(sd, v), numeric(1)),
    Min      = vapply(num, function(v) aman(min, v), numeric(1)),
    Median   = vapply(num, function(v) aman(median, v), numeric(1)),
    Max      = vapply(num, function(v) aman(max, v), numeric(1)),
    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out[-1] <- lapply(out[-1], round, 2)
  out
}

kol_num <- function(df) {
  nm <- names(df)[vapply(df, is.numeric, logical(1))]
  ok <- vapply(nm, function(n) { v <- df[[n]]; v <- v[!is.na(v)]; length(v) >= 3 && length(unique(v)) > 1 }, logical(1))
  nm[ok]
}

ds_choices <- function(l) setNames(ds_keys, vapply(ds_keys, function(k) TT(paste0("ds_", k), l), ""))
p_txt <- function(p) if (is.na(p)) "-" else format.pval(p, digits = 3, eps = 1e-4)

# ---- 4. SUMMARY TABLE (EN / ID) -----------------------------
ringkasan_df <- function(l) {
  en <- l == "en"
  pk <- function(a, b) if (en) a else b
  df <- data.frame(
    No = 1:10,
    Tipe = c(rep(pk("International", "Internasional"), 5), rep(pk("Local", "Lokal"), 5)),
    Penulis = c(
      "Wassana Suwanvijit (2024)",
      "Manoj Kumar & Seema Sharma (2016)",
      "P. K. Mishra, Himanshu B. Rout & B. B. Pradhan (2018)",
      "Fong-Lin Chu (2008)",
      "Ulrich Gunter, Irem \u00d6nder & Egon Smeral (2020)",
      "Ary Vinanda Sari (2024)",
      "Rahmani Siantika Diagustiningtyas (2025)",
      pk("Donny Keneth Go, Heny Pratiwi & Andi Yusika Rangan (2023)",
         "Donny Keneth Go, Heny Pratiwi & Andi Yusika Rangan (2023)"),
      "Alfajriani, Masna Wati & Novianti Puspitasari (2020)",
      "Ruli Utami & Mohammad Whildan Indra Maulana (2020)"),
    Judul = c(
      "Forecasting Malaysian Tourist Arrivals in Thailand",
      "Forecasting Tourist In-flow in South East Asia: A Case of Singapore",
      "Seasonality in Tourism and Forecasting Foreign Tourist Arrivals in India",
      "A Fractionally Integrated Autoregressive Moving Average Approach to Forecasting Tourism Demand",
      "Are Combined Tourism Forecasts Better at Minimizing Forecasting Errors?",
      "Penerapan Metode Winter's Exponential Smoothing pada Peramalan Jumlah Wisatawan Objek Wisata Taman Rekreasi Selecta",
      "Perbandingan Metode Dekomposisi dan Triple Exponential Smoothing Holt-Winter's",
      "Prediksi Jumlah Kunjungan Wisatawan Nusantara ke Kalimantan Timur dengan Metode Time Series Forecasting",
      "Penerapan Metode Fuzzy Time Series Chen dan Hsu dalam Memprediksi Kunjungan Wisatawan di Museum Mulawarman",
      "Visualisasi Prediksi Kunjungan Wisatawan Mancanegara Menggunakan Model Time Series"),
    Objek = if (en) c("Malaysian tourists to Thailand", "Tourist arrivals in Singapore", "Foreign tourists to India",
                      "International tourist arrivals in Singapore", "EU tourism demand",
                      "Selecta Recreation Park, Batu, East Java", "Grand Watu Dodol, Banyuwangi",
                      "Domestic tourists to East Kalimantan", "Mulawarman Museum, East Kalimantan",
                      "Foreign tourists to Indonesia")
            else c("Wisatawan Malaysia ke Thailand", "Kedatangan wisatawan Singapura", "Wisatawan mancanegara ke India",
                   "Kedatangan wisatawan internasional di Singapura", "Permintaan pariwisata Uni Eropa",
                   "Taman Rekreasi Selecta, Kota Batu, Jawa Timur", "Grand Watu Dodol, Banyuwangi",
                   "Wisatawan nusantara ke Kalimantan Timur", "Museum Mulawarman, Kalimantan Timur",
                   "Wisatawan mancanegara ke Indonesia"),
    Sumber = if (en) c("Monthly tourist arrival data", "Tourist arrival statistics", "Foreign tourist arrival data",
                       "Monthly tourist arrival data", "Eurostat and Google Trends data",
                       "Tourist count data from PT Selecta",
                       "Visitor counts recorded through the operator's digital recording system",
                       "Domestic tourist visit count data", "Museum visitor recapitulation",
                       "Foreign tourist visit data by country of origin")
             else c("Data jumlah kedatangan wisatawan bulanan", "Data statistik kedatangan wisatawan",
                    "Data kedatangan wisatawan mancanegara", "Data jumlah kedatangan wisatawan bulanan",
                    "Data Eurostat dan Google Trends", "Data jumlah wisatawan dari PT Selecta",
                    "Data jumlah wisatawan yang dicatat melalui sistem pendataan digital pengelola",
                    "Data jumlah kunjungan wisatawan nusantara", "Rekapitulasi jumlah pengunjung museum",
                    "Data kunjungan wisatawan mancanegara berdasarkan negara asal"),
    Online = if (en) c("No reviews or big data; visit statistics", "No reviews or big data; tourism statistics",
                       "No reviews or big data; tourism statistics", "No reviews or big data; visit statistics",
                       "Yes, uses Google Trends search indices as additional variables",
                       "No reviews or big data; attraction visit data",
                       "Internal digital data of the attraction; not online reviews or big data",
                       "No reviews or big data; visit statistics", "No reviews or big data; historical visit data",
                       "Not online reviews or big data; visit statistics")
             else c("Bukan review atau big data; data statistik kunjungan", "Bukan review atau big data; data statistik pariwisata",
                    "Bukan review atau big data; data statistik pariwisata", "Bukan review atau big data; data statistik kunjungan",
                    "Ya, menggunakan indeks pencarian Google Trends sebagai variabel tambahan",
                    "Bukan review atau big data; data kunjungan objek wisata",
                    "Data digital internal objek wisata; bukan online review atau big data",
                    "Bukan review atau big data; data statistik kunjungan", "Bukan review atau big data; data historis kunjungan",
                    "Bukan online review atau big data; data statistik kunjungan"),
    Periode = if (en) c("2013\u20132023", "Not explicitly stated in the section reviewed", "January 2001\u2013June 2018",
                        "Monthly data; full range to be confirmed from the data section",
                        "January 2005\u2013August 2017; eight quarterly evaluation periods",
                        "January 2018\u2013December 2023", "January 2018\u2013December 2023",
                        "Forecast up to 2023; historical period to be confirmed from the data table",
                        "January 2008\u2013December 2017", "Full data range to be confirmed from the data section")
              else c("2013\u20132023", "Tidak disebutkan secara eksplisit pada bagian yang diperiksa", "Januari 2001\u2013Juni 2018",
                     "Menggunakan data bulanan; rentang lengkap perlu dipastikan dari bagian data penelitian",
                     "Januari 2005\u2013Agustus 2017; evaluasi delapan periode triwulanan",
                     "Januari 2018\u2013Desember 2023", "Januari 2018\u2013Desember 2023",
                     "Peramalan ditujukan sampai tahun 2023; periode historis perlu dipastikan dari tabel data",
                     "Januari 2008\u2013Desember 2017", "Rentang lengkap data penelitian perlu dipastikan dari bagian data"),
    n = if (en) c("132 months; 96 months if 2020\u20132022 excluded", "Not explicitly stated", "210 months",
                  "Not explicitly stated", "152 months for January 2005\u2013August 2017", "72 months", "72 months",
                  "Not explicitly stated", "120 months per category if all months available", "Not explicitly stated")
        else c("132 bulan; 96 bulan jika 2020\u20132022 dikeluarkan", "Tidak disebutkan secara eksplisit", "210 bulan",
               "Tidak disebutkan secara eksplisit", "152 bulan untuk rentang Januari 2005\u2013Agustus 2017", "72 bulan", "72 bulan",
               "Tidak disebutkan secara eksplisit", "120 bulan untuk masing-masing kategori jika seluruh bulan tersedia",
               "Tidak disebutkan secara eksplisit"),
    Metode = if (en) c("Holt-Winters", "Seasonal ARIMA (SARIMA)", "Holt-Winters and Seasonal ARIMA", "ARFIMA",
                       "Combination of ARIMA, REGARIMA, ETS and Google Trends", "Winter's Exponential Smoothing",
                       "Decomposition and Holt-Winters Triple Exponential Smoothing", "Time series forecasting with ARIMA",
                       "Chen and Hsu Fuzzy Time Series", "Exponential Smoothing")
             else c("Holt-Winters", "Seasonal ARIMA (SARIMA)", "Holt-Winters dan Seasonal ARIMA", "ARFIMA",
                    "Kombinasi ARIMA, REGARIMA, ETS, dan Google Trends", "Winter's Exponential Smoothing",
                    "Dekomposisi dan Triple Exponential Smoothing Holt-Winters", "Time Series Forecasting dengan ARIMA",
                    "Fuzzy Time Series Chen dan Hsu", "Exponential Smoothing"),
    Akurasi = if (en) c("The model excluding 2020\u20132022 data is more accurate; MAPE is not stated explicitly in the abstract",
                        "SARIMA MAPE 3.21%; ARIMA 6.29%; Holt-Winters 3.60%",
                        "Holt-Winters is relatively better than Seasonal ARIMA by MAE, MAPE and MSE; see the results table for details",
                        "ARFIMA gives a relatively lower sample MAPE than the benchmark models",
                        "Combined models perform well; evaluated with RMSE, MAE and MAPE",
                        "Accuracy values need to be checked in the testing section; not shown in the section reviewed",
                        "Holt-Winters yields lower MSE and MAPE than decomposition; see the results table for details",
                        "Accuracy 76.93%", "MAPE domestic tourists 6%; foreign tourists 10%", "MAPE 6.77% with parameter \u03b1 = 0.6")
              else c("Model tanpa data 2020\u20132022 menghasilkan akurasi lebih baik; angka MAPE tidak dicantumkan secara eksplisit dalam abstrak",
                     "MAPE SARIMA 3,21%; ARIMA 6,29%; Holt-Winters 3,60%",
                     "Holt-Winters relatif lebih baik dibandingkan Seasonal ARIMA berdasarkan MAE, MAPE, dan MSE; angka rinci perlu dilihat pada tabel hasil",
                     "ARFIMA menghasilkan MAPE sampel yang relatif lebih rendah dibandingkan model pembanding",
                     "Kombinasi model memberikan hasil yang baik; hasil dinilai menggunakan RMSE, MAE, dan MAPE",
                     "Nilai akurasi perlu diperiksa pada bagian hasil pengujian; belum dicantumkan di bagian identifikasi yang diperiksa",
                     "Holt-Winters menghasilkan nilai kesalahan MSE dan MAPE lebih rendah daripada metode dekomposisi; angka rinci perlu diperiksa pada tabel hasil",
                     "Akurasi 76,93%", "MAPE wisatawan domestik 6%; wisatawan asing 10%", "MAPE 6,77% dengan parameter \u03b1 = 0,6"),
    Angka = if (en) c("Numeric data and forecasts available", "Accuracy comparison table available", "Data and forecast tables available",
                      "Model comparison results available", "Ranking and accuracy tables available",
                      "Actual data and forecast tables available", "Actual data and forecast tables available",
                      "Tables and predictions available", "Data and forecast tables available",
                      "Tables and prediction visualisations available")
            else c("Ada data angka dan hasil peramalan", "Ada tabel perbandingan akurasi", "Ada tabel data dan hasil peramalan",
                   "Ada hasil perbandingan model", "Ada tabel peringkat dan hasil akurasi",
                   "Ada tabel data aktual dan hasil peramalan", "Ada tabel data aktual dan hasil peramalan",
                   "Ada tabel dan hasil prediksi", "Ada tabel data dan hasil peramalan", "Ada tabel dan visualisasi hasil prediksi"),
    Catatan = if (en) c("Compares normal data with data affected by the COVID-19 pandemic",
                        "SARIMA is the best model among the three methods compared",
                        "Forecasts for July 2018\u2013June 2020; discusses seasonal patterns",
                        "Considers economic and political shocks such as the Asian financial crisis and September 11",
                        "Compares individual and combined models for arrivals and overnight stays",
                        "Produces a tourist forecast for 2024",
                        "Data show the pandemic impact and the rebound in visits afterwards",
                        "Aims to predict surges in domestic tourist visits", "Separates domestic and foreign visitors",
                        "The study produced an application that visualises foreign tourist predictions")
              else c("Membandingkan data normal dengan data yang terdampak pandemi COVID-19",
                     "SARIMA menjadi model terbaik berdasarkan perbandingan ketiga metode",
                     "Peramalan dilakukan untuk Juli 2018\u2013Juni 2020; membahas pola musiman",
                     "Memperhatikan pengaruh kejutan ekonomi dan politik, seperti krisis finansial Asia dan peristiwa 11 September",
                     "Membandingkan model individual dan kombinasi untuk prediksi kedatangan serta jumlah menginap",
                     "Menghasilkan peramalan jumlah wisatawan untuk tahun 2024",
                     "Data memperlihatkan dampak pandemi dan peningkatan kunjungan setelahnya",
                     "Bertujuan memprediksi lonjakan kunjungan wisatawan nusantara", "Memisahkan pengunjung domestik dan asing",
                     "Penelitian menghasilkan aplikasi untuk menampilkan visualisasi prediksi wisatawan mancanegara"),
    stringsAsFactors = FALSE)
  names(df) <- if (en) c("No", "Type", "Authors (year)", "Short title", "Subject / location", "Data source",
                         "Online data / reviews / big data?", "Data period", "Sample size (n)", "Main method",
                         "Main accuracy result", "Numeric sheet", "Notes")
               else c("No", "Jurnal", "Penulis (tahun)", "Judul singkat", "Objek / lokasi", "Sumber data",
                      "Data online / review / big data?", "Periode data", "Jumlah data (n)", "Metode utama",
                      "Hasil akurasi utama", "Sheet angka", "Catatan")
  df
}

tabel_ringkasan <- function(l) {
  lebar <- c(5, 13, 24, 34, 24, 28, 18, 24, 20, 32, 32, 14, 48) * 7
  datatable(ringkasan_df(l), rownames = FALSE, class = "cell-border ringkasan-dt",
    options = list(pageLength = 10, scrollX = TRUE, autoWidth = FALSE, dom = "t", ordering = FALSE,
      columnDefs = c(list(list(className = "dt-center", targets = 0)),
                     lapply(seq_along(lebar) - 1, function(i) list(width = paste0(lebar[i + 1], "px"), targets = i)))))
}

# ---- 5. BUSINESS HELPERS ------------------------------------
nama_bulan_id <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun", "Jul", "Agu", "Sep", "Okt", "Nov", "Des")

tren_persen <- function(w, y) {
  ok <- !is.na(w) & !is.na(y)
  if (sum(ok) < 3 || stats::sd(w[ok]) == 0) return(NA_real_)
  b <- unname(stats::coef(stats::lm(y[ok] ~ w[ok]))[2])
  b / mean(y[ok]) * 100
}

buat_bulanan <- function(tgl, y, nama_y, l) {
  ok   <- !is.na(tgl) & !is.na(y)
  mth  <- as.integer(format(tgl[ok], "%m"))
  rata <- as.numeric(tapply(y[ok], factor(mth, levels = 1:12), mean))
  list(tipe = "bulanan", label = if (l == "en") month.abb else nama_bulan_id,
       nilai = rata / mean(rata, na.rm = TRUE) * 100,
       y_nama = nama_y, seri_x = tgl[ok], seri_y = y[ok],
       seri_waktu = as.numeric(format(tgl[ok], "%Y")) + (mth - 1) / 12, catatan = NULL)
}

hitung_bisnis <- function(key, l) {
  pk <- function(a, b) if (l == "en") a else b
  switch(key,
    intern1 = buat_bulanan(d1$Tanggal, d1$Forecast_Complete_Dataset, pk("Forecast arrivals", "Forecast kedatangan"), l),
    intern2 = buat_bulanan(d2$Tanggal, d2$Model_Prediction, pk("Predicted arrivals", "Prediksi kedatangan"), l),
    intern3 = list(tipe = "kuartal",
                   label = c(TT("q1", l), TT("q2", l), TT("q3", l), TT("q4", l)),
                   nilai = c(mean(d3$Q1_Jan_Mar_Pct), mean(d3$Q2_Apr_Jun_Pct), mean(d3$Q3_Jul_Sep_Pct), mean(d3$Q4_Oct_Dec_Pct)),
                   y_nama = "Total FTA", seri_x = d3$Year, seri_y = d3$Total_FTAs, seri_waktu = d3$Year, catatan = NULL),
    intern4 = {
      p <- buat_bulanan(d4$Tanggal, d4$Actual_Arrivals, pk("Actual arrivals", "Kedatangan aktual"), l)
      p$catatan <- pk("Data covers only 19 months (1989-1990), so seasonal pattern and trend are indicative only.",
                      "Data hanya mencakup 19 bulan (1989-1990), sehingga pola musiman dan tren bersifat indikatif.")
      p
    },
    intern5 = list(tipe = "ranking"),
    lokal1 = buat_bulanan(l1$Tanggal, l1$Actual_Tourists, pk("Actual tourists", "Wisatawan aktual"), l),
    lokal2 = {
      p <- buat_bulanan(l2_bulanan$Tanggal, l2_bulanan$Forecast_Tourists_HW_Mult, pk("Historical monthly mean", "Rata-rata bulanan historis"), l)
      p$seri_x <- l2_tahunan$Tahun; p$seri_y <- l2_tahunan$Historical_Monthly_Mean; p$seri_waktu <- l2_tahunan$Tahun
      p$catatan <- pk("Seasonal pattern is taken from the 2024 monthly forecast; the trend is computed from the 2018-2023 historical monthly mean (including the 2020-2021 pandemic impact).",
                      "Pola musiman diambil dari forecast bulanan 2024; tren dihitung dari rata-rata bulanan historis 2018-2023 (termasuk dampak pandemi 2020-2021).")
      p
    },
    lokal3 = buat_bulanan(l3$Tanggal, l3$Actual_Tourists, pk("Actual domestic tourists", "Wisnus aktual"), l),
    lokal4 = buat_bulanan(l4$Tanggal, l4$Actual_Domestic_Tourists, pk("Domestic tourists", "Wisatawan domestik"), l),
    lokal5 = list(tipe = "segmen",
                  label = c(TT("c_my", l), TT("c_in", l), TT("c_at", l), TT("c_kr", l)),
                  nilai = c(mean(l5$Malaysia_Actual), mean(l5$India_Actual), mean(l5$Austria_Actual), mean(l5$SouthKorea_Actual)),
                  y_nama = pk("Total of 4 origin countries", "Total 4 negara asal"),
                  seri_x = l5$Year,
                  seri_y = l5$Malaysia_Actual + l5$India_Actual + l5$Austria_Actual + l5$SouthKorea_Actual,
                  seri_waktu = l5$Year, catatan = NULL))
}

peluang_df <- function(l) {
  en <- l == "en"
  data.frame(
    Kunci = ds_keys,
    Destinasi = unname(vapply(ds_keys, function(k) TT(paste0("ds_", k), l), "")),
    Segmen_pasar = if (en) c("Malaysian tourists", "Singaporean tourists", "Foreign tourists to India", "Singaporean tourists",
                             "Resident and non-resident visitors in the EU-27",
                             "Families, school groups, weekend domestic tourists", "Domestic and local Banyuwangi tourists",
                             "Domestic tourists in East Kalimantan", "Students, study groups, history and culture tourists",
                             "Foreign visitors from Malaysia, India, Austria and South Korea")
                   else c("Wisatawan Malaysia", "Wisatawan Singapura", "Wisatawan asing ke India", "Wisatawan Singapura",
                          "Wisatawan residen dan non-residen EU-27",
                          "Keluarga, rombongan sekolah, wisatawan domestik akhir pekan", "Wisatawan domestik dan lokal Banyuwangi",
                          "Wisatawan nusantara Kalimantan Timur", "Pelajar, rombongan studi, wisatawan sejarah dan budaya",
                          "Wisman Malaysia, India, Austria, dan Korea Selatan"),
    Bentuk_bisnis = if (en) c("Travel agency and tour packages, accommodation, halal food, transport and airport transfers",
                              "Short tour packages (weekend), hotels and lodging, souvenir centres, culinary and shopping tours",
                              "Inbound travel agency, multilingual guides, cultural tour packages, mid-range hotels",
                              "Trip-planning services, hotels, tourism retail stores",
                              "Demand analytics and forecasting services for hotels and tour operators, booking platforms, revenue management",
                              "Homestays and villas, Batu specialty food and souvenirs, rides and family packages, parking and local transport",
                              "Homestays, seafood eateries, boat and snorkelling gear rental, photo spots and souvenirs, Banyuwangi tour packages",
                              "Local travel agency, hotels, East Kalimantan cuisine, vehicle rental, nature and culture tour packages",
                              "Educational tour (study tour) packages, cafes and souvenir shops, history and culture tours, digital content and guides",
                              "Inbound travel agency, Malay/Hindi/German/Korean-speaking guides, per-country tour packages, hotels and resorts")
                    else c("Agen perjalanan dan paket tur, akomodasi, kuliner halal, transportasi dan transfer bandara",
                           "Paket tur singkat (akhir pekan), hotel dan penginapan, pusat oleh-oleh, tur kuliner dan belanja",
                           "Agen perjalanan inbound, pemandu wisata multibahasa, paket tur budaya, hotel kelas menengah",
                           "Layanan perencanaan perjalanan, hotel, toko ritel pariwisata",
                           "Jasa analitik dan peramalan permintaan untuk hotel dan operator tur, platform reservasi, revenue management",
                           "Homestay dan vila, kuliner dan oleh-oleh khas Batu, wahana dan paket keluarga, jasa parkir dan transportasi lokal",
                           "Homestay, warung makan seafood, sewa perahu dan alat snorkeling, spot foto dan suvenir, paket tur Banyuwangi",
                           "Agen perjalanan lokal, hotel, kuliner khas Kaltim, rental kendaraan, paket wisata alam dan budaya",
                           "Paket wisata edukasi (study tour), kafe dan toko suvenir, tur sejarah dan budaya, konten digital dan pemandu",
                           "Agen perjalanan inbound, pemandu berbahasa Melayu/Hindi/Jerman/Korea, paket tur per negara, hotel dan resort"),
    Dasar_data = if (en) c("High forecast volume with a pattern that repeats every year, so capacity can be planned.",
                           "The SARIMA model with 12-month seasonality shows a stable, predictable pattern.",
                           "Arrivals are concentrated in certain quarters, so the business is seasonal and needs an off-season strategy.",
                           "ARFIMA/combined forecasts are fairly accurate (MAPE about 1.7-1.9%), supporting precise planning.",
                           "Some Google Trends-based models rank near the top, so online search data is useful for predicting demand.",
                           "The Winters method captures a clear seasonal pattern (busy on holidays, quiet on weekdays).",
                           "Visits fluctuate strongly between months and dropped sharply in 2020-2021, so flexible businesses are needed.",
                           "ARIMA trend and forecast intervals help estimate demand several months ahead.",
                           "Visitors are mostly domestic with few foreigners: the main market is schools and communities.",
                           "Malaysia is consistently the largest market; other countries offer market diversification.")
                  else c("Volume forecast tinggi dan polanya berulang tiap tahun, sehingga kapasitas bisa direncanakan.",
                         "Model SARIMA dengan musiman 12 bulan menunjukkan pola yang stabil dan dapat diprediksi.",
                         "Kunjungan terkonsentrasi pada kuartal tertentu, sehingga bisnisnya musiman dan perlu strategi di luar musim.",
                         "Forecast ARFIMA/gabungan cukup akurat (MAPE sekitar 1,7-1,9%), mendukung perencanaan yang presisi.",
                         "Sebagian model berbasis Google Trends termasuk berperingkat atas, jadi data pencarian online berguna untuk memprediksi permintaan.",
                         "Metode Winters menangkap pola musiman yang jelas (ramai saat libur, sepi di hari biasa).",
                         "Kunjungan sangat berfluktuasi antar bulan dan sempat anjlok 2020-2021, jadi butuh bisnis yang fleksibel.",
                         "Tren dan interval forecast ARIMA membantu memperkirakan permintaan beberapa bulan ke depan.",
                         "Pengunjung didominasi domestik, sedangkan asing kecil: pasar utama adalah sekolah dan komunitas.",
                         "Malaysia konsisten menjadi pasar terbesar; negara lain memberi peluang diversifikasi pasar."),
    stringsAsFactors = FALSE)
}

# ---- 6. CSS -------------------------------------------------
css <- "
:root {
  --navy:#1e3a8a; --blue:#2563eb; --teal:#0d9488; --ink:#0f172a; --muted:#64748b;
  --bg:#f1f5f9; --card:#ffffff; --line:#e2e8f0; --radius:14px;
  --shadow:0 1px 3px rgba(15,23,42,.06), 0 6px 20px rgba(15,23,42,.06);
}
body { background: var(--bg); color: var(--ink); }
.page-wrap { max-width: 1280px; margin: 0 auto; padding: 4px 4px 40px; }

/* navbar */
.navbar { background: linear-gradient(120deg,#0f2557 0%,#1e3a8a 55%,#0d9488 130%) !important;
  box-shadow: 0 2px 14px rgba(15,37,87,.35); padding-top:.35rem; padding-bottom:.35rem; }
.navbar .navbar-brand { display:flex; align-items:center; gap:.55rem; color:#fff !important; font-weight:700; }
.brand-name { font-size:1.05rem; letter-spacing:.01em; }
.brand-sub { display:block; font-size:.68rem; font-weight:400; opacity:.75; line-height:1; margin-top:2px; }
.brand-wrap { display:flex; flex-direction:column; line-height:1.1; }
.brand-ico { font-size:1.5rem; }
.navbar .nav-link { color: rgba(255,255,255,.82) !important; font-weight:500; font-size:.92rem;
  border-radius:8px; padding:.5rem .85rem !important; margin:0 2px; transition:background .15s,color .15s; }
.navbar .nav-link:hover { background: rgba(255,255,255,.12); color:#fff !important; }
.navbar .nav-link.active { background: rgba(255,255,255,.2) !important; color:#fff !important; }
.navbar-toggler { border-color: rgba(255,255,255,.5); }
.lang-box { display:flex; align-items:center; gap:.4rem; color:#fff; font-size:.85rem; }
.lang-box .form-group, .lang-box .shiny-input-container { margin:0 !important; width:auto !important; }
.lang-box select { background:rgba(255,255,255,.14); color:#fff; border:1px solid rgba(255,255,255,.35);
  border-radius:8px; padding:.25rem 1.6rem .25rem .6rem; font-size:.85rem; cursor:pointer; }
.lang-box select option { color:#0f172a; background:#fff; }

/* hero */
.hero { display:flex; align-items:center; gap:1rem; padding:1.15rem 1.4rem; margin:16px 0 18px;
  border-radius:var(--radius); color:#fff; box-shadow:var(--shadow);
  background: linear-gradient(120deg,#1e3a8a 0%,#2563eb 60%,#0d9488 120%); }
.hero-icon { font-size:2.3rem; line-height:1; background:rgba(255,255,255,.16); border-radius:14px;
  width:58px; height:58px; display:flex; align-items:center; justify-content:center; flex-shrink:0; }
.hero-text { flex:1; min-width:0; }
.hero-text h2 { margin:0 0 .2rem; font-size:1.3rem; font-weight:700; color:#fff; }
.hero-text p { margin:0; font-size:.92rem; color:rgba(255,255,255,.88); }
.hero-badge { background:rgba(255,255,255,.18); border:1px solid rgba(255,255,255,.35);
  padding:.3rem .8rem; border-radius:999px; font-size:.78rem; font-weight:600; white-space:nowrap; }

/* sub navigation (pills) */
.nav-pills { gap:.35rem; flex-wrap:wrap; margin-bottom:.4rem; }
.nav-pills .nav-link { color:var(--navy); background:#fff; border:1px solid var(--line);
  border-radius:999px; font-size:.86rem; font-weight:500; padding:.38rem .95rem; }
.nav-pills .nav-link:hover { border-color:var(--blue); color:var(--blue); }
.nav-pills .nav-link.active { background:var(--navy); border-color:var(--navy); color:#fff; }
.group-pills > .nav-pills .nav-link { font-weight:700; }
.group-pills > .nav-pills { border-bottom:1px solid var(--line); padding-bottom:.6rem; margin-bottom:.8rem; }

/* cards */
.card-box { background:var(--card); border-radius:var(--radius); box-shadow:var(--shadow); padding:14px; margin-bottom:16px; }
.ctrl { background:var(--card); border:1px solid var(--line); border-radius:var(--radius); padding:14px 18px 6px; margin-bottom:16px; }
.ctrl .form-group, .ctrl .shiny-input-container { margin-bottom:8px; }
.control-label, .form-label { font-weight:600; font-size:.85rem; color:#334155; }
.form-control, .form-select, .selectize-input { border-radius:9px !important; border:1px solid var(--line) !important; }
.form-control:focus, .form-select:focus { border-color:var(--blue) !important; box-shadow:0 0 0 3px rgba(37,99,235,.15) !important; }
.btn-default, .btn-primary { background:var(--blue) !important; border:none !important; color:#fff !important; border-radius:9px !important; font-weight:600; }
.btn-default:hover { background:var(--navy) !important; }

/* KPI */
.kpi-grid { display:grid; grid-template-columns:repeat(auto-fit,minmax(180px,1fr)); gap:14px; margin-bottom:16px; }
.kpi { display:flex; background:var(--card); border-radius:12px; box-shadow:var(--shadow); overflow:hidden; transition:transform .15s, box-shadow .15s; }
.kpi:hover { transform:translateY(-2px); box-shadow:0 10px 26px rgba(37,99,235,.16); }
.kpi-bar { width:5px; background:linear-gradient(180deg,var(--blue),var(--teal)); flex-shrink:0; }
.kpi-body { padding:12px 14px; min-width:0; }
.kpi-label { font-size:.68rem; text-transform:uppercase; letter-spacing:.06em; color:var(--muted); font-weight:600; margin-bottom:4px; }
.kpi-val { font-size:1.5rem; font-weight:700; color:var(--navy); line-height:1.15; }
.kpi-small { font-size:.9rem; font-weight:600; color:#1f2937; line-height:1.35; }

/* summary stat cards */
.stat-grid { display:grid; grid-template-columns:repeat(auto-fit,minmax(200px,1fr)); gap:14px; margin-bottom:16px; }
.stat { background:var(--card); border-radius:12px; box-shadow:var(--shadow); padding:16px 18px; border-top:4px solid var(--teal); }
.stat-big { font-size:1.9rem; font-weight:800; color:var(--navy); line-height:1; }
.stat-label { font-weight:600; margin-top:6px; }
.stat-sub { font-size:.8rem; color:var(--muted); }
.lead-card { background:var(--card); border-radius:var(--radius); box-shadow:var(--shadow); padding:16px 20px; margin-bottom:16px; }
.lead-card p { margin:0 0 .55rem; color:#334155; font-size:.93rem; }
.lead-card p:last-child { margin:0; }

.section-label { font-size:.82rem; font-weight:700; color:#334155; text-transform:uppercase; letter-spacing:.07em;
  margin:22px 0 10px; border-left:4px solid var(--blue); padding-left:10px; }

/* tables */
table.dataTable thead th { background:#1e3a8a; color:#fff; font-weight:600; font-size:.83rem; border-bottom:none !important; }
table.dataTable tbody tr:hover td { background:#eff6ff !important; }
table.dataTable td { font-size:.86rem; }
.ringkasan-dt td { white-space:normal !important; vertical-align:top; border:1px solid #cbd5e1 !important; }
.ringkasan-dt th { text-align:center; }
.dataTables_wrapper .dataTables_filter input { border-radius:8px; border:1px solid var(--line); padding:3px 8px; }

/* notes / interpretation / recommendations */
.note { background:#fffbeb; border-left:4px solid #d97706; border-radius:10px; padding:11px 15px; margin:4px 0 16px; font-size:.88rem; color:#78350f; }
.tafsir { background:linear-gradient(135deg,#eff6ff,#f0fdfa); border-left:4px solid var(--blue); border-radius:var(--radius);
  padding:18px 22px; margin:14px 0; font-size:.92rem; box-shadow:var(--shadow); }
.tafsir h5 { font-weight:700; color:var(--navy); margin-bottom:10px; }
.tafsir ul { margin-bottom:10px; }
.rekom { display:flex; gap:12px; align-items:flex-start; background:var(--card); border-radius:12px; box-shadow:var(--shadow);
  padding:13px 18px; margin-bottom:10px; border-left:4px solid var(--green,#16a34a); font-size:.92rem; }
.rekom.info { border-left-color: var(--blue); }
.rekom-ico { font-size:1.45rem; line-height:1; flex-shrink:0; }

.app-footer { text-align:center; color:#94a3b8; font-size:.8rem; margin:30px 0 8px; padding-top:14px; border-top:1px solid var(--line); }

@media (max-width:768px) {
  .hero { flex-wrap:wrap; } .hero-icon { width:46px; height:46px; font-size:1.7rem; }
  .hero-text h2 { font-size:1.1rem; } .kpi-grid { grid-template-columns:1fr 1fr; }
}
@media (max-width:480px) { .kpi-grid { grid-template-columns:1fr; } }
"

js <- "
Shiny.addCustomMessageHandler('i18n', function(m) {
  Object.keys(m).forEach(function(k) {
    if (k === '__sub')   { $('.brand-sub').text(m[k]); return; }
    if (k === '__title') { document.title = m[k]; return; }
    if (k === '__lang')  { $('.lang-lbl').text(m[k]); return; }
    var el = document.querySelector('a[data-value=\"' + k + '\"]');
    if (el) el.textContent = m[k];
  });
});
"

# ---- 7. UI --------------------------------------------------
ui <- page_navbar(
  title = tags$span(
    class = "brand",
    style = "display: flex; align-items: center; gap: 8px; white-space: nowrap;",
    tags$span(
      class = "brand-ico",
      "\U0001F30F"
    ),
    tags$span(
      class = "brand-wrap",
      style = "display: flex; flex-direction: column; line-height: 1.2;",
      tags$span(
        class = "brand-name",
        "Tourism Forecasting"
      ),
      tags$span(
        class = "brand-sub",
        TT("tagline", "en")
      )
    )
  ),
  id = "main_nav", window_title = "Tourism Forecasting Dashboard",
  theme = bs_theme(version = 5, primary = "#1e3a8a", success = "#16a34a", warning = "#d97706", danger = "#dc2626",
                   base_font = font_google("Inter", local = FALSE)),
  fillable = FALSE, lang = "en",
  header = tags$head(tags$style(HTML(css)), tags$script(HTML(js))),
  footer = uiOutput("footer_ui"),

  nav_panel(title = TT("nav_summary", "en"), value = "summary",
    div(class = "page-wrap", uiOutput("sum_hdr"), uiOutput("sum_stats"), uiOutput("sum_text"),
        uiOutput("sum_tblhdr"), div(class = "card-box", DTOutput("ringkasan_tabel")))),

  nav_panel(title = TT("nav_data", "en"), value = "data",
    div(class = "page-wrap", uiOutput("data_hdr"),
      div(class = "ctrl", fluidRow(
        column(7, selectInput("data_pilih", "Select dataset", choices = ds_choices("en"), width = "100%")),
        column(5, div(style = "margin-top:30px;", uiOutput("data_dl_ui"))))),
      uiOutput("data_kpi"),
      navset_pill(id = "data_tabs",
        nav_panel(TT("nav_dtbl", "en"), value = "d_tbl", div(class = "card-box", DTOutput("data_tabel"))),
        nav_panel(TT("nav_dstat", "en"), value = "d_stat", div(class = "card-box", DTOutput("data_stat")))))),

  nav_panel(title = TT("nav_viz", "en"), value = "viz",
    div(class = "page-wrap group-pills",
      navset_pill(id = "viz_group",
        nav_panel(TT("nav_int", "en"), value = "grp_int",
          navset_pill(id = "viz_int",
            nav_panel(TT("s_i1", "en"), value = "i1", viz_panel("i1", year_slider("i1_tahun", d1))),
            nav_panel(TT("s_i2", "en"), value = "i2",
              viz_panel("i2", radioButtons("i2_cl", "Confidence level", choices = c("80%" = "80", "90%" = "90", "95%" = "95", "99%" = "99"),
                                           selected = "95", inline = TRUE))),
            nav_panel(TT("s_i3", "en"), value = "i3", viz_panel("i3", plot2 = TRUE)),
            nav_panel(TT("s_i4", "en"), value = "i4", viz_panel("i4", plot2 = TRUE)),
            nav_panel(TT("s_i5", "en"), value = "i5",
              viz_panel("i5", selectInput("i5_metrik", "Metric type", choices = unique(d5$Metric_Type), width = "260px"), plot2 = TRUE)))),
        nav_panel(TT("nav_loc", "en"), value = "grp_loc",
          navset_pill(id = "viz_loc",
            nav_panel(TT("s_l1", "en"), value = "l1", viz_panel("l1", year_slider("l1_tahun", l1), plot2 = TRUE)),
            nav_panel(TT("s_l2", "en"), value = "l2", viz_panel("l2", plot2 = TRUE, note = TRUE)),
            nav_panel(TT("s_l3", "en"), value = "l3", viz_panel("l3", year_slider("l3_tahun", l3))),
            nav_panel(TT("s_l4", "en"), value = "l4",
              viz_panel("l4", tagList(
                radioButtons("l4_jenis", "Tourist type", choices = setNames(c("dom", "asing"), c("Domestic", "Foreign")), inline = TRUE),
                year_slider("l4_tahun", l4)))),
            nav_panel(TT("s_l5", "en"), value = "l5",
              viz_panel("l5", selectInput("l5_negara", "Origin country",
                                          choices = setNames(c("Malaysia", "India", "Austria", "SouthKorea"),
                                                             c("Malaysia", "India", "Austria", "South Korea")),
                                          width = "260px")))))))),

  nav_panel(title = TT("nav_reg", "en"), value = "reg",
    div(class = "page-wrap", uiOutput("reg_hdr"),
      div(class = "ctrl", fluidRow(
        column(4, selectInput("reg_data", "Dataset", choices = ds_choices("en"), selected = "lokal1", width = "100%")),
        column(3, selectInput("reg_y", "Y variable (to predict)", choices = NULL, width = "100%")),
        column(5, selectizeInput("reg_x", "X variable(s) (multiple allowed)", choices = NULL, multiple = TRUE, width = "100%")))),
      uiOutput("reg_kpi"), uiOutput("reg_tafsir"),
      div(class = "card-box", plotlyOutput("reg_plot", height = "420px")),
      div(class = "card-box", plotlyOutput("reg_resid", height = "320px")),
      uiOutput("reg_coef_hdr"), div(class = "card-box", DTOutput("reg_koef")),
      uiOutput("reg_pred_hdr"), uiOutput("reg_pred_ui"),
      uiOutput("reg_note_ui"))),

  nav_panel(title = TT("nav_biz", "en"), value = "biz",
    div(class = "page-wrap", uiOutput("biz_hdr"),
      div(class = "ctrl", selectInput("bis_pilih", "Select destination / journal", choices = ds_choices("en"), width = "480px")),
      uiOutput("bis_kpi"),
      div(class = "card-box", plotlyOutput("bis_profil", height = "340px")),
      div(class = "card-box", plotlyOutput("bis_tren", height = "340px")),
      uiOutput("biz_rek_hdr"), uiOutput("bis_rekom"),
      uiOutput("biz_form_hdr"), uiOutput("bis_bentuk"),
      uiOutput("biz_sum_hdr"), div(class = "card-box", DTOutput("bis_tabel")))),

  nav_spacer(),
  nav_item(div(class = "lang-box",
    tags$span(class = "lang-lbl", "Language"),
    selectInput("lang", NULL, choices = c("English" = "en", "Indonesia" = "id"),
                selected = "en", selectize = FALSE, width = "150px")))
)

# ---- 8. SERVER ----------------------------------------------
server <- function(input, output, session) {

  lang <- reactive({ if (is.null(input$lang)) "en" else input$lang })
  tx   <- function(k) TT(k, lang())
  pk   <- function(en, id) if (lang() == "en") en else id
  nf   <- function(x, d = 2) fmt(x, d, lang())
  tbl  <- function(df, page = 10) tabel(df, lang(), page)

  # ---- language switch: nav labels + control labels ----------
  observe({
    l <- lang()
    msg <- list(`__sub` = TT("tagline", l), `__title` = TT("win_title", l), `__lang` = TT("lang_label", l),
                summary = TT("nav_summary", l), data = TT("nav_data", l), viz = TT("nav_viz", l),
                reg = TT("nav_reg", l), biz = TT("nav_biz", l),
                grp_int = TT("nav_int", l), grp_loc = TT("nav_loc", l),
                d_tbl = TT("nav_dtbl", l), d_stat = TT("nav_dstat", l))
    for (k in c("i1","i2","i3","i4","i5","l1","l2","l3","l4","l5")) msg[[k]] <- TT(paste0("s_", k), l)
    session$sendCustomMessage("i18n", msg)

    keep <- function(id, default = NULL) { v <- isolate(input[[id]]); if (is.null(v)) default else v }
    updateSelectInput(session, "data_pilih", label = TT("data_pick", l), choices = ds_choices(l), selected = keep("data_pilih"))
    updateSelectInput(session, "reg_data", label = TT("reg_ds", l), choices = ds_choices(l), selected = keep("reg_data", "lokal1"))
    updateSelectInput(session, "bis_pilih", label = TT("biz_pick", l), choices = ds_choices(l), selected = keep("bis_pilih"))
    updateSelectInput(session, "reg_y", label = TT("reg_y", l))
    for (id in c("i1_tahun", "l1_tahun", "l3_tahun", "l4_tahun"))
      updateSliderInput(session, id, label = TT("year_range", l))
    updateRadioButtons(session, "i2_cl", label = TT("i2_cl", l), selected = keep("i2_cl", "95"))
    updateSelectInput(session, "i5_metrik", label = TT("i5_metric", l))
    updateRadioButtons(session, "l4_jenis", label = TT("l4_type", l),
                       choices = setNames(c("dom", "asing"), c(TT("l4_dom", l), TT("l4_for", l))),
                       selected = keep("l4_jenis", "dom"), inline = TRUE)
    updateSelectInput(session, "l5_negara", label = TT("l5_country", l),
                      choices = setNames(c("Malaysia", "India", "Austria", "SouthKorea"),
                                         c(TT("c_my", l), TT("c_in", l), TT("c_at", l), TT("c_kr", l))),
                      selected = keep("l5_negara", "Malaysia"))
  })

  output$footer_ui <- renderUI(div(class = "app-footer", HTML(tx("footer"))))

  # ---- viz headers / table headers (generated) ---------------
  ids    <- c("i1","i2","i3","i4","i5","l1","l2","l3","l4","l5")
  icons  <- c(i1 = "\U0001F1F9\U0001F1ED", i2 = "\U0001F1F8\U0001F1EC", i3 = "\U0001F1EE\U0001F1F3", i4 = "\U0001F4C8",
              i5 = "\U0001F1EA\U0001F1FA", l1 = "\U0001F3A1", l2 = "\U0001F3DD\uFE0F", l3 = "\U0001F333",
              l4 = "\U0001F3DB\uFE0F", l5 = "\U0001F30F")
  badges <- c(i1 = "Holt-Winters", i2 = "SARIMA", i3 = "Holt-Winters & SARIMA", i4 = "ARFIMA", i5 = "Combined Models",
              l1 = "Winters ES", l2 = "HW Multiplicative", l3 = "ARIMA", l4 = "Fuzzy Time Series", l5 = "Brown DES")
  for (id in ids) local({
    id <- id
    output[[paste0(id, "_hdr")]]    <- renderUI(hero(icons[[id]], tx(paste0("title_", id)), tx(paste0("desc_", id)), badges[[id]]))
    output[[paste0(id, "_tblhdr")]] <- renderUI(section(tx("tbl_data")))
  })
  output$l2_note <- renderUI(div(class = "note", tx("l2_note")))

  # ========== SUMMARY ==========
  output$sum_hdr <- renderUI(hero("\U0001F4DA", tx("sum_title"), tx("sum_p1")))
  output$sum_stats <- renderUI(div(class = "stat-grid",
    stat_card("10", tx("st_j"), tx("st_jd")),
    stat_card("72\u2013210", tx("st_n"), tx("st_nd")),
    stat_card("8+", tx("st_m"), tx("st_md")),
    stat_card("3\u20137%", tx("st_a"), tx("st_ad"))))
  output$sum_text <- renderUI(div(class = "lead-card", p(tx("sum_p2")), p(tx("sum_p3"))))
  output$sum_tblhdr <- renderUI(section(tx("sum_tbl")))
  output$ringkasan_tabel <- renderDT(tabel_ringkasan(lang()))

  # ========== DATA ==========
  output$data_hdr <- renderUI(hero("\U0001F5C2\uFE0F", tx("data_title"), tx("data_desc")))
  data_aktif <- reactive({ req(input$data_pilih); daftar_df[[input$data_pilih]] })
  output$data_kpi <- renderUI({
    df <- data_aktif()
    kpi_row(kpi(tx("data_rows"), nf(nrow(df), 0)), kpi(tx("data_cols"), nf(ncol(df), 0)),
            kpi(tx("data_num"), nf(sum(vapply(df, is.numeric, logical(1))), 0)),
            kpi(tx("data_na"), nf(sum(is.na(df)), 0)))
  })
  output$data_tabel <- renderDT(tbl(data_aktif(), 12))
  output$data_stat  <- renderDT(tbl(statistik(data_aktif(), lang()), 12))
  output$data_unduh <- downloadHandler(
    filename = function() paste0(input$data_pilih, ".csv"),
    content  = function(file) utils::write.csv(data_aktif(), file, row.names = FALSE))
  output$data_dl_ui <- renderUI(downloadButton("data_unduh", tx("data_dl")))

  # ========== I1 Thailand ==========
  i1f <- reactive({ req(input$i1_tahun); saring(d1, input$i1_tahun) })
  output$i1_kpi <- renderUI(kpi_row(
    kpi(tx("k_mape_full"), paste0(nf(d1$MAPE_Complete_Pct[1]), "%")), kpi(tx("k_mase_full"), nf(d1$MASE_Complete[1])),
    kpi(tx("k_mape_excl"), paste0(nf(d1$MAPE_Excl_COVID_Pct[1]), "%")), kpi(tx("k_mase_excl"), nf(d1$MASE_Excl_COVID[1])),
    kpi(tx("k_method"), d1$Method[1])))
  output$i1_plot <- renderPlotly({
    s <- setNames(c("Forecast_Complete_Dataset", "Forecast_Excluding_COVID_2020_2022"), c(tx("sr_full"), tx("sr_excl")))
    garis(i1f(), s, tx("pt_i1"), tx("y_visitors"))
  })
  output$i1_tabel <- renderDT(tbl(i1f()[, setdiff(names(i1f()), "Tanggal")]))

  # ========== I2 Singapore SARIMA ==========
  output$i2_kpi <- renderUI(kpi_row(kpi(tx("k_best_model"), d2$Best_Model[1]),
    kpi(tx("k_mape"), paste0(nf(d2$MAPE_Pct[1]), "%")), kpi("MASE", nf(d2$MASE[1]))))
  output$i2_plot <- renderPlotly({
    req(input$i2_cl); lv <- input$i2_cl
    lo <- d2[[paste0("CL", lv, "_Lower")]]; hi <- d2[[paste0("CL", lv, "_Upper")]]
    plot_ly(x = d2$Tanggal) %>%
      add_ribbons(ymin = lo, ymax = hi, name = paste0(tx("sr_ci_pref"), " ", lv, "%"),
                  line = list(color = "transparent"), fillcolor = "rgba(37,99,235,0.16)") %>%
      add_lines(y = d2$Model_Prediction, name = tx("sr_pred"), line = list(color = COL$navy, width = 2.5)) %>%
      tata(tx("pt_i2"), tx("y_arr"))
  })
  output$i2_tabel <- renderDT(tbl(d2[, setdiff(names(d2), "Tanggal")]))

  # ========== I3 India ==========
  output$i3_kpi <- renderUI(kpi_row(kpi(tx("k_best_model"), d3$Best_Model[1]),
    kpi(tx("k_mape_hw"), paste0(nf(d3$HW_MAPE_Pct[1]), "%")), kpi(tx("k_mape_sarima"), paste0(nf(d3$SARIMA_MAPE_Pct[1], 3), "%")),
    kpi(tx("k_mae_hw"), nf(d3$HW_MAE[1], 1)), kpi(tx("k_mae_sarima"), nf(d3$SARIMA_MAE[1], 1))))
  output$i3_plot <- renderPlotly(
    plot_ly(x = d3$Year, y = d3$Total_FTAs, type = "scatter", mode = "lines+markers", name = "Total FTA",
            line = list(color = COL$blue), marker = list(color = COL$blue)) %>%
      tata(tx("pt_i3"), "Total FTA", dtick = 2))
  output$i3_plot2 <- renderPlotly(
    plot_ly(x = d3$Year, y = d3$Q1_Jan_Mar_Pct, type = "bar", name = tx("q1"), marker = list(color = COL$navy)) %>%
      add_trace(y = d3$Q2_Apr_Jun_Pct, name = tx("q2"), marker = list(color = COL$blue)) %>%
      add_trace(y = d3$Q3_Jul_Sep_Pct, name = tx("q3"), marker = list(color = COL$teal)) %>%
      add_trace(y = d3$Q4_Oct_Dec_Pct, name = tx("q4"), marker = list(color = COL$amber)) %>%
      tata(tx("pt_i3b"), tx("y_pct"), dtick = 2) %>% layout(barmode = "stack"))
  output$i3_tabel <- renderDT(tbl(d3))

  # ========== I4 Singapore ARFIMA ==========
  output$i4_kpi <- renderUI(kpi_row(
    kpi(tx("k_mape_arfima"), paste0(nf(d4$ARFIMA_MAPE_Tranquil_Pct[1], 3), "%")),
    kpi(tx("k_mape_comb"), paste0(nf(d4$Combined_MAPE_Tranquil_Pct[1], 3), "%")),
    kpi(tx("k_mape_sarima"), paste0(nf(d4$SARIMA_MAPE_Tranquil_Pct[1], 3), "%"))))
  output$i4_plot <- renderPlotly({
    s <- setNames(c("Actual_Arrivals", "Forecast_ARFIMA", "Forecast_Combined", "Forecast_Seasonal_ARIMA"),
                  c(tx("sr_actual"), tx("sr_arfima"), tx("sr_comb"), tx("sr_sarima")))
    garis(d4, s, tx("pt_i4"), tx("y_arrivals"))
  })
  output$i4_plot2 <- renderPlotly(
    plot_ly(x = c(tx("sr_arfima"), tx("sr_comb"), tx("sr_sarima")),
            y = c(d4$ARFIMA_MAPE_Tranquil_Pct[1], d4$Combined_MAPE_Tranquil_Pct[1], d4$SARIMA_MAPE_Tranquil_Pct[1]),
            type = "bar", marker = list(color = c(COL$navy, COL$teal, COL$amber))) %>%
      tata(tx("pt_i4b"), "MAPE (%)") %>% layout(hovermode = "closest", showlegend = FALSE))
  output$i4_tabel <- renderDT(tbl(d4[, setdiff(names(d4), "Tanggal")]))

  # ========== I5 EU-27 ==========
  i5f <- reactive({ req(input$i5_metrik); x <- d5[d5$Metric_Type == input$i5_metrik, ]; x[order(x$Total_Rank_Sum), ] })
  output$i5_kpi <- renderUI({
    x <- i5f()
    kpi_row(kpi(tx("k_best_model"), x$Model_Name[1]), kpi(tx("k_best_rank"), nf(x$Total_Rank_Sum[1], 0)),
            kpi(tx("k_n_models"), nf(nrow(x), 0)), kpi(tx("k_region"), x$Region[1]))
  })
  output$i5_plot <- renderPlotly({
    x <- i5f()
    plot_ly(x = x$Total_Rank_Sum, y = factor(x$Model_Name, levels = rev(x$Model_Name)), type = "bar", orientation = "h",
            text = paste(tx("rank_w"), x$Overall_Rank), textposition = "outside", marker = list(color = COL$navy)) %>%
      layout(title = list(text = tx("pt_i5"), x = 0.01, font = list(size = 15, family = "Inter, sans-serif")),
             xaxis = list(title = tx("x_rs"), gridcolor = "#eef2f7"), yaxis = list(title = ""),
             margin = list(l = 230, t = 55, r = 60), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
  })
  output$i5_plot2 <- renderPlotly({
    x <- i5f(); m <- factor(x$Model_Name, levels = x$Model_Name)
    plot_ly(x = m, y = x$Rank_Sum_3M_NonResidents, type = "bar", name = tx("r3nr"), marker = list(color = COL$navy)) %>%
      add_trace(y = x$Rank_Sum_6M_NonResidents, name = tx("r6nr"), marker = list(color = COL$blue)) %>%
      add_trace(y = x$Rank_Sum_3M_Residents, name = tx("r3r"), marker = list(color = COL$teal)) %>%
      add_trace(y = x$Rank_Sum_6M_Residents, name = tx("r6r"), marker = list(color = COL$amber)) %>%
      layout(title = list(text = tx("pt_i5b"), x = 0.01, font = list(size = 15, family = "Inter, sans-serif")),
             barmode = "group", xaxis = list(title = "", tickangle = -30), yaxis = list(title = tx("y_rs"), gridcolor = "#eef2f7"),
             legend = list(orientation = "h", y = -0.5), margin = list(b = 150, t = 55),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
  })
  output$i5_tabel <- renderDT(tbl(i5f()))

  # ========== L1 Selecta ==========
  l1f <- reactive({ req(input$l1_tahun); saring(l1, input$l1_tahun) })
  output$l1_kpi <- renderUI(kpi_row(kpi(tx("k_mad"), nf(l1$Overall_MAD[1])), kpi(tx("k_method"), l1$Method[1]), kpi(tx("k_dest"), l1$Destination[1])))
  output$l1_plot <- renderPlotly({
    s <- setNames(c("Actual_Tourists", "Forecast_Tourists"), c(tx("sr_actual"), tx("sr_fc")))
    garis(l1f(), s, tx("pt_l1"), tx("y_tourists"))
  })
  output$l1_plot2 <- renderPlotly(
    plot_ly(x = l1f()$Tanggal, y = l1f()$Seasonal_St, type = "scatter", mode = "lines+markers", name = tx("sr_seas"),
            line = list(color = COL$teal), marker = list(color = COL$teal)) %>% tata(tx("pt_l1b"), tx("y_index")))
  output$l1_tabel <- renderDT(tbl(l1f()[, setdiff(names(l1f()), "Tanggal")]))

  # ========== L2 Grand Watu Dodol ==========
  output$l2_kpi <- renderUI(kpi_row(kpi(tx("k_best_model"), l2$Best_Model[1]),
    kpi(tx("k_best_mape"), paste0(nf(l2$Best_MAPE_Pct[1], 3), "%")), kpi(tx("k_best_mse"), nf(l2$Best_MSE[1], 3)),
    kpi(tx("k_mape_decomp"), paste0(nf(l2$Decomp_Mult_MAPE_Pct[1]), "%")), kpi(tx("k_mse_decomp"), nf(l2$Decomp_Mult_MSE[1], 3))))
  output$l2_plot <- renderPlotly({
    s <- setNames(c("Historical_Monthly_Mean", "Historical_Monthly_Max", "Historical_Monthly_Min"),
                  c(tx("sr_mean"), tx("sr_max"), tx("sr_min")))
    garis(l2_tahunan, s, tx("pt_l2"), tx("y_tourists"), x = "Tahun", dtick = 1)
  })
  output$l2_plot2 <- renderPlotly(
    plot_ly(x = l2_bulanan$Tanggal, y = l2_bulanan$Forecast_Tourists_HW_Mult, type = "bar", name = tx("sr_fc"),
            marker = list(color = COL$navy)) %>% tata(tx("pt_l2b"), tx("y_tourists")) %>% layout(hovermode = "closest"))
  output$l2_tabel <- renderDT(tbl(l2))

  # ========== L3 East Kalimantan ==========
  l3f <- reactive({ req(input$l3_tahun); saring(l3, input$l3_tahun) })
  output$l3_kpi <- renderUI(kpi_row(kpi(tx("k_acc"), paste0(nf(l3$Accuracy_Pct[1]), "%")), kpi(tx("k_method"), l3$Method[1]), kpi(tx("k_dest"), l3$Destination[1])))
  output$l3_plot <- renderPlotly({
    df <- l3f()
    plot_ly(x = df$Tanggal) %>%
      add_ribbons(ymin = df$CI_Low, ymax = df$CI_High, name = tx("sr_ci"), line = list(color = "transparent"), fillcolor = "rgba(13,148,136,0.18)") %>%
      add_lines(y = df$Actual_Tourists, name = tx("sr_actual"), line = list(color = COL$navy)) %>%
      add_lines(y = df$Forecast_Tourists_ARIMA, name = tx("sr_arima"), line = list(color = COL$red, dash = "dash")) %>%
      tata(tx("pt_l3"), tx("y_tourists"))
  })
  output$l3_tabel <- renderDT(tbl(l3f()[, setdiff(names(l3f()), "Tanggal")]))

  # ========== L4 Museum ==========
  l4f <- reactive({ req(input$l4_tahun); saring(l4, input$l4_tahun) })
  output$l4_kpi <- renderUI(kpi_row(kpi(tx("k_mape_dom"), paste0(nf(l4$Domestic_MAPE_Pct[1], 1), "%")),
    kpi(tx("k_mape_for"), paste0(nf(l4$Foreign_MAPE_Pct[1], 1), "%")), kpi(tx("k_method"), l4$Method[1])))
  output$l4_plot <- renderPlotly({
    req(input$l4_jenis)
    if (input$l4_jenis == "dom")
      garis(l4f(), setNames(c("Actual_Domestic_Tourists", "Forecast_Domestic_FTS"), c(tx("sr_ad"), tx("sr_fts"))), tx("pt_l4d"), tx("y_tourists"))
    else
      garis(l4f(), setNames(c("Actual_Foreign_Tourists", "Forecast_Foreign_FTS"), c(tx("sr_af"), tx("sr_fts"))), tx("pt_l4f"), tx("y_tourists"))
  })
  output$l4_tabel <- renderDT(tbl(l4f()[, setdiff(names(l4f()), "Tanggal")]))

  # ========== L5 Indonesia foreign visitors ==========
  neg_nama <- function(n) switch(n, Malaysia = tx("c_my"), India = tx("c_in"), Austria = tx("c_at"), SouthKorea = tx("c_kr"))
  output$l5_kpi <- renderUI({
    req(input$l5_negara); n <- input$l5_negara
    kpi_row(kpi(tx("k_a06"), paste0(nf(l5[[paste0(n, "_MAPE_Alpha06_Pct")]][1]), "%")),
            kpi(tx("k_a09"), paste0(nf(l5[[paste0(n, "_MAPE_Alpha09_Pct")]][1]), "%")),
            kpi(tx("k_avg_a06"), paste0(nf(l5$Avg_MAPE_Alpha06_Pct[1]), "%")))
  })
  output$l5_plot <- renderPlotly({
    req(input$l5_negara); n <- input$l5_negara
    df <- data.frame(Year = l5$Year, Aktual = l5[[paste0(n, "_Actual")]],
                     A06 = l5[[paste0(n, "_Forecast_Alpha06")]], A09 = l5[[paste0(n, "_Forecast_Alpha09")]])
    s <- setNames(c("Aktual", "A06", "A09"), c(tx("sr_actual"), tx("sr_a06"), tx("sr_a09")))
    garis(df, s, sprintf(tx("pt_l5"), neg_nama(n)), tx("y_wisman"), x = "Year", dtick = 1)
  })
  output$l5_tabel <- renderDT(tbl(l5))

  # ========== REGRESSION ==========
  output$reg_hdr <- renderUI(hero("\U0001F4CA", tx("reg_title"), tx("reg_desc")))
  output$reg_coef_hdr <- renderUI(section(tx("reg_coef")))
  output$reg_pred_hdr <- renderUI(section(tx("reg_pred")))
  output$reg_note_ui  <- renderUI(div(class = "note", tx("reg_note")))

  reg_df <- reactive({ req(input$reg_data); df <- daftar_df[[input$reg_data]]; df$t_indeks <- seq_len(nrow(df)); df })

  observeEvent(input$reg_data, {
    nm   <- setdiff(kol_num(reg_df()), "t_indeks")
    pref <- setdiff(nm, "Year")
    y0   <- if (length(pref) > 0) pref[1] else nm[1]
    updateSelectInput(session, "reg_y", choices = nm, selected = y0)
  })

  observe({
    req(input$reg_data, input$reg_y)
    lbl <- tx("reg_x")
    nm       <- setdiff(kol_num(reg_df()), c("t_indeks", input$reg_y))
    pilihan  <- c(setNames("t_indeks", tx("t_index")), setNames(nm, nm))
    terpilih <- intersect(isolate(input$reg_x), pilihan)
    if (length(terpilih) == 0) terpilih <- "t_indeks"
    updateSelectizeInput(session, "reg_x", label = lbl, choices = pilihan, selected = terpilih)
  })

  nama_x <- function(x) ifelse(x == "t_indeks", tx("t_short"), x)

  reg_model <- reactive({
    req(input$reg_data, input$reg_y)
    df <- reg_df(); y <- input$reg_y; xs <- setdiff(input$reg_x, y)
    validate(
      need(y %in% names(df), pk("Updating variable choices...", "Memperbarui pilihan variabel...")),
      need(length(xs) >= 1, pk("Select at least one X variable.", "Pilih minimal satu variabel X.")),
      need(all(xs %in% names(df)), pk("Updating variable choices...", "Memperbarui pilihan variabel...")))
    d <- df[, c(y, xs), drop = FALSE]
    d <- d[stats::complete.cases(d), , drop = FALSE]
    validate(
      need(nrow(d) >= length(xs) + 3, pk("Too few complete rows for regression (minimum: number of X + 3 rows).",
                                          "Data lengkap terlalu sedikit untuk regresi (minimal jumlah X + 3 baris).")),
      need(stats::sd(d[[y]]) > 0, pk("Y variable is constant in the available data.", "Variabel Y konstan pada data yang tersedia.")))
    f <- stats::as.formula(paste0("`", y, "` ~ ", paste0("`", xs, "`", collapse = " + ")))
    list(m = stats::lm(f, data = d), d = d, y = y, xs = xs)
  })

  reg_pF <- function(s) if (is.null(s$fstatistic)) NA_real_ else stats::pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE)

  kekuatan <- function(r2) {
    if (is.na(r2)) return(pk("undetermined", "tidak dapat ditentukan"))
    i <- if (r2 < 0.2) 1 else if (r2 < 0.4) 2 else if (r2 < 0.6) 3 else if (r2 < 0.8) 4 else 5
    pk(c("very weak", "weak", "moderate", "strong", "very strong")[i], c("sangat lemah", "lemah", "sedang", "kuat", "sangat kuat")[i])
  }

  output$reg_kpi <- renderUI({
    r <- reg_model(); s <- summary(r$m); fp <- reg_pF(s)
    kpi_row(kpi(tx("reg_r2"), nf(s$r.squared, 3)), kpi(tx("reg_adj"), nf(s$adj.r.squared, 3)),
            kpi(tx("reg_rmse"), nf(sqrt(mean(stats::residuals(r$m)^2)), 2)), kpi(tx("reg_obs"), nf(nrow(r$d), 0)),
            kpi(tx("reg_fp"), if (is.na(fp)) "-" else format.pval(fp, digits = 3, eps = 1e-4)))
  })

  output$reg_tafsir <- renderUI({
    r <- reg_model(); m <- r$m; d <- r$d; s <- summary(m); fp <- reg_pF(s)
    y <- r$y; xs <- r$xs; n <- nrow(d); berganda <- length(xs) > 1
    r2 <- s$r.squared; adj <- s$adj.r.squared; kuat <- kekuatan(r2)
    sig_f <- !is.na(fp) && fp < 0.05
    jenis <- if (berganda) pk("Multiple linear regression", "Regresi linear berganda") else pk("Simple linear regression", "Regresi linear sederhana")
    nama_ds <- unname(TT(paste0("ds_", input$reg_data), lang()))
    nama_xs <- paste(nama_x(xs), collapse = ", ")
    rata_y <- mean(d[[y]]); e <- stats::residuals(m); rmse <- sqrt(mean(e^2))
    rmse_pct <- if (rata_y != 0) rmse / abs(rata_y) * 100 else NA_real_

    ringkas <- pk(
      paste0("On dataset ", nama_ds, ", this ", tolower(jenis), " predicts ", y, " from ", nama_xs, " using ", nf(n, 0),
             " observations. The model explains ", nf(r2 * 100, 1), "% of the variation in ", y, " (", kuat, " relationship; adjusted R-squared ",
             nf(adj, 3), "). Overall the model is ", if (sig_f) "significant" else "not significant",
             " at the 5% level (F-test p-value = ", p_txt(fp), ")."),
      paste0("Pada dataset ", nama_ds, ", ", tolower(jenis), " ini memprediksi ", y, " dari ", nama_xs, " memakai ", nf(n, 0),
             " observasi. Model menjelaskan ", nf(r2 * 100, 1), "% variasi ", y, " (hubungan ", kuat, "; R kuadrat disesuaikan ", nf(adj, 3),
             "). Secara keseluruhan model ", if (sig_f) "signifikan" else "tidak signifikan", " pada taraf 5% (p-value uji F = ", p_txt(fp), ")."))

    kf <- s$coefficients; rn <- rownames(kf)
    per_x <- lapply(xs, function(x) {
      idx <- match(c(x, paste0("`", x, "`")), rn); idx <- idx[!is.na(idx)]
      if (length(idx) == 0)
        return(pk(paste0(nama_x(x), ": coefficient cannot be computed because this variable is perfectly correlated with another X variable."),
                  paste0(nama_x(x), ": koefisien tidak dapat dihitung karena variabel ini berkorelasi sempurna dengan variabel X lain.")))
      b <- kf[idx[1], 1]; p <- kf[idx[1], 4]
      arah <- if (b >= 0) pk("increases", "naik") else pk("decreases", "turun")
      dig <- if (abs(b) < 0.01) 4 else 2
      sig <- !is.na(p) && p < 0.05
      if (x == "t_indeks") {
        pers <- if (rata_y != 0) abs(b) / abs(rata_y) * 100 else NA_real_
        isi <- pk(paste0("Time trend: with each period step, ", y, " ", arah, " by ", nf(abs(b), dig), " units on average",
                         if (!is.na(pers)) paste0(" (about ", nf(pers, 1), "% of the mean of ", y, ")") else "", ". "),
                  paste0("Tren waktu: setiap pergantian satu periode, ", y, " rata-rata ", arah, " sebesar ", nf(abs(b), dig), " satuan",
                         if (!is.na(pers)) paste0(" (sekitar ", nf(pers, 1), "% dari rata-rata ", y, ")") else "", ". "))
        ket <- if (sig) pk(paste0("This linear trend is significant (p = ", p_txt(p), ")"), paste0("Tren linear ini signifikan (p = ", p_txt(p), ")"))
               else pk(paste0("No strong evidence of a linear trend (p = ", p_txt(p), ")"), paste0("Belum ada bukti kuat adanya tren linear (p = ", p_txt(p), ")"))
      } else {
        isi <- pk(paste0(x, ": for each 1-unit increase in ", x, if (berganda) " (other X variables held constant)" else "", ", ", y, " ", arah,
                         " by ", nf(abs(b), dig), " units on average. "),
                  paste0(x, ": setiap kenaikan 1 satuan ", x, if (berganda) " (variabel X lain dianggap tetap)" else "", ", ", y, " rata-rata ", arah,
                         " sebesar ", nf(abs(b), dig), " satuan. "))
        ket <- if (sig) pk(paste0("The effect is significant (p = ", p_txt(p), ")"), paste0("Pengaruhnya signifikan (p = ", p_txt(p), ")"))
               else pk(paste0("The effect is not significant (p = ", p_txt(p), ")"), paste0("Pengaruhnya tidak signifikan (p = ", p_txt(p), ")"))
      }
      paste0(isi, ket, ".")
    })

    ukuran <- if (is.na(rmse_pct)) "" else if (rmse_pct < 10) pk("small", "kecil") else if (rmse_pct < 25) pk("moderate", "sedang") else pk("large", "besar")
    ketepatan <- pk(
      paste0("The average prediction error (RMSE) is about ", nf(rmse, 2), " units",
             if (!is.na(rmse_pct)) paste0(", or about ", nf(rmse_pct, 1), "% of the mean of ", y, " (", nf(rata_y, 2), "). This is considered ", ukuran) else "", "."),
      paste0("Rata-rata kesalahan prediksi (RMSE) sekitar ", nf(rmse, 2), " satuan",
             if (!is.na(rmse_pct)) paste0(", atau sekitar ", nf(rmse_pct, 1), "% dari rata-rata ", y, " (", nf(rata_y, 2), "). Ini tergolong ", ukuran) else "", "."))

    waspada <- character(0)
    if (!is.na(r2) && r2 > 0.99)
      waspada <- c(waspada, pk("R-squared is almost 1. This usually happens when X and Y measure the same thing (e.g. actual vs forecast, or a column computed from Y), so this fit is not a meaningful finding.",
                               "R kuadrat hampir 1. Biasanya ini terjadi karena X dan Y mengukur hal yang sama (misalnya data aktual vs forecast, atau kolom yang dihitung dari Y), sehingga kecocokan ini bukan temuan yang bermakna."))
    if (n < 30)
      waspada <- c(waspada, pk(paste0("Only ", nf(n, 0), " observations (fewer than 30), so results are less stable and may change as data grows."),
                               paste0("Jumlah observasi hanya ", nf(n, 0), " (kurang dari 30), sehingga hasil kurang stabil dan bisa berubah jika data bertambah.")))
    if ("t_indeks" %in% xs && input$reg_data %in% c("intern5", "lokal2"))
      waspada <- c(waspada, pk("Row order in this dataset is not a pure time series, so variable t is of limited meaning.",
                               "Urutan baris pada dataset ini bukan deret waktu murni, jadi variabel t kurang bermakna."))
    if (n >= 3 && sum(e^2) > 0) {
      dw <- sum(diff(e)^2) / sum(e^2)
      if (dw < 1.5) waspada <- c(waspada, pk(paste0("Durbin-Watson statistic ", nf(dw, 2), ": residuals tend to be positively correlated across periods (common in time series). P-values are probably too optimistic, so interpret with care."),
                                             paste0("Statistik Durbin-Watson ", nf(dw, 2), ": sisaan cenderung berkorelasi positif antar periode (umum pada data deret waktu). P-value kemungkinan terlalu optimis, jadi tafsirkan dengan hati-hati.")))
      else if (dw > 2.5) waspada <- c(waspada, pk(paste0("Durbin-Watson statistic ", nf(dw, 2), ": residuals tend to be negatively correlated across periods, so interpret p-values with care."),
                                                  paste0("Statistik Durbin-Watson ", nf(dw, 2), ": sisaan cenderung berkorelasi negatif antar periode, jadi tafsirkan p-value dengan hati-hati.")))
    }
    if (n >= 3 && n <= 5000) {
      pn <- tryCatch(stats::shapiro.test(e)$p.value, error = function(err) NA_real_)
      if (!is.na(pn) && pn < 0.05)
        waspada <- c(waspada, pk(paste0("Residuals are not normally distributed (Shapiro-Wilk p = ", p_txt(pn), "), so p-values and confidence intervals are only rough approximations."),
                                 paste0("Sisaan tidak berdistribusi normal (uji Shapiro-Wilk p = ", p_txt(pn), "), sehingga p-value dan interval kepercayaan hanya perkiraan kasar.")))
    }
    if (berganda) {
      cm <- suppressWarnings(stats::cor(d[, xs, drop = FALSE]))
      mx <- suppressWarnings(max(abs(cm[upper.tri(cm)]), na.rm = TRUE))
      if (is.finite(mx) && mx > 0.9)
        waspada <- c(waspada, pk(paste0("Some X variables are very highly correlated (|r| = ", nf(mx, 2), "), so their individual effects are hard to separate."),
                                 paste0("Ada variabel X yang saling berkorelasi sangat tinggi (|r| = ", nf(mx, 2), "), sehingga koefisien masing-masing sulit dipisahkan pengaruhnya.")))
    }

    kesimpulan <- if (!sig_f) {
      pk(paste0("No significant linear relationship was found between ", nama_xs, " and ", y, " in this data. The model is not yet suitable for predicting ", y, "."),
         paste0("Pada data ini tidak ditemukan hubungan linear yang signifikan antara ", nama_xs, " dan ", y, ". Model ini belum layak dipakai untuk memprediksi ", y, "."))
    } else if (!is.na(r2) && r2 >= 0.6) {
      pk(paste0("There is a significant and ", kuat, " linear relationship between ", nama_xs, " and ", y, ". The model is reasonably suitable for describing patterns and rough predictions, bearing the cautions above in mind."),
         paste0("Terdapat hubungan linear yang signifikan dan ", kuat, " antara ", nama_xs, " dan ", y, ". Model cukup layak untuk menggambarkan pola dan membuat prediksi kasar, dengan memperhatikan catatan kewaspadaan."))
    } else {
      pk(paste0("The relationship is significant, but explanatory power is ", kuat, " (", nf(r2 * 100, 1), "%): most variation in ", y, " is explained by factors outside the model. Use it to see the direction of the relationship, not for precise prediction."),
         paste0("Hubungannya signifikan, tetapi daya jelasnya ", kuat, " (", nf(r2 * 100, 1), "%): sebagian besar variasi ", y, " dijelaskan faktor lain di luar model. Gunakan untuk melihat arah hubungan, bukan untuk prediksi yang presisi."))
    }

    div(class = "tafsir",
      h5(tx("reg_interp")),
      p(tags$strong(pk("Model summary. ", "Ringkasan model. ")), ringkas),
      p(tags$strong(pk("Effect of each X variable:", "Pengaruh tiap variabel X:"))),
      do.call(tags$ul, lapply(per_x, tags$li)),
      p(tags$strong(pk("Prediction accuracy. ", "Ketepatan prediksi. ")), ketepatan),
      if (length(waspada) > 0) tagList(p(tags$strong(pk("Things to watch out for:", "Hal yang perlu diwaspadai:"))),
                                       do.call(tags$ul, lapply(waspada, tags$li))),
      p(tags$strong(pk("Conclusion. ", "Kesimpulan. ")), kesimpulan))
  })

  reg_layout <- function(p, judul, xt, yt, leg = -0.2) {
    layout(p, title = list(text = judul, x = 0.01, font = list(size = 15, family = "Inter, sans-serif")),
           xaxis = list(title = xt, gridcolor = "#eef2f7"), yaxis = list(title = yt, gridcolor = "#eef2f7"),
           hovermode = "closest", legend = list(orientation = "h", y = leg), margin = list(t = 55),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
  }

  output$reg_plot <- renderPlotly({
    r <- reg_model(); m <- r$m; d <- r$d; y <- r$y
    if (length(r$xs) == 1) {
      x <- r$xs; xv <- d[[x]]
      validate(need(stats::sd(xv) > 0, pk("X variable is constant in the available data.", "Variabel X konstan pada data yang tersedia.")))
      grid <- data.frame(seq(min(xv), max(xv), length.out = 100)); names(grid) <- x
      pr <- stats::predict(m, newdata = grid, interval = "confidence")
      plot_ly() %>%
        add_ribbons(x = grid[[x]], ymin = pr[, "lwr"], ymax = pr[, "upr"], name = pk("95% confidence interval", "Interval kepercayaan 95%"),
                    line = list(color = "transparent"), fillcolor = "rgba(37,99,235,0.16)") %>%
        add_markers(x = xv, y = d[[y]], name = pk("Data", "Data"), marker = list(color = COL$navy)) %>%
        add_lines(x = grid[[x]], y = pr[, "fit"], name = pk("Regression line", "Garis regresi"), line = list(color = COL$red)) %>%
        reg_layout(pk(paste("Regression:", y, "vs", nama_x(x)), paste("Regresi:", y, "terhadap", nama_x(x))), nama_x(x), y)
    } else {
      f <- stats::fitted(m)
      plot_ly() %>%
        add_markers(x = f, y = d[[y]], name = "Data", marker = list(color = COL$navy)) %>%
        add_lines(x = range(f), y = range(f), name = pk("Perfect line (y = prediction)", "Garis sempurna (y = prediksi)"),
                  line = list(color = COL$red, dash = "dash")) %>%
        reg_layout(pk(paste("Actual vs model prediction:", y), paste("Aktual vs prediksi model:", y)),
                   pk("Predicted value", "Nilai prediksi"), pk(paste("Actual", y), paste("Aktual", y)))
    }
  })

  output$reg_resid <- renderPlotly({
    r <- reg_model(); f <- stats::fitted(r$m); e <- stats::residuals(r$m)
    plot_ly() %>%
      add_markers(x = f, y = e, name = "Residual", marker = list(color = COL$teal)) %>%
      add_lines(x = range(f), y = c(0, 0), name = pk("Zero", "Nol"), line = list(color = COL$red, dash = "dash")) %>%
      reg_layout(pk("Residual plot (ideally random around zero)", "Plot residual (idealnya acak di sekitar nol)"),
                 pk("Predicted value", "Nilai prediksi"), "Residual", -0.25)
  })

  output$reg_koef <- renderDT({
    r <- reg_model()
    k <- as.data.frame(summary(r$m)$coefficients)
    k <- cbind(Variable = rownames(k), k)
    names(k) <- if (lang() == "en") c("Variable", "Coefficient", "Std_error", "t_value", "p_value") else c("Variabel", "Koefisien", "Galat_baku", "t_hitung", "p_value")
    k[[1]] <- gsub("t_indeks", tx("t_short"), k[[1]])
    rownames(k) <- NULL
    k[-1] <- lapply(k[-1], signif, 4)
    datatable(k, rownames = FALSE, class = "stripe hover compact", options = list(dom = "t", scrollX = TRUE, language = dt_lang(lang())))
  })

  output$reg_pred_ui <- renderUI({
    r <- reg_model()
    if (length(r$xs) != 1) return(helpText(tx("reg_pred_na")))
    xv <- r$d[[r$xs]]
    awal <- if (r$xs == "t_indeks") max(xv) + 1 else max(xv)
    tagList(div(class = "ctrl",
      numericInput("reg_xbaru", pk(paste("Value of", nama_x(r$xs), "to predict"), paste("Nilai", nama_x(r$xs), "yang ingin diprediksi")),
                   value = awal, width = "320px")),
      uiOutput("reg_pred_hasil"))
  })

  output$reg_pred_hasil <- renderUI({
    r <- reg_model(); req(length(r$xs) == 1, input$reg_xbaru)
    nd <- data.frame(input$reg_xbaru); names(nd) <- r$xs
    p <- stats::predict(r$m, newdata = nd, interval = "prediction")
    div(class = "kpi", style = "max-width:440px;", div(class = "kpi-bar"),
      div(class = "kpi-body",
        div(class = "kpi-label", paste(pk("Prediction of", "Prediksi"), r$y)),
        div(class = "kpi-val", nf(p[1, "fit"])),
        div(class = "kpi-label", style = "margin-top:6px;",
            paste0(pk("95% prediction interval: ", "Interval prediksi 95%: "), nf(p[1, "lwr"]), pk(" to ", " s.d. "), nf(p[1, "upr"])))))
  })

  # ========== BUSINESS OPPORTUNITIES ==========
  output$biz_hdr      <- renderUI(hero("\U0001F4BC", tx("biz_title"), tx("biz_desc")))
  output$biz_rek_hdr  <- renderUI(section(tx("biz_rek")))
  output$biz_form_hdr <- renderUI(section(tx("biz_form")))
  output$biz_sum_hdr  <- renderUI(section(tx("biz_sum")))

  bisnis_hasil <- reactive({ req(input$bis_pilih); hitung_bisnis(input$bis_pilih, lang()) })

  output$bis_kpi <- renderUI({
    h <- bisnis_hasil()
    if (h$tipe == "ranking") {
      mt <- unique(d5$Metric_Type)
      return(do.call(kpi_row, lapply(mt, function(m) {
        x <- d5[d5$Metric_Type == m, ]
        kpi(paste(tx("k_best_in"), m), x$Model_Name[which.min(x$Total_Rank_Sum)])
      })))
    }
    tr_v <- tren_persen(h$seri_waktu, h$seri_y)
    tr_txt <- if (is.na(tr_v)) "-" else paste0(ifelse(tr_v > 0, "+", ""), nf(tr_v, 1), pk("% per year", "% per tahun"))
    jud <- switch(h$tipe, bulanan = c(tx("biz_peak"), tx("biz_trough")), kuartal = c(tx("biz_peak_q"), tx("biz_trough_q")),
                  segmen = c(tx("biz_top"), tx("biz_bot")))
    kpi_row(kpi(jud[1], h$label[which.max(h$nilai)]), kpi(jud[2], h$label[which.min(h$nilai)]),
            kpi(tx("biz_ratio"), paste0(nf(max(h$nilai, na.rm = TRUE) / min(h$nilai, na.rm = TRUE), 2), "x")),
            kpi(tx("biz_trend"), tr_txt))
  })

  output$bis_profil <- renderPlotly({
    h <- bisnis_hasil()
    validate(need(h$tipe != "ranking", tx("biz_rank_msg")))
    n <- length(h$nilai); k <- if (n >= 8) 3 else 1
    r <- rank(-h$nilai, ties.method = "first", na.last = "keep")
    warna <- rep(COL$navy, n)
    warna[which(r <= k)] <- COL$green
    warna[which(r > max(r, na.rm = TRUE) - k)] <- COL$red
    yl <- switch(h$tipe, bulanan = pk("Seasonal index (100 = average)", "Indeks musiman (100 = rata-rata)"),
                 kuartal = pk("Average share of visits (%)", "Rata-rata porsi kunjungan (%)"),
                 segmen = pk("Average visits per year", "Rata-rata kunjungan per tahun"))
    jd <- switch(h$tipe,
                 bulanan = pk("Seasonal pattern by month (green = highest, red = lowest)", "Pola musiman per bulan (hijau = tertinggi, merah = terendah)"),
                 kuartal = pk("Seasonal pattern by quarter (green = highest, red = lowest)", "Pola musiman per kuartal (hijau = tertinggi, merah = terendah)"),
                 segmen = pk("Tourist origin markets (green = largest, red = smallest)", "Pasar asal wisatawan (hijau = terbesar, merah = terkecil)"))
    plot_ly(x = factor(h$label, levels = h$label), y = h$nilai, type = "bar", marker = list(color = warna)) %>%
      tata(jd, yl) %>% layout(showlegend = FALSE, hovermode = "closest")
  })

  output$bis_tren <- renderPlotly({
    h <- bisnis_hasil()
    validate(need(h$tipe != "ranking", tx("biz_rank_msg")))
    ok <- !is.na(h$seri_y) & !is.na(h$seri_waktu)
    p <- plot_ly(x = h$seri_x[ok], y = h$seri_y[ok], type = "scatter", mode = "lines+markers", name = h$y_nama,
                 line = list(color = COL$blue), marker = list(color = COL$blue))
    if (sum(ok) >= 3) {
      fit <- stats::lm(h$seri_y[ok] ~ h$seri_waktu[ok])
      p <- add_lines(p, x = h$seri_x[ok], y = stats::fitted(fit), name = pk("Trend line", "Garis tren"),
                     line = list(color = COL$red, dash = "dash"))
    }
    tata(p, paste(pk("Trend:", "Tren:"), h$y_nama), pk("Count", "Jumlah"))
  })

  rekom <- function(icon, ..., cls = "") div(class = paste("rekom", cls), div(class = "rekom-ico", icon), div(...))

  output$bis_rekom <- renderUI({
    h <- bisnis_hasil()
    if (h$tipe == "ranking") {
      x <- d5[d5$Metric_Type == unique(d5$Metric_Type)[1], ]
      return(div(
        rekom("\U0001F3C6", tags$strong(pk("Model ranking: ", "Model ranking: ")),
              pk("Use the top-ranked model to forecast demand (room capacity, staffing, promotion budget).",
                 "Gunakan model berperingkat teratas untuk memprakirakan permintaan (kapasitas kamar, staf, anggaran promosi).")),
        rekom("\U0001F50D", tags$strong("Google Trends: "),
              pk("Models that use online search data (Google Trends) are worth considering as an early demand signal.",
                 "Model yang memanfaatkan data pencarian online (Google Trends) layak dipertimbangkan sebagai sinyal awal permintaan.")),
        rekom("\U0001F4CA", tags$strong(paste0(pk("Best model for ", "Model terbaik pada "), x$Metric_Type[1], ": ")),
              x$Model_Name[which.min(x$Total_Rank_Sum)])))
    }
    k <- if (length(h$nilai) >= 8) 3 else 1
    ord <- order(h$nilai, decreasing = TRUE, na.last = NA)
    tinggi <- h$label[head(ord, k)]; rendah <- h$label[tail(ord, k)]
    rasio <- max(h$nilai, na.rm = TRUE) / min(h$nilai, na.rm = TRUE)
    tr_v <- tren_persen(h$seri_waktu, h$seri_y)
    cards <- list()
    if (h$tipe %in% c("bulanan", "kuartal")) {
      satuan <- if (h$tipe == "bulanan") pk("month", "bulan") else pk("quarter", "kuartal")
      cards <- list(
        rekom("\U0001F525", tags$strong(paste0(pk("Peak season (", "Musim ramai ("), satuan, "): ")), tags$em(paste(tinggi, collapse = ", ")),
              pk(". Prepare stock, extra staff and capacity; apply dynamic package pricing.",
                 ". Siapkan stok, tenaga kerja tambahan, dan kapasitas; terapkan harga paket dinamis.")),
        rekom("\U0001F4A4", tags$strong(paste0(pk("Low season (", "Musim sepi ("), satuan, "): ")), tags$em(paste(rendah, collapse = ", ")),
              pk(". Run promotions, bundles or events; use the time for facility maintenance and staff training.",
                 ". Jalankan promo, paket bundling, atau event; manfaatkan untuk perawatan fasilitas dan pelatihan staf.")),
        rekom("\U0001F4CF", tags$strong(pk("Peak-to-trough gap: ", "Selisih puncak dan terendah: ")),
              pk(paste0("about ", nf(rasio, 2), " times. "), paste0("sekitar ", nf(rasio, 2), " kali. ")),
              if (rasio >= 1.3) pk("Fluctuation is large, so cash flow and purchasing should be planned by season.",
                                   "Fluktuasi cukup besar, jadi arus kas dan pembelian bahan perlu direncanakan per musim.")
              else pk("Fluctuation is small, so demand tends to be stable throughout the year.",
                      "Fluktuasi relatif kecil, sehingga permintaan cenderung stabil sepanjang tahun.")))
    } else {
      cards <- list(
        rekom("\U0001F3AF", tags$strong(pk("Priority market: ", "Pasar prioritas: ")), tags$em(tinggi[1]),
              pk(". Focus promotion, service languages and product packages on this segment.",
                 ". Fokuskan promosi, bahasa layanan, dan paket produk pada segmen ini.")),
        rekom("\U0001F331", tags$strong(pk("Market with growth potential: ", "Pasar dengan potensi pengembangan: ")), tags$em(rendah[1]),
              pk(". Diversifying markets reduces dependence on a single origin country.",
                 ". Diversifikasi pasar mengurangi ketergantungan pada satu negara asal.")))
    }
    if (!is.na(tr_v)) {
      icon <- if (tr_v > 2) "\U0001F4C8" else if (tr_v < -2) "\U0001F4C9" else "\U0001F4B9"
      txt <- if (tr_v > 2) pk(paste0("Upward trend of about ", nf(tr_v, 1), "% per year: opportunity to expand capacity and develop new products."),
                              paste0("Tren naik sekitar ", nf(tr_v, 1), "% per tahun: peluang ekspansi kapasitas dan pengembangan produk baru."))
             else if (tr_v < -2) pk(paste0("Downward trend of about ", nf(abs(tr_v), 1), "% per year: focus on efficiency, market diversification and better service quality."),
                                    paste0("Tren turun sekitar ", nf(abs(tr_v), 1), "% per tahun: fokus pada efisiensi, diversifikasi pasar, dan peningkatan kualitas layanan."))
             else pk("Trend is relatively flat: focus on increasing length of stay and spending per tourist.",
                     "Tren relatif datar: fokus pada peningkatan lama tinggal dan belanja per wisatawan.")
      cards <- c(cards, list(rekom(icon, tags$strong(pk("Trend: ", "Tren: ")), txt)))
    }
    if (!is.null(h$catatan)) cards <- c(cards, list(rekom("\u26A0\uFE0F", tags$em(h$catatan))))
    do.call(tagList, cards)
  })

  output$bis_bentuk <- renderUI({
    b <- peluang_df(lang()); b <- b[b$Kunci == input$bis_pilih, ]
    req(nrow(b) == 1)
    div(
      rekom("\U0001F465", tags$strong(pk("Market segment: ", "Segmen pasar: ")), b$Segmen_pasar, cls = "info"),
      rekom("\U0001F3EA", tags$strong(pk("Business forms: ", "Bentuk bisnis: ")), b$Bentuk_bisnis, cls = "info"),
      rekom("\U0001F4D1", tags$strong(pk("Data basis: ", "Dasar dari data: ")), b$Dasar_data, cls = "info"))
  })

  output$bis_tabel <- renderDT({
    l <- lang()
    tb <- peluang_df(l)[, c("Destinasi", "Segmen_pasar", "Bentuk_bisnis", "Dasar_data")]
    names(tb) <- if (l == "en") c("Destination", "Market segment", "Business forms", "Data basis")
                 else c("Destinasi", "Segmen pasar", "Bentuk bisnis", "Dasar dari data")
    tabel(tb, l)
  })
}

shinyApp(ui, server)
