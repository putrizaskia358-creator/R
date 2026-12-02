# 1. Load Packages -------------------------------------------------------------
suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(bsicons)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(plotly)
  library(DT)
  library(scales)
  library(stringr)
})

# 2. Konfigurasi Warna & Konstanta (Palet: Merino, Rock Blue, Venice Blue) -------
# Palet Utama:
# - Merino:      #F5EEDD (Warm cream / soft neutral background)
# - Rock Blue:   #84B3CE (Muted steel-sky blue / secondary accent)
# - Venice Blue: #16587B (Deep ocean navy / primary brand)
# - Warm Ochre:  #C49A6C (Tonal turunan Merino dengan kontras tinggi untuk grafik)

COUNTRY_COLORS <- c(
  "Singapura" = "#16587B", # Venice Blue
  "Malaysia"  = "#84B3CE", # Rock Blue
  "Thailand"  = "#C49A6C", # Warm Merino Ochre
  "Singapore" = "#16587B", # Venice Blue (EN)
  "Singapura"    = "#16587B",
  "Malaysia"     = "#84B3CE",
  "Thailand"     = "#C49A6C",
  "Singapore"    = "#16587B"
)

COUNTRY_COLORS <- c(
  "Singapura" = "#16587B", # Venice Blue
  "Malaysia"  = "#84B3CE", # Rock Blue
  "Thailand"  = "#C49A6C", # Warm Merino Ochre
  "Singapore" = "#16587B"  # Venice Blue (EN)
)

clean_country_name <- function(country_vec, is_en = FALSE, include_flag = FALSE) {
  raw <- trimws(as.character(country_vec))

  # Hapus hanya prefix kode negara jika diikuti spasi, garis bawah, atau tanda hubung
  raw <- gsub("^(SG|MY|TH)[ _-]+", "", raw, ignore.case = TRUE)
  raw <- gsub("^(🇸🇬|🇲🇾|🇹🇭)[ ]*", "", raw)
  raw <- gsub("[🇸🇬🇲🇾🇹🇭]", "", raw)
  raw <- trimws(raw)

  # Standarisasi nama negara penuh tanpa singkatan
  key <- tolower(raw)
  base_country <- ifelse(
    key %in% c("singapura", "singapore", "sg"),
    if (is_en) "Singapore" else "Singapura",
    ifelse(
      key %in% c("malaysia", "my"),
      "Malaysia",
      ifelse(
        key %in% c("thailand", "ailand", "th"),
        "Thailand",
        raw
      )
    )
  )

  if (!include_flag) {
    return(base_country)
  }

  flag_map <- c(
    "Singapura" = "Singapura",
    "Singapore" = "Singapore",
    "Malaysia"  = "Malaysia",
    "Thailand"  = "Thailand"
  )

  res <- flag_map[base_country]
  ifelse(is.na(res), base_country, unname(res))
}

PHASE_ORDER <- c("Pra-Pandemi", "Pandemi", "Pemulihan", "Pasca-Pemulihan")
MONTH_ORDER <- c(
  "Januari", "Februari", "Maret", "April", "Mei", "Juni",
  "Juli", "Agustus", "September", "Oktober", "November", "Desember"
)

NUMERIC_VARS <- c(
  "Jumlah kunjungan",
  "Rata_Rata_Pengeluaran_USD",
  "Estimasi_Total_Pengeluaran_USD",
  "Rata_Rata_Lama_Tinggal_Hari",
  "Lead_Time_Pemesanan_Hari",
  "Persentase_Pesawat_Udara",
  "Persentase_Tujuan_Liburan",
  "Persentase_Wisatawan_Berulang",
  "Preferensi_Layanan_Halal_Persen",
  "Indeks_Kepuasan_Wisatawan"
)

# 3. Kamus Bilingual (ID / EN) -------------------------------------------------
DICT <- list(
  ID = list(
    app_title      = "✈️ IndoTravel Analytics",
    app_subtitle   = "Singapura • Malaysia • Thailand",
    nav_overview   = "Perkembangan & Tren",
    nav_patterns   = "Pola Perjalanan",
    nav_profile    = "Karakteristik Wisatawan",
    nav_business   = "Peluang Bisnis",
    nav_stats      = "Lab Statistik & Regresi",
    nav_insights   = "Insight & Strategi",
    sb_title       = "Panel Filter Global",
    sb_grp_data    = "Sumber Data & Agregasi",
    sb_grp_filter  = "Filter Wilayah & Periode",
    sb_grp_action  = "Aksi Cepat",
    sb_upload      = "Unggah Dataset CSV (Opsional)",
    sb_country     = "Negara Tujuan",
    sb_year        = "Rentang Tahun",
    sb_phase       = "Fase Periode",
    sb_season      = "Musim Perjalanan",
    sb_agg         = "Mode Agregasi Data",
    agg_auto       = "Otomatis (Bebas Duplikasi)",
    agg_monthly    = "Bulanan Saja",
    agg_all        = "Semua Baris Mentah",
    sb_reset       = "Reset Filter",
    sb_download    = "Unduh Data Terfilter (CSV)",
    rows_badge     = "Baris aktif",
    kpi_visits     = "Total Kunjungan Wisatawan",
    kpi_market     = "Estimasi Nilai Pasar (USD)",
    kpi_spend      = "Rata-rata Pengeluaran / Orang",
    kpi_alos       = "Rata-rata Lama Tinggal & Kepuasan",
    kpi_sub_visits = "Akumulasi kunjungan sesuai filter",
    kpi_sub_market = "Total potensi belanja outbound",
    kpi_sub_spend  = "Rata-rata pengeluaran per perjalanan",
    kpi_sub_alos   = "Indeks kepuasan rata-rata",
    c1_title       = "Perkembangan Jumlah Kunjungan Tahunan per Negara (2016–2025)",
    c1_sub         = "Memantau pertumbuhan historis, kontraksi pandemi, dan laju pemulihan outbound Indonesia",
    c2_title       = "Perbandingan Volume Kunjungan Antar Fase Periode",
    c2_sub         = "Evaluasi pergeseran skala pasar dari Pra-Pandemi hingga Pasca-Pemulihan",
    c3_title       = "Pangsa Pasar Kunjungan vs Estimasi Nilai Pasar (USD)",
    c3_sub         = "Komparasi volume wisatawan terhadap kontribusi ekonomi per negara tujuan",
    p1_title       = "Peta Musiman Kunjungan Bulanan (Heatmap Bulan × Tahun)",
    p1_sub         = "Identifikasi pola Peak Season (Jun–Jul, Des–Jan) dan Low Season lintas tahun",
    p2_title       = "Evolusi Kanal Pemesanan dari Waktu ke Waktu",
    p2_sub         = "Transformasi dari Agen Perjalanan konvensional menuju OTA & Direct Booking",
    p3_title       = "Perubahan Lama Tinggal (ALOS) & Lead Time Pemesanan",
    p3_sub         = "Perbandingan durasi kunjungan (hari) dan waktu persiapan pemesanan (hari)",
    p4_title       = "Distribusi Moda Transportasi & Dominasi Pesawat Udara",
    p4_sub         = "Proporsi penggunaan pesawat udara, kapal ferry, dan jalur darat lintas batas",
    k1_title       = "Pergeseran Demografi Usia Wisatawan Antar Fase",
    k1_sub         = "Dominasi Milenial dan akselerasi segmen Gen Z pada era pasca-pemulihan",
    k2_title       = "Komposisi Tujuan Perjalanan Utama per Negara",
    k2_sub         = "Diferensiasi motivasi: Liburan, Belanja/Kuliner, Wisata Medis, MICE & VFR",
    k3_title       = "Tipe Rombongan & Hub Kota Asal Keberangkatan",
    k3_sub         = "Profil kelompok perjalanan dan sebaran pintu keberangkatan utama Indonesia",
    k4_title       = "Tingkat Loyalitas (Repeat Visitor) & Porsi Liburan (%)",
    k4_sub         = "Mengukur potensi retensi pelanggan dan orientasi wisata rekreasi",
    b1_title       = "Matriks Nilai Strategis: Pengeluaran vs Kepuasan vs Volume Pasar",
    b1_sub         = "Ukuran gelembung mencerminkan total potensi pasar (USD) per negara dan fase",
    b2_title       = "Transformasi Metode Pembayaran & Adopsi QRIS Cross-Border",
    b2_sub         = "Pergeseran drastis dari Tunai menuju E-Wallet / QRIS Lintas Negara",
    b3_title       = "Kategori Pengeluaran Terbesar & Preferensi Akomodasi",
    b3_sub         = "Pemetaan alokasi dompet wisatawan untuk penentuan produk bisnis",
    b4_title       = "Tren Permintaan Layanan Wisata Ramah Muslim / Halal (%)",
    b4_sub         = "Indikator peluang sertifikasi halal, kuliner muslim-friendly, dan paket khusus",
    s1_title       = "Studio Analisis Regresi Linier OLS Interaktif",
    s1_sub         = "Estimasi parameter model regresi, pengujian signifikansi, pita keyakinan 95%, dan proyeksi tren",
    s2_title       = "Matriks Korelasi Pearson Antar Variabel Numerik",
    s2_sub         = "Deteksi cepat hubungan positif/negatif terkuat pada dataset",
    s3_title       = "Ringkasan Statistik Deskriptif per Negara Tujuan",
    s4_title       = "Eksplorasi Tabel Data Interaktif",
    reg_mode       = "Mode Garis Regresi",
    reg_pooled     = "Gabungan (Pooled OLS)",
    reg_country    = "Per Negara Tujuan",
    reg_ci         = "Pita Keyakinan 95% (CI)",
    reg_eq_title   = "Persamaan Model Regresi",
    reg_r2_title   = "Kebaikan Suai (R²)",
    reg_sig_title  = "Signifikansi Model (p-value)",
    reg_rse_title  = "Residual Std. Error & Sampel",
    reg_table_title = "Tabel Estimasi Parameter & Koefisien Regresi",
    reg_interp_title = "Interpretasi Statistik & Implikasi Bisnis",
    ins_header     = "Interpretasi Strategis & Rekomendasi Peluang Bisnis",
    ins_sub        = "Dihasilkan secara dinamis berdasarkan filter aktif pada dashboard untuk mendukung keputusan bisnis berbasis data.",
    ins_dl_btn     = "Unduh Ringkasan Insight (.md)",
    no_data        = "Tidak ada data yang cocok dengan kombinasi filter saat ini. Silakan ubah atau reset filter di sidebar.",
    var_x          = "Variabel X (Independen)",
    var_y          = "Variabel Y (Dependen)",
    days_unit      = "Hari",
    visits_unit    = "Kunjungan"
  ),
  EN = list(
    app_title      = "✈️ IndoTravel Analytics",
    app_subtitle   = "Singapore • Malaysia • Thailand",
    nav_overview   = "Growth & Trends",
    nav_patterns   = "Travel Patterns",
    nav_profile    = "Traveler Profile",
    nav_business   = "Business Opportunities",
    nav_stats      = "Statistics & Regression Lab",
    nav_insights   = "Insights & Strategy",
    sb_title       = "Global Filter Panel",
    sb_grp_data    = "Data Source & Aggregation",
    sb_grp_filter  = "Destination & Period Filter",
    sb_grp_action  = "Quick Actions",
    sb_upload      = "Upload CSV Dataset (Optional)",
    sb_country     = "Destination Country",
    sb_year        = "Year Range",
    sb_phase       = "Period Phase",
    sb_season      = "Travel Season",
    sb_agg         = "Data Aggregation Mode",
    agg_auto       = "Auto (Deduplicated)",
    agg_monthly    = "Monthly Only",
    agg_all        = "All Raw Rows",
    sb_reset       = "Reset Filters",
    sb_download    = "Download Filtered CSV",
    rows_badge     = "Active rows",
    kpi_visits     = "Total Outbound Visits",
    kpi_market     = "Estimated Market Value (USD)",
    kpi_spend      = "Average Spend / Traveler",
    kpi_alos       = "Avg Length of Stay & Satisfaction",
    kpi_sub_visits = "Cumulative visits matching filters",
    kpi_sub_market = "Total outbound spending potential",
    kpi_sub_spend  = "Average expenditure per trip",
    kpi_sub_alos   = "Average satisfaction index",
    c1_title       = "Annual Outbound Visit Trajectory by Destination (2016–2025)",
    c1_sub         = "Tracking historical expansion, pandemic shock, and post-COVID recovery momentum",
    c2_title       = "Visit Volume Comparison Across Period Phases",
    c2_sub         = "Evaluating market scale shifts from Pre-Pandemic to Post-Recovery",
    c3_title       = "Market Share: Visit Volume vs Economic Value (USD)",
    c3_sub         = "Comparing headcount volume against total spending contribution by country",
    p1_title       = "Monthly Seasonality Heatmap (Month × Year)",
    p1_sub         = "Pinpointing Peak Season (Jun–Jul, Dec–Jan) and Low Season windows",
    p2_title       = "Evolution of Booking Channels Over Time",
    p2_sub         = "Structural shift from offline travel agencies toward OTAs & direct bookings",
    p3_title       = "Length of Stay (ALOS) & Booking Lead Time Trends",
    p3_sub         = "Tracking trip duration (days) alongside advance booking windows (days)",
    p4_title       = "Transportation Mode Mix & Air Travel Share",
    p4_sub         = "Split across air travel, ferry crossings, and cross-border land transit",
    k1_title       = "Demographic Age Cohort Shift Across Phases",
    k1_sub         = "Millennial core dominance and rising Gen Z outbound travel share",
    k2_title       = "Primary Travel Purpose Breakdown by Destination",
    k2_sub         = "Motivation split: Leisure, Shopping/Culinary, Medical Tourism, MICE & VFR",
    k3_title       = "Travel Party Type & Major Departure Hubs",
    k3_sub         = "Group composition and primary Indonesian departure cities",
    k4_title       = "Repeat Visitor Loyalty & Leisure Share (%)",
    k4_sub         = "Measuring customer retention potential and leisure orientation",
    b1_title       = "Strategic Opportunity Matrix: Spend vs Satisfaction vs Market Size",
    b1_sub         = "Bubble size represents estimated total market value (USD) per country & phase",
    b2_title       = "Payment Method Evolution & QRIS Cross-Border Adoption",
    b2_sub         = "Rapid transition from Cash toward E-Wallets & Cross-Border QRIS",
    b3_title       = "Top Spending Categories & Accommodation Preferences",
    b3_sub         = "Mapping wallet allocation to guide tourism product development",
    b4_title       = "Muslim-Friendly / Halal Service Preference Trend (%)",
    b4_sub         = "Demand signal for halal-certified dining, hospitality, and curated packages",
    s1_title       = "Interactive OLS Linear Regression Studio",
    s1_sub         = "Regression parameter estimation, hypothesis testing, 95% confidence bands, and trend projections",
    s2_title       = "Pearson Correlation Matrix (Numeric Indicators)",
    s2_sub         = "Instantly detect strongest positive and negative statistical drivers",
    s3_title       = "Descriptive Statistics Summary by Destination",
    s4_title       = "Interactive Data Explorer",
    reg_mode       = "Regression Line Mode",
    reg_pooled     = "Pooled OLS Fit",
    reg_country    = "By Destination Country",
    reg_ci         = "Display 95% Confidence Band (CI)",
    reg_eq_title   = "Model Equation",
    reg_r2_title   = "Goodness of Fit (R²)",
    reg_sig_title  = "Model Significance (p-value)",
    reg_rse_title  = "Residual Std. Error & Sample",
    reg_table_title = "Regression Parameter Estimates & Coefficients Table",
    reg_interp_title = "Statistical Interpretation & Business Takeaways",
    ins_header     = "Strategic Interpretation & Business Opportunity Playbook",
    ins_sub        = "Dynamically generated from your active dashboard filters to turn statistics into actionable strategy.",
    ins_dl_btn     = "Download Insight Brief (.md)",
    no_data        = "No records match the current filter selection. Please adjust or reset filters in the sidebar.",
    var_x          = "X Variable (Independent)",
    var_y          = "Y Variable (Dependent)",
    days_unit      = "Days",
    visits_unit    = "Visits"
  )
)

# Dukungan akses case-insensitive ('id' / 'en' / 'ID' / 'EN')
DICT$id <- DICT$ID
DICT$en <- DICT$EN

# 4. Helper Functions ----------------------------------------------------------
clean_dataset <- function(df) {
  df %>%
    mutate(
      Tahun = as.integer(Tahun),
      Periode = str_trim(as.character(Periode)),
      `Negara Tujuan` = str_trim(as.character(`Negara Tujuan`)),
      `Jenis Periode` = str_trim(as.character(`Jenis Periode`)),
      Fase_Periode = factor(Fase_Periode, levels = PHASE_ORDER),
      `Jumlah kunjungan` = as.numeric(`Jumlah kunjungan`),
      Rata_Rata_Pengeluaran_USD = as.numeric(Rata_Rata_Pengeluaran_USD),
      Estimasi_Total_Pengeluaran_USD = as.numeric(Estimasi_Total_Pengeluaran_USD),
      Rata_Rata_Lama_Tinggal_Hari = as.numeric(Rata_Rata_Lama_Tinggal_Hari),
      Lead_Time_Pemesanan_Hari = as.numeric(Lead_Time_Pemesanan_Hari),
      Persentase_Pesawat_Udara = as.numeric(Persentase_Pesawat_Udara),
      Persentase_Tujuan_Liburan = as.numeric(Persentase_Tujuan_Liburan),
      Persentase_Wisatawan_Berulang = as.numeric(Persentase_Wisatawan_Berulang),
      Preferensi_Layanan_Halal_Persen = as.numeric(Preferensi_Layanan_Halal_Persen),
      Indeks_Kepuasan_Wisatawan = as.numeric(Indeks_Kepuasan_Wisatawan)
    )
}

load_default_dataset <- function() {
  candidate_files <- c(
    "data_set_wisatawan_indonesia_SG_MY_TH_3.csv",
    "data_set_wisatawan_indonesia_SG_MY_TH_2.csv",
    "data_set_wisatawan_indonesia_SG_MY_TH.csv"
  )
  found <- candidate_files[file.exists(candidate_files)]
  if (length(found) > 0) {
    df <- read_csv(found[1], show_col_types = FALSE)
    return(clean_dataset(df))
  }
  stop(paste(
    "File CSV tidak ditemukan di folder:", getwd(),
    "\nLetakkan file 'data_set_wisatawan_indonesia_SG_MY_TH.csv'",
    "di folder yang sama dengan app.R, lalu jalankan ulang."
  ))
}

deduplicate_periods <- function(df) {
  has_monthly <- df %>%
    filter(`Jenis Periode` == "Bulanan") %>%
    distinct(`Negara Tujuan`, Tahun) %>%
    mutate(.has_monthly = TRUE)
  
  df %>%
    left_join(has_monthly, by = c("Negara Tujuan", "Tahun")) %>%
    filter(`Jenis Periode` == "Bulanan" | is.na(.has_monthly)) %>%
    select(-.has_monthly)
}

fmt_compact_single <- function(x) {
  if (is.na(x) || !is.finite(x)) return("0")
  ax <- abs(x)
  if (ax >= 1e9) {
    paste0(formatC(x / 1e9, format = "f", digits = 2), "B")
  } else if (ax >= 1e6) {
    paste0(formatC(x / 1e6, format = "f", digits = 2), "M")
  } else if (ax >= 1e3) {
    paste0(formatC(x / 1e3, format = "f", digits = 1), "K")
  } else {
    formatC(x, format = "f", digits = 0)
  }
}

fmt_compact <- function(x) {
  if (length(x) == 0) return(character(0))
  unname(vapply(x, fmt_compact_single, character(1)))
}

style_plotly <- function(p, is_dark = FALSE, x_title = "", y_title = "",
                         show_legend = TRUE, margin_custom = NULL) {
  text_col <- if (is_dark) "#F5EEDD" else "#123042"
  sub_col  <- if (is_dark) "#84B3CE" else "#5E7A8A"
  grid_col <- if (is_dark) "rgba(132, 179, 206, 0.12)" else "rgba(22, 88, 123, 0.08)"
  hover_bg <- if (is_dark) "#122836" else "#16587B"
  hover_fg <- if (is_dark) "#F5EEDD" else "#FFFFFF"
  m_vals   <- if (is.null(margin_custom)) list(t = 55, r = 20, b = 50, l = 60) else margin_custom
  
  p %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font = list(family = "Plus Jakarta Sans, Inter, sans-serif", color = text_col, size = 11.5),
      xaxis = list(
        title = list(text = x_title, font = list(size = 11.5, color = sub_col)),
        gridcolor = grid_col,
        zerolinecolor = grid_col,
        tickfont = list(color = sub_col, size = 10.5)
      ),
      yaxis = list(
        title = list(text = y_title, font = list(size = 11.5, color = sub_col)),
        gridcolor = grid_col,
        zerolinecolor = grid_col,
        tickfont = list(color = sub_col, size = 10.5)
      ),
      showlegend = show_legend,
      legend = list(
        orientation = "h",
        x = 0, y = 1.03,
        xanchor = "left", yanchor = "bottom",
        bgcolor = "rgba(0,0,0,0)",
        font = list(size = 10.5, color = text_col)
      ),
      hoverlabel = list(
        bgcolor = hover_bg,
        bordercolor = "rgba(132, 179, 206, 0.35)",
        font = list(family = "Plus Jakarta Sans, sans-serif", size = 11.5, color = hover_fg)
      ),
      margin = m_vals
    ) %>%
    config(
      displaylogo = FALSE,
      responsive = TRUE,
      modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d")
    )
}

empty_plotly <- function(msg, is_dark = FALSE) {
  text_col <- if (is_dark) "#84B3CE" else "#5E7A8A"
  plot_ly() %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(
        text = msg, x = 0.5, y = 0.5, xref = "paper", yref = "paper",
        showarrow = FALSE, font = list(size = 13, color = text_col)
      )
    ) %>%
    config(displayModeBar = FALSE)
}

# 5. Custom CSS Premium (Palet: Merino, Rock Blue, Venice Blue) -----------------
CUSTOM_CSS <- "
:root {
  /* Palet Utama */
  --merino: #F5EEDD;
  --rock-blue: #84B3CE;
  --venice-blue: #16587B;
  
  /* Turunan Harmonis */
  --venice-dark: #0F3D56;
  --venice-light: #206E96;
  --rock-blue-subtle: rgba(132, 179, 206, 0.18);
  --merino-subtle: #FAF7F2;
  --merino-tint: rgba(245, 238, 221, 0.65);
  
  --app-bg: #FAF7F2;
  --surface: #FFFFFF;
  --surface-subtle: #F6F2EA;
  --border-subtle: rgba(22, 88, 123, 0.12);
  --border-focus: #84B3CE;
  
  --text-primary: #123042;
  --text-secondary: #355366;
  --text-muted: #5E7A8A;
  
  --card-shadow: 0 1px 3px rgba(22, 88, 123, 0.04), 0 6px 18px -6px rgba(22, 88, 123, 0.08);
  --card-shadow-hover: 0 10px 24px -6px rgba(22, 88, 123, 0.14), 0 2px 6px rgba(22, 88, 123, 0.04);
}

[data-bs-theme='dark'] {
  --app-bg: #0C1E28;
  --surface: #122836;
  --surface-subtle: #193445;
  --border-subtle: rgba(132, 179, 206, 0.22);
  
  --text-primary: #F5EEDD;
  --text-secondary: #D4E5F0;
  --text-muted: #84B3CE;
  
  --card-shadow: 0 2px 8px rgba(0, 0, 0, 0.35);
  --card-shadow-hover: 0 10px 24px rgba(0, 0, 0, 0.45);
}

body {
  background-color: var(--app-bg) !important;
  color: var(--text-primary);
  font-family: 'Plus Jakarta Sans', 'Inter', -apple-system, BlinkMacSystemFont, sans-serif;
  -webkit-font-smoothing: antialiased;
}

.navbar {
  background-color: color-mix(in srgb, var(--surface) 92%, var(--merino)) !important;
  backdrop-filter: blur(14px);
  -webkit-backdrop-filter: blur(14px);
  border-bottom: 1px solid var(--border-subtle) !important;
  padding-top: 0.75rem;
  padding-bottom: 0.75rem;
  box-shadow: 0 2px 10px rgba(22, 88, 123, 0.05);
}

.brand-icon-box {
  width: 36px;
  height: 36px;
  border-radius: 11px;
  background: linear-gradient(135deg, var(--venice-blue) 0%, var(--rock-blue) 100%);
  display: inline-flex;
  align-items: center;
  justify-content: center;
  color: var(--merino);
  font-size: 18px;
  box-shadow: 0 4px 12px -2px rgba(22, 88, 123, 0.35);
}

.nav-link {
  border-radius: 999px !important;
  padding: 0.5rem 1rem !important;
  font-size: 0.85rem !important;
  font-weight: 600 !important;
  color: var(--text-muted) !important;
  transition: all 0.2s ease;
  margin-right: 4px;
}

.nav-link:hover {
  color: var(--venice-blue) !important;
  background-color: var(--merino-tint) !important;
}

[data-bs-theme='dark'] .nav-link:hover {
  color: var(--merino) !important;
  background-color: rgba(132, 179, 206, 0.15) !important;
}

.nav-link.active {
  color: #FFFFFF !important;
  background: var(--venice-blue) !important;
  box-shadow: 0 4px 14px -3px rgba(22, 88, 123, 0.45);
}

/* Sidebar Layout & Anti-Overflow */
.bslib-sidebar-layout > .sidebar {
  background-color: var(--surface) !important;
  border-right: 1px solid var(--border-subtle) !important;
  overflow-x: hidden !important;
  overflow-y: auto !important;
  position: sticky !important;
  top: 56px !important;
  max-height: calc(100vh - 56px) !important;
  align-self: flex-start !important;
}

.bslib-sidebar-layout > .sidebar > .sidebar-content {
  overflow-x: hidden !important;
  padding: 1rem 0.9rem 1.75rem 0.9rem !important;
  box-sizing: border-box !important;
  display: flex !important;
  flex-direction: column !important;
  gap: 0.35rem !important;
}

#global_sidebar * {
  max-width: 100% !important;
  box-sizing: border-box !important;
}

.sidebar-section-label {
  font-size: 0.71rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: var(--venice-blue);
  margin-top: 0.45rem;
  margin-bottom: 0.25rem;
  display: block;
}

[data-bs-theme='dark'] .sidebar-section-label {
  color: var(--rock-blue);
}

#global_sidebar .shiny-input-container {
  margin-bottom: 0.25rem !important;
}

#global_sidebar .form-check {
  margin-bottom: 0.2rem !important;
  min-height: 1.25rem;
}

#global_sidebar .form-check-label {
  font-size: 0.81rem;
  color: var(--text-primary);
  cursor: pointer;
  line-height: 1.3;
}

#global_sidebar .irs--shiny {
  margin-bottom: 0.15rem !important;
}

#global_sidebar .selectize-control {
  margin-bottom: 0.15rem !important;
}

/* Sidebar File Upload Stacked Layout (100% Width) */
.sidebar-upload-box {
  width: 100%;
}

.sidebar-upload-box .shiny-input-container {
  width: 100% !important;
  margin-bottom: 0 !important;
}

.sidebar-upload-box .input-group {
  display: flex !important;
  flex-direction: column !important;
  width: 100% !important;
  gap: 6px !important;
}

.sidebar-upload-box .input-group > .input-group-prepend,
.sidebar-upload-box .input-group > .input-group-btn {
  width: 100% !important;
  display: block !important;
}

.sidebar-upload-box .input-group .btn-file {
  width: 100% !important;
  display: flex !important;
  align-items: center !important;
  justify-content: center !important;
  gap: 8px !important;
  padding: 0.55rem 0.85rem !important;
  font-size: 0.82rem !important;
  font-weight: 700 !important;
  color: var(--venice-blue) !important;
  background-color: var(--surface-subtle) !important;
  border: 1.5px dashed var(--rock-blue) !important;
  border-radius: 9px !important;
  cursor: pointer !important;
  transition: all 0.2s ease !important;
  text-align: center !important;
}

.sidebar-upload-box .input-group .btn-file:hover {
  background-color: var(--merino) !important;
  border-color: var(--venice-blue) !important;
}

.sidebar-upload-box .input-group input.form-control {
  width: 100% !important;
  display: block !important;
  border-radius: 8px !important;
  font-size: 0.76rem !important;
  padding: 0.42rem 0.75rem !important;
  background-color: var(--surface) !important;
  border: 1px solid var(--border-subtle) !important;
  color: var(--text-muted) !important;
  text-align: center !important;
  box-shadow: none !important;
}

.card {
  background-color: var(--surface) !important;
  border: 1px solid var(--border-subtle) !important;
  border-radius: 14px !important;
  box-shadow: var(--card-shadow) !important;
  transition: transform 0.2s ease, box-shadow 0.2s ease;
  overflow: hidden;
}

.card:hover {
  box-shadow: var(--card-shadow-hover) !important;
}

.card-header {
  background-color: transparent !important;
  border-bottom: 1px solid var(--border-subtle) !important;
  padding: 0.95rem 1.25rem 0.75rem 1.25rem !important;
}

.card-body {
  padding: 1rem 1.25rem 1.15rem 1.25rem !important;
}

.chart-title {
  font-size: 0.94rem;
  font-weight: 700;
  color: var(--venice-blue);
  margin: 0;
  letter-spacing: -0.015em;
  display: flex;
  align-items: center;
  gap: 6px;
}

[data-bs-theme='dark'] .chart-title {
  color: var(--merino);
}

.chart-subtitle {
  font-size: 0.77rem;
  color: var(--text-muted);
  margin: 0.2rem 0 0 0;
  line-height: 1.35;
}

.kpi-card {
  background: var(--surface);
  border: 1px solid var(--border-subtle);
  border-radius: 14px;
  padding: 1.15rem 1.25rem 1.05rem 1.25rem;
  box-shadow: var(--card-shadow);
  position: relative;
  overflow: hidden;
  transition: transform 0.2s ease, box-shadow 0.2s ease;
  height: 100%;
  min-height: 158px;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  box-sizing: border-box;
}

.kpi-card:hover {
  transform: translateY(-2px);
  box-shadow: var(--card-shadow-hover);
}

.kpi-accent-bar {
  position: absolute;
  top: 0; left: 0; right: 0;
  height: 3.5px;
}

.kpi-top-row {
  display: flex;
  align-items: flex-start;
  justify-content: space-between;
  gap: 8px;
  min-height: 2.35rem;
  margin-bottom: 0.35rem;
}

.kpi-label {
  font-size: 0.74rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.04em;
  color: var(--text-muted);
  line-height: 1.25;
  overflow-wrap: anywhere !important;
}

.kpi-icon-pill {
  width: 34px;
  height: 34px;
  border-radius: 10px;
  display: inline-flex;
  align-items: center;
  justify-content: center;
  font-size: 1rem;
  flex-shrink: 0;
}

.kpi-value {
  font-family: 'JetBrains Mono', 'Plus Jakarta Sans', monospace;
  font-variant-numeric: tabular-nums;
  font-size: 1.68rem;
  font-weight: 800;
  letter-spacing: -0.03em;
  color: var(--venice-blue);
  line-height: 1.15;
  margin-top: auto;
  margin-bottom: 0.35rem;
  overflow-wrap: anywhere !important;
}

[data-bs-theme='dark'] .kpi-value {
  color: var(--merino);
}

.kpi-foot {
  margin-top: auto;
  font-size: 0.74rem;
  color: var(--text-muted);
  display: flex;
  align-items: center;
  gap: 6px;
  flex-wrap: wrap;
  min-height: 1.85rem;
  line-height: 1.25;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
}

.kpi-badge {
  display: inline-flex;
  align-items: center;
  padding: 0.15rem 0.55rem;
  border-radius: 999px;
  font-size: 0.71rem;
  font-weight: 700;
  white-space: normal !important;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
}

.filter-summary-bar {
  display: flex;
  align-items: center;
  flex-wrap: wrap;
  gap: 6px 8px;
  padding: 0.5rem 0.85rem;
  background: var(--surface);
  border: 1px solid var(--border-subtle);
  border-radius: 12px;
  font-size: 0.77rem;
  color: var(--text-muted);
  box-shadow: 0 1px 3px rgba(22, 88, 123, 0.03);
  margin-bottom: 0.25rem;
}

.filter-summary-label {
  font-weight: 700;
  color: var(--venice-blue);
  display: inline-flex;
  align-items: center;
  gap: 5px;
  margin-right: 4px;
}

[data-bs-theme='dark'] .filter-summary-label {
  color: var(--rock-blue);
}

.filter-summary-pill {
  display: inline-flex;
  align-items: center;
  gap: 3px;
  padding: 0.2rem 0.55rem;
  border-radius: 8px;
  background: var(--surface-subtle);
  border: 1px solid var(--border-subtle);
  font-size: 0.74rem;
  color: var(--text-primary);
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
}

.filter-summary-pill strong {
  color: var(--text-muted);
  font-weight: 600;
}

.filter-summary-rows {
  font-family: 'JetBrains Mono', monospace;
  font-weight: 700;
  color: var(--venice-blue);
  background: rgba(132, 179, 206, 0.15);
  border-color: rgba(132, 179, 206, 0.3);
}

[data-bs-theme='dark'] .filter-summary-rows {
  color: var(--rock-blue);
}

.lang-switch-wrap {
  display: inline-flex;
  align-items: center;
  background: var(--surface-subtle);
  border: 1px solid var(--border-subtle);
  border-radius: 999px;
  padding: 3px;
  gap: 2px;
}

.lang-btn {
  border: none !important;
  border-radius: 999px !important;
  padding: 0.22rem 0.65rem !important;
  font-size: 0.75rem !important;
  font-weight: 700 !important;
  background: transparent !important;
  color: var(--text-muted) !important;
  transition: all 0.18s ease;
}

.lang-btn.active-lang {
  background: var(--venice-blue) !important;
  color: #FFFFFF !important;
  box-shadow: 0 2px 8px -2px rgba(22, 88, 123, 0.45);
}

.insight-hero {
  background: linear-gradient(135deg, var(--venice-blue) 0%, #206E96 55%, var(--rock-blue) 100%);
  color: #FFFFFF;
  border-radius: 16px;
  padding: 1.6rem 1.85rem;
  margin-bottom: 1.25rem;
  box-shadow: 0 10px 28px -8px rgba(22, 88, 123, 0.35);
  border: 1px solid rgba(245, 238, 221, 0.25);
}

.insight-hero h3 {
  font-weight: 800;
  letter-spacing: -0.02em;
  margin-bottom: 0.35rem;
}

.insight-card {
  background: var(--surface);
  border: 1px solid var(--border-subtle);
  border-radius: 14px;
  padding: 1.25rem 1.3rem;
  box-shadow: var(--card-shadow);
  height: 100%;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  transition: transform 0.2s ease, box-shadow 0.2s ease;
  overflow: hidden;
  box-sizing: border-box;
}

.insight-card:hover {
  transform: translateY(-2px);
  box-shadow: var(--card-shadow-hover);
}

.insight-card-top {
  display: flex;
  flex-direction: column;
  flex: 1 1 auto;
}

.insight-card-header {
  display: flex;
  align-items: flex-start;
  justify-content: space-between;
  gap: 8px;
  margin-bottom: 0.5rem;
  min-height: 2.1rem;
}

.priority-pill {
  display: inline-block;
  font-size: 0.68rem;
  font-weight: 800;
  letter-spacing: 0.05em;
  text-transform: uppercase;
  padding: 0.24rem 0.65rem;
  border-radius: 999px;
  line-height: 1.35;
  white-space: normal !important;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
  max-width: calc(100% - 28px);
}

.pill-high     { background: rgba(22, 88, 123, 0.12); color: var(--venice-blue); border: 1px solid rgba(22, 88, 123, 0.22); }
.pill-growth   { background: rgba(132, 179, 206, 0.22); color: #0F4562; border: 1px solid rgba(132, 179, 206, 0.35); }
.pill-quick    { background: var(--merino); color: var(--venice-blue); border: 1px solid rgba(132, 179, 206, 0.45); }
.pill-strategy { background: rgba(22, 88, 123, 0.08); color: var(--venice-blue); border: 1px solid rgba(22, 88, 123, 0.18); }

[data-bs-theme='dark'] .pill-high     { background: rgba(132, 179, 206, 0.2); color: var(--rock-blue); }
[data-bs-theme='dark'] .pill-growth   { background: rgba(22, 88, 123, 0.3); color: var(--merino); }
[data-bs-theme='dark'] .pill-quick    { background: rgba(245, 238, 221, 0.15); color: var(--merino); }
[data-bs-theme='dark'] .pill-strategy { background: rgba(132, 179, 206, 0.15); color: var(--rock-blue); }

.insight-card-icon {
  flex-shrink: 0;
  color: var(--venice-blue);
  font-size: 1.15rem;
  margin-top: 2px;
}

[data-bs-theme='dark'] .insight-card-icon {
  color: var(--rock-blue);
}

.insight-card-title {
  font-weight: 800;
  font-size: 1rem;
  margin-bottom: 0.35rem;
  color: var(--venice-blue);
  line-height: 1.35;
  min-height: 2.7rem;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
}

[data-bs-theme='dark'] .insight-card-title {
  color: var(--merino);
}

.insight-metric-box {
  background: var(--surface-subtle);
  border: 1px solid var(--border-subtle);
  border-radius: 10px;
  padding: 0.6rem 0.85rem;
  margin: 0.6rem 0 0.75rem 0;
  font-family: 'JetBrains Mono', monospace;
  font-size: 0.8rem;
  font-weight: 700;
  color: var(--venice-blue);
  line-height: 1.45;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
  white-space: normal !important;
  min-height: 2.85rem;
  display: flex;
  align-items: center;
}

[data-bs-theme='dark'] .insight-metric-box {
  color: var(--merino);
}

.insight-card-body {
  font-size: 0.84rem;
  color: var(--text-muted);
  margin-bottom: 0.6rem;
  line-height: 1.45;
  flex: 1 1 auto;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
}

.action-box {
  border-left: 3px solid var(--venice-blue);
  padding-left: 0.75rem;
  margin-top: auto;
  font-size: 0.82rem;
  color: var(--text-muted);
  line-height: 1.4;
  overflow-wrap: anywhere !important;
  word-break: break-word !important;
}

[data-bs-theme='dark'] .action-box {
  border-left-color: var(--rock-blue);
}

.dataTables_wrapper, table.dataTable {
  font-size: 0.83rem;
  color: var(--text-primary) !important;
}

table.dataTable tbody tr {
  background-color: var(--surface) !important;
  color: var(--text-primary) !important;
  transition: background-color 0.15s ease;
}

table.dataTable tbody tr:hover {
  background-color: var(--surface-subtle) !important;
}

table.dataTable thead th {
  background-color: var(--surface-subtle) !important;
  color: var(--venice-blue) !important;
  font-weight: 700 !important;
  border-bottom: 2px solid var(--rock-blue) !important;
  padding: 0.65rem 0.85rem !important;
}

[data-bs-theme='dark'] table.dataTable thead th {
  background-color: var(--surface-subtle) !important;
  color: var(--merino) !important;
  border-bottom: 2px solid var(--venice-blue) !important;
}

.dataTables_wrapper .dataTables_length {
  margin-bottom: 0.85rem !important;
  display: inline-flex !important;
  align-items: center !important;
  gap: 0.4rem !important;
}

.dataTables_wrapper .dataTables_length select {
  background-color: var(--surface-subtle) !important;
  color: var(--text-primary) !important;
  border: 1px solid var(--border-subtle) !important;
  border-radius: 8px !important;
  padding: 4px 28px 4px 10px !important;
  min-width: 76px !important;
  height: 34px !important;
  line-height: 1.4 !important;
  cursor: pointer !important;
}

.dataTables_wrapper .dataTables_filter {
  margin-bottom: 0.85rem !important;
}

.dataTables_wrapper .dataTables_filter input {
  background-color: var(--surface-subtle) !important;
  color: var(--text-primary) !important;
  border: 1px solid var(--border-subtle) !important;
  border-radius: 8px !important;
  padding: 4px 12px !important;
  min-width: 175px !important;
  height: 34px !important;
}

.dataTables_wrapper .dataTables_info,
.dataTables_wrapper .dataTables_paginate .paginate_button {
  color: var(--text-muted) !important;
}

/* Sembunyikan handle resize sidebar agar tidak memunculkan tooltip yang menutupi judul kartu */
.sidebar-resizer,
.sidebar-resize-handle,
.bslib-sidebar-layout > .sidebar-resize-handle,
.bslib-sidebar-layout > div[title*='resize'],
.bslib-sidebar-layout > div[title*='Resize'] {
  opacity: 0 !important;
  pointer-events: none !important;
}

.dashboard-container {
  display: flex;
  flex-direction: column;
  gap: 1.15rem;
  padding: 0.65rem 0.4rem 1.65rem 0.4rem;
}

.reg-control-box {
  background: var(--surface-subtle);
  border: 1px solid var(--border-subtle);
  border-radius: 12px;
  padding: 0.95rem 1.15rem;
  margin-bottom: 1.1rem;
}

.reg-metric-card {
  background: var(--surface-subtle);
  border: 1px solid var(--border-subtle);
  border-radius: 12px;
  padding: 0.9rem 1.1rem;
  height: 100%;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  transition: transform 0.2s ease, box-shadow 0.2s ease;
}

.reg-metric-card:hover {
  transform: translateY(-2px);
  box-shadow: var(--card-shadow);
}

.reg-metric-label {
  font-size: 0.72rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  color: var(--venice-blue);
  margin-bottom: 0.35rem;
}

[data-bs-theme='dark'] .reg-metric-label {
  color: var(--rock-blue);
}

.reg-metric-value {
  font-family: 'JetBrains Mono', 'Plus Jakarta Sans', monospace;
  font-size: 1.25rem;
  font-weight: 800;
  letter-spacing: -0.02em;
  color: var(--venice-blue);
  line-height: 1.2;
}

[data-bs-theme='dark'] .reg-metric-value {
  color: var(--merino);
}

.reg-metric-sub {
  font-size: 0.75rem;
  color: var(--text-muted);
  margin-top: 0.35rem;
}

.reg-badge-sig {
  background: rgba(22, 88, 123, 0.12);
  color: var(--venice-blue);
  font-size: 0.7rem;
  font-weight: 700;
  padding: 2px 8px;
  border-radius: 999px;
  display: inline-block;
  border: 1px solid rgba(22, 88, 123, 0.22);
}

[data-bs-theme='dark'] .reg-badge-sig {
  background: rgba(132, 179, 206, 0.2);
  color: var(--rock-blue);
  border-color: rgba(132, 179, 206, 0.3);
}

.reg-badge-ns {
  background: rgba(132, 179, 206, 0.15);
  color: var(--text-muted);
  font-size: 0.7rem;
  font-weight: 700;
  padding: 2px 8px;
  border-radius: 999px;
  display: inline-block;
}

.reg-table {
  width: 100%;
  border-collapse: separate;
  border-spacing: 0;
  border-radius: 12px;
  overflow: hidden;
  border: 1px solid var(--border-subtle);
  font-size: 0.81rem;
}

.reg-table th {
  background: var(--surface-subtle);
  color: var(--venice-blue);
  font-weight: 700;
  font-size: 0.72rem;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  padding: 0.55rem 0.75rem;
  border-bottom: 2px solid var(--rock-blue);
}

[data-bs-theme='dark'] .reg-table th {
  background: var(--surface-subtle);
  color: var(--rock-blue);
  border-bottom: 2px solid var(--venice-blue);
}

.reg-table td {
  padding: 0.55rem 0.75rem;
  border-bottom: 1px solid var(--border-subtle);
  color: var(--text-primary);
}

.reg-table tr:last-child td {
  border-bottom: none;
}

.reg-table tr:hover td {
  background-color: var(--surface-subtle);
}

.reg-interpret-box {
  background: var(--surface-subtle);
  border: 1px solid var(--border-subtle);
  border-left: 4px solid var(--venice-blue);
  border-radius: 12px;
  padding: 0.9rem 1.1rem;
  font-size: 0.82rem;
  line-height: 1.48;
  color: var(--text-primary);
}

[data-bs-theme='dark'] .reg-interpret-box {
  border-left-color: var(--rock-blue);
}

/* Form Controls & Range Slider */
.form-check-input:checked {
  background-color: var(--venice-blue) !important;
  border-color: var(--venice-blue) !important;
}
.form-check-input:focus {
  border-color: var(--rock-blue) !important;
  box-shadow: 0 0 0 0.2rem rgba(132, 179, 206, 0.25) !important;
}
.irs--shiny .irs-bar {
  background: var(--venice-blue) !important;
  border-top: 1px solid var(--venice-blue) !important;
  border-bottom: 1px solid var(--venice-blue) !important;
}
.irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {
  background-color: var(--venice-blue) !important;
  font-size: 0.75rem !important;
  border-radius: 6px !important;
}
.irs--shiny .irs-handle {
  border-color: var(--venice-blue) !important;
  box-shadow: 0 0 0 3px rgba(132, 179, 206, 0.3) !important;
}
.irs--shiny .irs-line {
  background: var(--rock-blue-subtle) !important;
}
.selectize-control.multi .selectize-input > div {
  background: var(--merino) !important;
  color: var(--venice-blue) !important;
  border: 1px solid rgba(132, 179, 206, 0.4) !important;
  border-radius: 6px !important;
  font-weight: 600 !important;
  font-size: 0.78rem !important;
}
"

# 6. UI Definition -------------------------------------------------------------
ui <- page_navbar(
  id = "main_nav",
  title = tags$div(
    class = "d-flex align-items-center gap-2",
    tags$span(class = "brand-icon-box", "✈️"),
    tags$div(
      tags$div(style = "font-size: 1.02rem; font-weight: 800; line-height: 1.15; letter-spacing: -0.015em; color: var(--venice-blue);", textOutput("ui_app_title", inline = TRUE)),
      tags$div(style = "font-size: 0.71rem; font-weight: 600; color: var(--text-muted); line-height: 1.1; margin-top: 2px;", textOutput("ui_app_sub", inline = TRUE))
    )
  ),
  window_title = "IndoTravel Analytics | Singapura • Malaysia • Thailand",
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    primary = "#16587B",
    secondary = "#84B3CE",
    success = "#16587B",
    warning = "#C49A6C",
    danger = "#A84242",
    bg = "#FAF7F2",
    fg = "#123042",
    base_font = font_google("Plus Jakarta Sans"),
    heading_font = font_google("Plus Jakarta Sans"),
    code_font = font_google("JetBrains Mono")
  ),
  header = tags$head(
    tags$style(HTML(CUSTOM_CSS)),
    tags$script(HTML("
      $(document).ready(function() {
        $('[title*=\"resize\" i]').removeAttr('title');
        var obs = new MutationObserver(function() {
          $('[title*=\"resize\" i]').removeAttr('title');
        });
        obs.observe(document.body, { attributes: true, subtree: true, attributeFilter: ['title'] });
      });
    "))
  ),
  
  sidebar = sidebar(
    id = "global_sidebar",
    width = 300,
    open = "desktop",
    title = tags$span(
      style = "font-weight: 800; font-size: 0.92rem; color: var(--venice-blue);",
      bs_icon("sliders2-vertical"), " ", textOutput("ui_sb_title", inline = TRUE)
    ),
    
    uiOutput("active_rows_badge"),
    
    tags$div(
      class = "sidebar-upload-box",
      tags$div(class = "sidebar-section-label", textOutput("ui_sb_upload", inline = TRUE)),
      fileInput(
        "upload_csv",
        label = NULL,
        accept = c(".csv"),
        buttonLabel = tagList(bs_icon("cloud-arrow-up-fill"), " Pilih File CSV"),
        placeholder = "Default CSV Aktif",
        width = "100%"
      )
    ),
    
    tags$div(class = "sidebar-section-label", textOutput("ui_sb_country", inline = TRUE)),
    checkboxGroupInput(
      "f_country", label = NULL,
      choices = c("Singapura", "Malaysia", "Thailand"),
      selected = c("Singapura", "Malaysia", "Thailand")
    ),
    
    tags$div(class = "sidebar-section-label", textOutput("ui_sb_year", inline = TRUE)),
    sliderInput("f_year", label = NULL, min = 2016, max = 2025, value = c(2016, 2025), step = 1, sep = ""),
    
    tags$div(class = "sidebar-section-label", textOutput("ui_sb_agg", inline = TRUE)),
    uiOutput("ui_agg_selector"),
    
    tags$div(class = "sidebar-section-label", textOutput("ui_sb_phase", inline = TRUE)),
    checkboxGroupInput("f_phase", label = NULL, choices = PHASE_ORDER, selected = PHASE_ORDER),
    
    tags$div(class = "sidebar-section-label", textOutput("ui_sb_season", inline = TRUE)),
    selectizeInput(
      "f_season", label = NULL,
      choices = c("Peak Season", "Shoulder Season", "Low Season", "Agregat Tahunan"),
      selected = c("Peak Season", "Shoulder Season", "Low Season", "Agregat Tahunan"),
      multiple = TRUE
    ),
    
    hr(style = "opacity: 0.15; border-color: var(--rock-blue); margin: 0.75rem 0;"),
    
    actionButton(
      "reset_filters",
      label = tagList(bs_icon("arrow-counterclockwise"), " ", textOutput("ui_sb_reset", inline = TRUE)),
      class = "btn btn-outline-secondary btn-sm w-100 mb-2",
      style = "border-radius: 10px; font-weight: 600; border-color: var(--rock-blue); color: var(--venice-blue);"
    ),
    downloadButton(
      "download_filtered",
      label = textOutput("ui_sb_download", inline = TRUE),
      class = "btn btn-sm w-100",
      style = "border-radius: 10px; font-weight: 600; background: var(--venice-blue); color: #FFFFFF; border: none;"
    )
  ),
  
  # TAB 1: PERKEMBANGAN & TREN
  nav_panel(
    value = "tab_overview",
    title = tagList(bs_icon("graph-up-arrow"), " ", textOutput("ui_nav_overview", inline = TRUE)),
    div(
      class = "dashboard-container",
      uiOutput("filter_summary_overview"),
      uiOutput("kpi_cards_row"),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE, card_header(uiOutput("hdr_c1")), card_body(plotlyOutput("plt_trend_annual", height = "370px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_c2")), card_body(plotlyOutput("plt_phase_comp", height = "370px")))
      ),
      card(full_screen = TRUE, card_header(uiOutput("hdr_c3")), card_body(plotlyOutput("plt_market_share", height = "360px")))
    )
  ),
  
  # TAB 2: POLA PERJALANAN
  nav_panel(
    value = "tab_patterns",
    title = tagList(bs_icon("calendar3-range"), " ", textOutput("ui_nav_patterns", inline = TRUE)),
    div(
      class = "dashboard-container",
      uiOutput("filter_summary_patterns"),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE, card_header(uiOutput("hdr_p1")), card_body(plotlyOutput("plt_season_heatmap", height = "370px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_p2")), card_body(plotlyOutput("plt_booking_shift", height = "370px")))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(full_screen = TRUE, card_header(uiOutput("hdr_p3")), card_body(plotlyOutput("plt_alos_leadtime", height = "360px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_p4")), card_body(plotlyOutput("plt_transport_mode", height = "360px")))
      )
    )
  ),
  
  # TAB 3: KARAKTERISTIK WISATAWAN
  nav_panel(
    value = "tab_profile",
    title = tagList(bs_icon("people-fill"), " ", textOutput("ui_nav_profile", inline = TRUE)),
    div(
      class = "dashboard-container",
      uiOutput("filter_summary_profile"),
      layout_columns(
        col_widths = c(6, 6),
        card(full_screen = TRUE, card_header(uiOutput("hdr_k1")), card_body(plotlyOutput("plt_age_shift", height = "360px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_k2")), card_body(plotlyOutput("plt_purpose_country", height = "360px")))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(full_screen = TRUE, card_header(uiOutput("hdr_k3")), card_body(plotlyOutput("plt_group_origin", height = "360px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_k4")), card_body(plotlyOutput("plt_loyalty_leisure", height = "360px")))
      )
    )
  ),
  
  # TAB 4: PELUANG BISNIS
  nav_panel(
    value = "tab_business",
    title = tagList(bs_icon("briefcase-fill"), " ", textOutput("ui_nav_business", inline = TRUE)),
    div(
      class = "dashboard-container",
      uiOutput("filter_summary_business"),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE, card_header(uiOutput("hdr_b1")), card_body(plotlyOutput("plt_opportunity_matrix", height = "380px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_b2")), card_body(plotlyOutput("plt_payment_qris", height = "380px")))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(full_screen = TRUE, card_header(uiOutput("hdr_b3")), card_body(plotlyOutput("plt_spend_accomm", height = "360px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_b4")), card_body(plotlyOutput("plt_halal_trend", height = "360px")))
      )
    )
  ),
  
  # TAB 5: LAB STATISTIK & REGRESI
  nav_panel(
    value = "tab_stats",
    title = tagList(bs_icon("bar-chart-steps"), " ", textOutput("ui_nav_stats", inline = TRUE)),
    div(
      class = "dashboard-container",
      uiOutput("filter_summary_stats"),
      card(
        full_screen = TRUE,
        card_header(uiOutput("hdr_s1")),
        card_body(
          tags$div(
            class = "reg-control-box",
            layout_columns(
              col_widths = c(4, 4, 4),
              selectInput("stat_var_x", label = textOutput("ui_var_x_lbl", inline = TRUE), choices = NUMERIC_VARS, selected = "Rata_Rata_Lama_Tinggal_Hari"),
              selectInput("stat_var_y", label = textOutput("ui_var_y_lbl", inline = TRUE), choices = NUMERIC_VARS, selected = "Rata_Rata_Pengeluaran_USD"),
              tags$div(
                tags$div(class = "sidebar-section-label", textOutput("ui_reg_mode", inline = TRUE)),
                radioButtons(
                  "stat_reg_mode", label = NULL,
                  choiceNames = list(textOutput("ui_reg_pooled", inline = TRUE), textOutput("ui_reg_country", inline = TRUE)),
                  choiceValues = list("pooled", "country"),
                  selected = "pooled", inline = TRUE
                ),
                checkboxInput("stat_show_ci", label = textOutput("ui_reg_ci", inline = TRUE), value = TRUE)
              )
            )
          ),
          uiOutput("stat_regression_metrics"),
          tags$div(class = "mt-3"),
          layout_columns(
            col_widths = c(7, 5),
            plotlyOutput("plt_stat_scatter", height = "440px"),
            tags$div(
              class = "d-flex flex-column gap-3 justify-content-between",
              uiOutput("reg_coef_table_ui"),
              uiOutput("reg_interpretation_ui")
            )
          )
        )
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(full_screen = TRUE, card_header(uiOutput("hdr_s2")), card_body(plotlyOutput("plt_corr_matrix", height = "410px"))),
        card(full_screen = TRUE, card_header(uiOutput("hdr_s3")), card_body(DTOutput("tbl_summary_stats")))
      ),
      card(full_screen = TRUE, card_header(uiOutput("hdr_s4")), card_body(DTOutput("tbl_raw_data")))
    )
  ),
  
  # TAB 6: INSIGHT & STRATEGI BISNIS
  nav_panel(
    value = "tab_insights",
    title = tagList(bs_icon("lightbulb-fill"), " ", textOutput("ui_nav_insights", inline = TRUE)),
    div(
      class = "dashboard-container",
      uiOutput("filter_summary_insights"),
      uiOutput("insight_hero_banner"),
      uiOutput("insight_cards_grid")
    )
  ),
  
  nav_spacer(),
  nav_item(uiOutput("lang_switcher_ui")),
  nav_item(tags$div(class = "ms-2 d-flex align-items-center", input_dark_mode(id = "dark_mode", mode = "light")))
)

# 7. Server Logic --------------------------------------------------------------
server <- function(input, output, session) {
  
  lang <- reactiveVal("ID")
  observeEvent(input$btn_lang_id, { lang("ID") })
  observeEvent(input$btn_lang_en, { lang("EN") })
  
  tr <- reactive({ DICT[[lang()]] })
  is_dark <- reactive({ identical(input$dark_mode, "dark") })
  
  observeEvent(lang(), {
    updateSelectInput(session, "stat_var_x", label = tr()$var_x)
    updateSelectInput(session, "stat_var_y", label = tr()$var_y)
  })
  
  output$lang_switcher_ui <- renderUI({
    cur <- lang()
    tags$div(
      class = "lang-switch-wrap",
      actionButton("btn_lang_id", "ID", class = paste("lang-btn", if (cur == "ID") "active-lang" else "")),
      actionButton("btn_lang_en", "EN", class = paste("lang-btn", if (cur == "EN") "active-lang" else ""))
    )
  })
  
  # Render Label Bilingual (Bersihkan ikon pesawat duplikat dari teks karena sudah ada di kotak ikon brand)
  output$ui_app_title    <- renderText(sub("^[✈️\\s]+", "", tr()$app_title))
  output$ui_app_sub      <- renderText(tr()$app_subtitle)
  output$ui_nav_overview <- renderText(tr()$nav_overview)
  output$ui_nav_patterns <- renderText(tr()$nav_patterns)
  output$ui_nav_profile  <- renderText(tr()$nav_profile)
  output$ui_nav_business <- renderText(tr()$nav_business)
  output$ui_nav_stats    <- renderText(tr()$nav_stats)
  output$ui_nav_insights <- renderText(tr()$nav_insights)
  output$ui_sb_title      <- renderText(tr()$sb_title)
  output$ui_sb_grp_data   <- renderText(tr()$sb_grp_data)
  output$ui_sb_grp_filter <- renderText(tr()$sb_grp_filter)
  output$ui_sb_grp_action <- renderText(tr()$sb_grp_action)
  output$ui_sb_upload     <- renderText(tr()$sb_upload)
  output$ui_sb_country   <- renderText(tr()$sb_country)
  output$ui_sb_year      <- renderText(tr()$sb_year)
  output$ui_sb_phase     <- renderText(tr()$sb_phase)
  output$ui_sb_season    <- renderText(tr()$sb_season)
  output$ui_sb_agg       <- renderText(tr()$sb_agg)
  output$ui_sb_reset     <- renderText(tr()$sb_reset)
  output$ui_sb_download  <- renderText(tr()$sb_download)
  output$ui_reg_mode     <- renderText(tr()$reg_mode)
  output$ui_reg_pooled   <- renderText(tr()$reg_pooled)
  output$ui_reg_country  <- renderText(tr()$reg_country)
  output$ui_reg_ci       <- renderText(tr()$reg_ci)
  output$ui_var_x_lbl    <- renderText(tr()$var_x)
  output$ui_var_y_lbl    <- renderText(tr()$var_y)
  
  output$ui_agg_selector <- renderUI({
    t <- tr()
    cur_val <- isolate(input$f_agg)
    if (is.null(cur_val)) cur_val <- "auto"
    radioButtons(
      "f_agg", label = NULL,
      choiceNames  = c(t$agg_auto, t$agg_monthly, t$agg_all),
      choiceValues = c("auto", "monthly", "all"),
      selected = cur_val
    )
  })
  
  make_hdr <- function(title_txt, sub_txt = NULL) {
    tags$div(
      tags$h5(class = "chart-title", title_txt),
      if (!is.null(sub_txt)) tags$p(class = "chart-subtitle", sub_txt)
    )
  }
  
  output$hdr_c1 <- renderUI(make_hdr(tr()$c1_title, tr()$c1_sub))
  output$hdr_c2 <- renderUI(make_hdr(tr()$c2_title, tr()$c2_sub))
  output$hdr_c3 <- renderUI(make_hdr(tr()$c3_title, tr()$c3_sub))
  output$hdr_p1 <- renderUI(make_hdr(tr()$p1_title, tr()$p1_sub))
  output$hdr_p2 <- renderUI(make_hdr(tr()$p2_title, tr()$p2_sub))
  output$hdr_p3 <- renderUI(make_hdr(tr()$p3_title, tr()$p3_sub))
  output$hdr_p4 <- renderUI(make_hdr(tr()$p4_title, tr()$p4_sub))
  output$hdr_k1 <- renderUI(make_hdr(tr()$k1_title, tr()$k1_sub))
  output$hdr_k2 <- renderUI(make_hdr(tr()$k2_title, tr()$k2_sub))
  output$hdr_k3 <- renderUI(make_hdr(tr()$k3_title, tr()$k3_sub))
  output$hdr_k4 <- renderUI(make_hdr(tr()$k4_title, tr()$k4_sub))
  output$hdr_b1 <- renderUI(make_hdr(tr()$b1_title, tr()$b1_sub))
  output$hdr_b2 <- renderUI(make_hdr(tr()$b2_title, tr()$b2_sub))
  output$hdr_b3 <- renderUI(make_hdr(tr()$b3_title, tr()$b3_sub))
  output$hdr_b4 <- renderUI(make_hdr(tr()$b4_title, tr()$b4_sub))
  output$hdr_s1 <- renderUI(make_hdr(tr()$s1_title, tr()$s1_sub))
  output$hdr_s2 <- renderUI(make_hdr(tr()$s2_title, tr()$s2_sub))
  output$hdr_s3 <- renderUI(make_hdr(tr()$s3_title))
  output$hdr_s4 <- renderUI(make_hdr(tr()$s4_title))
  
  raw_data <- reactive({
    if (!is.null(input$upload_csv)) {
      df <- read_csv(input$upload_csv$datapath, show_col_types = FALSE)
      clean_dataset(df)
    } else {
      load_default_dataset()
    }
  })
  
  filtered_data <- reactive({
    df <- raw_data()
    agg_mode <- if (is.null(input$f_agg)) "auto" else input$f_agg
    
    if (agg_mode == "auto") {
      df <- deduplicate_periods(df)
    } else if (agg_mode == "monthly") {
      df <- df %>% filter(`Jenis Periode` == "Bulanan")
    }
    
    req(input$f_year)
    df %>%
      filter(
        `Negara Tujuan` %in% input$f_country,
        Tahun >= input$f_year[1],
        Tahun <= input$f_year[2],
        as.character(Fase_Periode) %in% input$f_phase,
        Musim_Perjalanan %in% input$f_season
      )
  })
  
  observeEvent(input$reset_filters, {
    df <- raw_data()
    updateCheckboxGroupInput(session, "f_country", selected = c("Singapura", "Malaysia", "Thailand"))
    updateSliderInput(session, "f_year", value = c(min(df$Tahun, na.rm = TRUE), max(df$Tahun, na.rm = TRUE)))
    updateRadioButtons(session, "f_agg", selected = "auto")
    updateCheckboxGroupInput(session, "f_phase", selected = PHASE_ORDER)
    updateSelectizeInput(session, "f_season", selected = c("Peak Season", "Shoulder Season", "Low Season", "Agregat Tahunan"))
  })
  
  output$active_rows_badge <- renderUI({
    n_rows <- nrow(filtered_data())
    n_tot  <- nrow(raw_data())
    tags$div(
      class = "d-flex align-items-center justify-content-between px-3 py-2 mb-2",
      style = "background: var(--surface-subtle); border-radius: 12px; border: 1px solid var(--border-subtle); font-size: 0.78rem;",
      tags$span(style = "color: var(--text-muted); font-weight: 600;", tr()$rows_badge),
      tags$span(style = "font-family: 'JetBrains Mono', monospace; font-weight: 800; color: var(--venice-blue);", paste0(n_rows, " / ", n_tot))
    )
  })
  
  output$download_filtered <- downloadHandler(
    filename = function() paste0("indotravel_filtered_", Sys.Date(), ".csv"),
    content  = function(file) write_csv(filtered_data(), file)
  )
  
  # Active Filters Summary Bar
  render_filter_summary <- function() {
    df <- filtered_data()
    t  <- tr()
    is_id <- lang() == "ID"
    
    countries <- input$f_country
    c_txt <- if (length(countries) == 0) {
      if (is_id) "Tidak ada" else "None"
    } else if (length(countries) == 3) {
      if (is_id) "Semua Negara" else "All Destinations"
    } else {
      paste(countries, collapse = ", ")
    }
    
    y_txt <- if (!is.null(input$f_year)) paste0(input$f_year[1], "–", input$f_year[2]) else "2016–2025"
    
    phases <- input$f_phase
    p_txt <- if (length(phases) == 0) {
      if (is_id) "Tidak ada" else "None"
    } else if (length(phases) == 4) {
      if (is_id) "Semua Fase" else "All Phases"
    } else {
      paste(phases, collapse = ", ")
    }
    
    seasons <- input$f_season
    s_txt <- if (length(seasons) == 0) {
      if (is_id) "Tidak ada" else "None"
    } else if (length(seasons) == 4) {
      if (is_id) "Semua Musim" else "All Seasons"
    } else {
      paste(seasons, collapse = ", ")
    }
    
    n_rows <- nrow(df)
    n_tot  <- nrow(raw_data())
    
    tags$div(
      class = "filter-summary-bar",
      tags$div(
        class = "filter-summary-label",
        bs_icon("funnel-fill"),
        tags$span(if (is_id) "Filter Aktif:" else "Active Filters:")
      ),
      tags$span(class = "filter-summary-pill", tags$strong(if (is_id) "Negara: " else "Country: "), c_txt),
      tags$span(class = "filter-summary-pill", tags$strong(if (is_id) "Tahun: " else "Year: "), y_txt),
      tags$span(class = "filter-summary-pill", tags$strong(if (is_id) "Fase: " else "Phase: "), p_txt),
      tags$span(class = "filter-summary-pill", tags$strong(if (is_id) "Musim: " else "Season: "), s_txt),
      tags$span(
        class = "filter-summary-pill filter-summary-rows ms-auto",
        bs_icon("table"), " ",
        paste0(n_rows, " / ", n_tot, if (is_id) " baris" else " rows")
      )
    )
  }
  
  output$filter_summary_overview <- renderUI(render_filter_summary())
  output$filter_summary_patterns <- renderUI(render_filter_summary())
  output$filter_summary_profile  <- renderUI(render_filter_summary())
  output$filter_summary_business <- renderUI(render_filter_summary())
  output$filter_summary_stats    <- renderUI(render_filter_summary())
  output$filter_summary_insights <- renderUI(render_filter_summary())
  
  # TAB 1: KPI & OVERVIEW
  output$kpi_cards_row <- renderUI({
    df <- filtered_data()
    t  <- tr()
    if (nrow(df) == 0) return(tags$div(class = "alert alert-warning rounded-4", t$no_data))
    
    tot_visits <- sum(df$`Jumlah kunjungan`, na.rm = TRUE)
    tot_market <- sum(df$Estimasi_Total_Pengeluaran_USD, na.rm = TRUE)
    avg_spend  <- if (tot_visits > 0) weighted.mean(df$Rata_Rata_Pengeluaran_USD, w = df$`Jumlah kunjungan`, na.rm = TRUE) else mean(df$Rata_Rata_Pengeluaran_USD, na.rm = TRUE)
    avg_alos   <- mean(df$Rata_Rata_Lama_Tinggal_Hari, na.rm = TRUE)
    avg_sat    <- mean(df$Indeks_Kepuasan_Wisatawan, na.rm = TRUE)
    
    yr_totals <- df %>% group_by(Tahun) %>% summarise(v = sum(`Jumlah kunjungan`, na.rm = TRUE), .groups = "drop")
    rec_badge <- ""
    if (2019 %in% yr_totals$Tahun && max(yr_totals$Tahun) > 2021) {
      v_2019 <- yr_totals$v[yr_totals$Tahun == 2019]
      v_last <- yr_totals$v[yr_totals$Tahun == max(yr_totals$Tahun)]
      if (v_2019 > 0) rec_badge <- paste0(round((v_last / v_2019) * 100, 1), "% vs 2019")
    }
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      heights_equal = "row",
      tags$div(
        class = "kpi-card",
        tags$div(class = "kpi-accent-bar", style = "background: #16587B;"),
        tags$div(class = "kpi-top-row", tags$span(class = "kpi-label", t$kpi_visits), tags$span(class = "kpi-icon-pill", style = "background: rgba(22,88,123,0.12); color: #16587B;", bs_icon("airplane-fill"))),
        tags$div(class = "kpi-value", fmt_compact(tot_visits)),
        tags$div(class = "kpi-foot", if (nzchar(rec_badge)) tags$span(class = "kpi-badge", style = "background: rgba(132,179,206,0.25); color: #16587B;", rec_badge), tags$span(t$kpi_sub_visits))
      ),
      tags$div(
        class = "kpi-card",
        tags$div(class = "kpi-accent-bar", style = "background: linear-gradient(90deg, #16587B, #84B3CE);"),
        tags$div(class = "kpi-top-row", tags$span(class = "kpi-label", t$kpi_market), tags$span(class = "kpi-icon-pill", style = "background: rgba(132,179,206,0.22); color: #16587B;", bs_icon("currency-dollar"))),
        tags$div(class = "kpi-value", paste0("$", fmt_compact(tot_market))),
        tags$div(class = "kpi-foot", tags$span(t$kpi_sub_market))
      ),
      tags$div(
        class = "kpi-card",
        tags$div(class = "kpi-accent-bar", style = "background: #84B3CE;"),
        tags$div(class = "kpi-top-row", tags$span(class = "kpi-label", t$kpi_spend), tags$span(class = "kpi-icon-pill", style = "background: rgba(245,238,221,0.85); color: #16587B; border: 1px solid rgba(132,179,206,0.35);", bs_icon("wallet2"))),
        tags$div(class = "kpi-value", paste0("$", formatC(avg_spend, format = "f", digits = 0, big.mark = ","))),
        tags$div(class = "kpi-foot", tags$span(t$kpi_sub_spend))
      ),
      tags$div(
        class = "kpi-card",
        tags$div(class = "kpi-accent-bar", style = "background: linear-gradient(90deg, #84B3CE, #16587B);"),
        tags$div(class = "kpi-top-row", tags$span(class = "kpi-label", t$kpi_alos), tags$span(class = "kpi-icon-pill", style = "background: rgba(22,88,123,0.12); color: #16587B;", bs_icon("stars"))),
        tags$div(class = "kpi-value", paste0(formatC(avg_alos, format = "f", digits = 2), " ", t$days_unit)),
        tags$div(class = "kpi-foot", tags$span(class = "kpi-badge", style = "background: rgba(245,238,221,0.9); color: #16587B; border: 1px solid rgba(132,179,206,0.35);", paste0("★ ", formatC(avg_sat, format = "f", digits = 2), " / 5.0")), tags$span(t$kpi_sub_alos))
      )
    )
  })
  
  output$plt_trend_annual <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(Tahun, CountryDisplay) %>%
      summarise(
        Visits = sum(`Jumlah kunjungan`, na.rm = TRUE),
        MarketUSD = sum(Estimasi_Total_Pengeluaran_USD, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        hover_txt = paste0(
          "<b>", CountryDisplay, " (", Tahun, ")</b><br>",
          tr()$visits_unit, ": ", comma(Visits), "<br>",
          "Est. Market: $", fmt_compact(MarketUSD)
        )
      )
    p <- plot_ly(
      agg, x = ~Tahun, y = ~Visits, color = ~CountryDisplay, colors = COUNTRY_COLORS,
      type = "scatter", mode = "lines+markers", line = list(width = 3, shape = "spline"), marker = list(size = 8),
      text = ~hover_txt,
      hoverinfo = "text"
    ) %>%
      layout(
        shapes = list(list(type = "rect", xref = "x", yref = "paper", x0 = 2019.7, x1 = 2021.3, y0 = 0, y1 = 1, fillcolor = "rgba(132, 179, 206, 0.18)", line = list(width = 0))),
        annotations = list(list(x = 2020.5, y = 0.96, xref = "x", yref = "paper", text = if (lang() == "ID") "Pandemi" else "Pandemic", showarrow = FALSE, font = list(size = 11, color = "#16587B", family = "Plus Jakarta Sans")))
      )
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Tahun" else "Year", y_title = tr()$visits_unit)
  })
  
  output$plt_phase_comp <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(Fase_Periode, CountryDisplay) %>%
      summarise(Visits = sum(`Jumlah kunjungan`, na.rm = TRUE), .groups = "drop")
    p <- plot_ly(
      agg,
      x = ~Fase_Periode,
      y = ~Visits,
      color = ~CountryDisplay,
      colors = COUNTRY_COLORS,
      type = "bar",
      textposition = "none",
      hovertext = ~paste0("<b>", CountryDisplay, " — ", Fase_Periode, "</b><br>", tr()$visits_unit, ": ", comma(Visits)),
      hoverinfo = "text"
    ) %>%
      layout(barmode = "group")
    style_plotly(p, is_dark(), x_title = "", y_title = tr()$visits_unit)
  })
  
  output$plt_market_share <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(CountryDisplay) %>%
      summarise(Visits = sum(`Jumlah kunjungan`, na.rm = TRUE), MarketUSD = sum(Estimasi_Total_Pengeluaran_USD, na.rm = TRUE), .groups = "drop") %>%
      mutate(col = COUNTRY_COLORS[CountryDisplay])
    
    # Domain simetris untuk dua donut chart
    # Donut Kiri:  x dari 0.04 s/d 0.48 (lebar 0.44), titik tengah X = 0.26
    # Donut Kanan: x dari 0.52 s/d 0.96 (lebar 0.44), titik tengah X = 0.74
    # Keduanya memiliki rentang Y dari 0.04 s/d 0.96, titik tengah Y = 0.50
    p <- plot_ly() %>%
      add_pie(
        data = agg,
        labels = ~CountryDisplay,
        values = ~Visits,
        hole = 0.58,
        domain = list(x = c(0.04, 0.48), y = c(0.04, 0.96)),
        marker = list(colors = agg$col),
        textinfo = "label+percent",
        insidetextorientation = "horizontal",
        hovertemplate = "<b>%{label}</b><br>Visits: %{value:,.0f} (%{percent})<extra></extra>"
      ) %>%
      add_pie(
        data = agg,
        labels = ~CountryDisplay,
        values = ~MarketUSD,
        hole = 0.58,
        domain = list(x = c(0.52, 0.96), y = c(0.04, 0.96)),
        marker = list(colors = agg$col),
        textinfo = "label+percent",
        insidetextorientation = "horizontal",
        hovertemplate = "<b>%{label}</b><br>Market: $%{value:,.0f} (%{percent})<extra></extra>"
      ) %>%
      layout(
        annotations = list(
          list(
            text = if (lang() == "ID") "<b>Volume<br>Kunjungan</b>" else "<b>Visit<br>Volume</b>",
            x = 0.26,
            y = 0.50,
            xref = "paper",
            yref = "paper",
            xanchor = "center",
            yanchor = "middle",
            align = "center",
            showarrow = FALSE,
            font = list(
              family = "Plus Jakarta Sans, sans-serif",
              size = 12.5,
              color = if (is_dark()) "#F5EEDD" else "#16587B"
            )
          ),
          list(
            text = if (lang() == "ID") "<b>Nilai Pasar<br>(USD)</b>" else "<b>Market Value<br>(USD)</b>",
            x = 0.74,
            y = 0.50,
            xref = "paper",
            yref = "paper",
            xanchor = "center",
            yanchor = "middle",
            align = "center",
            showarrow = FALSE,
            font = list(
              family = "Plus Jakarta Sans, sans-serif",
              size = 12.5,
              color = if (is_dark()) "#F5EEDD" else "#16587B"
            )
          )
        )
      )
    style_plotly(p, is_dark(), show_legend = TRUE, margin_custom = list(t = 35, r = 24, b = 24, l = 24))
  })
  
  # TAB 2: POLA PERJALANAN
  output$plt_season_heatmap <- renderPlotly({
    df <- filtered_data() %>% filter(`Jenis Periode` == "Bulanan", Periode %in% MONTH_ORDER)
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    agg <- df %>% mutate(Periode = factor(Periode, levels = MONTH_ORDER)) %>% group_by(Tahun, Periode) %>% summarise(Visits = sum(`Jumlah kunjungan`, na.rm = TRUE), .groups = "drop")
    h_scale <- if (is_dark()) {
      list(c(0, "#122836"), c(0.4, "#16587B"), c(0.75, "#84B3CE"), c(1, "#F5EEDD"))
    } else {
      list(c(0, "#F5EEDD"), c(0.35, "#B4D3E5"), c(0.7, "#84B3CE"), c(1, "#16587B"))
    }
    p <- plot_ly(agg, x = ~Periode, y = ~as.factor(Tahun), z = ~Visits, type = "heatmap", colorscale = h_scale,
                 text = ~paste0("<b>", Periode, " ", Tahun, "</b><br>", tr()$visits_unit, ": ", comma(Visits)), hoverinfo = "text")
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Bulan" else "Month", y_title = if (lang() == "ID") "Tahun" else "Year", show_legend = FALSE)
  })
  
  output$plt_booking_shift <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    agg <- df %>% count(Tahun, Pola_Pemesanan_Dominan) %>% group_by(Tahun) %>% mutate(Pct = round(n / sum(n) * 100, 1)) %>% ungroup()
    b_cols <- c("OTA (Online Travel Agent)" = "#16587B", "Pemesanan Langsung (Direct)" = "#84B3CE", "Agen Perjalanan" = "#C49A6C")
    p <- plot_ly(
      agg, x = ~as.factor(Tahun), y = ~Pct, color = ~Pola_Pemesanan_Dominan, colors = b_cols, type = "bar",
      textposition = "none",
      hovertext = ~paste0("<b>", Pola_Pemesanan_Dominan, " (", Tahun, ")</b><br>", Pct, "%"),
      hoverinfo = "text"
    ) %>% layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Tahun" else "Year", y_title = "Share (%)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  output$plt_alos_leadtime <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(CountryDisplay) %>%
      summarise(ALOS = round(mean(Rata_Rata_Lama_Tinggal_Hari, na.rm = TRUE), 2), LeadTime = round(mean(Lead_Time_Pemesanan_Hari, na.rm = TRUE), 1), .groups = "drop")
    p <- plot_ly(agg, x = ~CountryDisplay) %>%
      add_bars(
        y = ~ALOS,
        name = if (lang() == "ID") "Lama Tinggal (Hari)" else "Length of Stay (Days)",
        marker = list(color = "#16587B"),
        textposition = "none",
        hovertext = ~paste0("<b>", CountryDisplay, "</b><br>", if (lang() == "ID") "Lama Tinggal: " else "Length of Stay: ", ALOS, " ", tr()$days_unit),
        hoverinfo = "text"
      ) %>%
      add_bars(
        y = ~LeadTime,
        name = if (lang() == "ID") "Lead Time Pesan (Hari)" else "Booking Lead Time (Days)",
        marker = list(color = "#84B3CE"),
        textposition = "none",
        hovertext = ~paste0("<b>", CountryDisplay, "</b><br>", if (lang() == "ID") "Lead Time: " else "Booking Lead Time: ", LeadTime, " ", tr()$days_unit),
        hoverinfo = "text"
      ) %>%
      layout(barmode = "group")
    style_plotly(p, is_dark(), x_title = "", y_title = tr()$days_unit, margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  output$plt_transport_mode <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(CountryDisplay) %>%
      summarise(AirPct = round(mean(Persentase_Pesawat_Udara, na.rm = TRUE), 1), NonAirPct = round(100 - AirPct, 1), .groups = "drop")
    p <- plot_ly(agg, y = ~CountryDisplay, orientation = "h") %>%
      add_bars(
        x = ~AirPct,
        name = if (lang() == "ID") "Pesawat Udara (%)" else "Air Travel (%)",
        marker = list(color = "#16587B"),
        textposition = "none",
        hovertext = ~paste0("<b>", CountryDisplay, "</b><br>", if (lang() == "ID") "Pesawat Udara: " else "Air Travel: ", AirPct, "%"),
        hoverinfo = "text"
      ) %>%
      add_bars(
        x = ~NonAirPct,
        name = if (lang() == "ID") "Ferry / Darat (%)" else "Ferry / Land (%)",
        marker = list(color = "#84B3CE"),
        textposition = "none",
        hovertext = ~paste0("<b>", CountryDisplay, "</b><br>", if (lang() == "ID") "Ferry / Darat: " else "Ferry / Land: ", NonAirPct, "%"),
        hoverinfo = "text"
      ) %>%
      layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = "Share (%)", y_title = "", margin_custom = list(t = 65, r = 20, b = 48, l = 95))
  })
  
  # TAB 3: KARAKTERISTIK WISATAWAN
  output$plt_age_shift <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    agg <- df %>% count(Fase_Periode, Kelompok_Usia_Dominan) %>% group_by(Fase_Periode) %>% mutate(Pct = round(n / sum(n) * 100, 1)) %>% ungroup()
    age_cols <- c("Gen Z (18-24)" = "#84B3CE", "Milenial (25-39)" = "#16587B", "Gen X (40-54)" = "#3D7A99", "Baby Boomer (55+)" = "#C49A6C")
    p <- plot_ly(
      agg,
      x = ~Fase_Periode,
      y = ~Pct,
      color = ~Kelompok_Usia_Dominan,
      colors = age_cols,
      type = "bar",
      textposition = "none",
      hovertext = ~paste0("<b>", Kelompok_Usia_Dominan, "</b><br>", Fase_Periode, ": ", Pct, "%"),
      hoverinfo = "text"
    ) %>% layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = "", y_title = "Share (%)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  output$plt_purpose_country <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      count(CountryDisplay, Tujuan_Perjalanan_Dominan) %>%
      group_by(CountryDisplay) %>%
      mutate(Pct = round(n / sum(n) * 100, 1)) %>%
      ungroup()
    purp_cols <- c("Liburan & Rekreasi" = "#16587B", "Belanja & Kuliner" = "#C49A6C", "Wisata Medis" = "#84B3CE", "Bisnis & MICE" = "#0F3D56", "Kunjungan Keluarga (VFR)" = "#5B96B2")
    p <- plot_ly(
      agg, x = ~CountryDisplay, y = ~Pct, color = ~Tujuan_Perjalanan_Dominan, colors = purp_cols, type = "bar",
      textposition = "none",
      hovertext = ~paste0("<b>", Tujuan_Perjalanan_Dominan, "</b><br>", CountryDisplay, ": ", Pct, "%"),
      hoverinfo = "text"
    ) %>% layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = "", y_title = "Share (%)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  output$plt_group_origin <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    agg <- df %>% count(Kota_Asal_Keberangkatan_Utama, Tipe_Rombongan_Dominan) %>% group_by(Kota_Asal_Keberangkatan_Utama) %>% mutate(Total = sum(n)) %>% ungroup()
    grp_cols <- c("#16587B", "#84B3CE", "#C49A6C", "#0F3D56", "#5B96B2", "#9BBECF")
    p <- plot_ly(
      agg, y = ~reorder(Kota_Asal_Keberangkatan_Utama, Total), x = ~n, color = ~Tipe_Rombongan_Dominan, colors = grp_cols, type = "bar", orientation = "h",
      textposition = "none",
      hovertext = ~paste0("<b>", Kota_Asal_Keberangkatan_Utama, "</b><br>", Tipe_Rombongan_Dominan, ": ", n, if (lang() == "ID") " periode" else " periods"),
      hoverinfo = "text"
    ) %>% layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Frekuensi Periode Dominan" else "Dominant Period Count", y_title = "", margin_custom = list(t = 65, r = 24, b = 48, l = 120))
  })
  
  output$plt_loyalty_leisure <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(CountryDisplay) %>%
      summarise(RepeatPct = round(mean(Persentase_Wisatawan_Berulang, na.rm = TRUE), 1), LeisurePct = round(mean(Persentase_Tujuan_Liburan, na.rm = TRUE), 1), .groups = "drop")
    p <- plot_ly(agg, x = ~CountryDisplay) %>%
      add_bars(
        y = ~RepeatPct,
        name = if (lang() == "ID") "Wisatawan Berulang (%)" else "Repeat Visitors (%)",
        marker = list(color = "#84B3CE"),
        textposition = "none",
        hovertext = ~paste0("<b>", CountryDisplay, "</b><br>", if (lang() == "ID") "Wisatawan Berulang: " else "Repeat Visitors: ", RepeatPct, "%"),
        hoverinfo = "text"
      ) %>%
      add_bars(
        y = ~LeisurePct,
        name = if (lang() == "ID") "Tujuan Liburan (%)" else "Leisure Share (%)",
        marker = list(color = "#16587B"),
        textposition = "none",
        hovertext = ~paste0("<b>", CountryDisplay, "</b><br>", if (lang() == "ID") "Tujuan Liburan: " else "Leisure Share: ", LeisurePct, "%"),
        hoverinfo = "text"
      ) %>%
      layout(barmode = "group", yaxis = list(range = c(0, 100)))
    style_plotly(p, is_dark(), x_title = "", y_title = "Persentase (%)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  # TAB 4: PELUANG BISNIS
  output$plt_opportunity_matrix <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(CountryDisplay, Fase_Periode) %>%
      summarise(
        AvgSpend = round(mean(Rata_Rata_Pengeluaran_USD, na.rm = TRUE), 1),
        AvgSat = round(mean(Indeks_Kepuasan_Wisatawan, na.rm = TRUE), 2),
        TotalMkt = sum(Estimasi_Total_Pengeluaran_USD, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        hover_txt = paste0(
          "<b>", CountryDisplay, " (", Fase_Periode, ")</b><br>Avg Spend: $", comma(AvgSpend),
          "<br>Satisfaction: ", AvgSat, " / 5.0<br>Est. Market: $", fmt_compact(TotalMkt)
        )
      )
    p <- plot_ly(
      agg, x = ~AvgSpend, y = ~AvgSat, size = ~TotalMkt, color = ~CountryDisplay, colors = COUNTRY_COLORS,
      type = "scatter", mode = "markers",
      sizes = c(14, 52), marker = list(opacity = 0.85, line = list(width = 1.5, color = "#FAF7F2")),
      hovertext = ~hover_txt,
      hoverinfo = "text"
    )
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Rata-rata Pengeluaran / Orang (USD)" else "Avg Spend / Traveler (USD)", y_title = if (lang() == "ID") "Indeks Kepuasan (1–5)" else "Satisfaction Index (1–5)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  output$plt_payment_qris <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    agg <- df %>% count(Tahun, Metode_Pembayaran_Dominan) %>% group_by(Tahun) %>% mutate(Pct = round(n / sum(n) * 100, 1)) %>% ungroup()
    pay_cols <- c("E-Wallet / QRIS Cross-Border" = "#16587B", "Kartu Kredit / Debit" = "#84B3CE", "Tunai" = "#C49A6C")
    p <- plot_ly(
      agg, x = ~as.factor(Tahun), y = ~Pct, color = ~Metode_Pembayaran_Dominan, colors = pay_cols, type = "bar",
      textposition = "none",
      hovertext = ~paste0("<b>", Metode_Pembayaran_Dominan, " (", Tahun, ")</b><br>", Pct, "%"),
      hoverinfo = "text"
    ) %>% layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Tahun" else "Year", y_title = "Share (%)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  output$plt_spend_accomm <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    agg <- df %>% count(Kategori_Pengeluaran_Terbesar, Tipe_Akomodasi_Dominan) %>% group_by(Kategori_Pengeluaran_Terbesar) %>% mutate(Total = sum(n)) %>% ungroup()
    accomm_cols <- c("#16587B", "#84B3CE", "#C49A6C", "#0F3D56", "#5B96B2")
    p <- plot_ly(
      agg, y = ~reorder(Kategori_Pengeluaran_Terbesar, Total), x = ~n, color = ~Tipe_Akomodasi_Dominan, colors = accomm_cols, type = "bar", orientation = "h",
      textposition = "none",
      hovertext = ~paste0("<b>", Kategori_Pengeluaran_Terbesar, "</b><br>", Tipe_Akomodasi_Dominan, ": ", n, if (lang() == "ID") " periode" else " periods"),
      hoverinfo = "text"
    ) %>% layout(barmode = "stack")
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Frekuensi Periode" else "Period Frequency", y_title = "", margin_custom = list(t = 65, r = 20, b = 48, l = 135))
  })
  
  output$plt_halal_trend <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) == 0) return(empty_plotly(tr()$no_data, is_dark()))
    is_en <- lang() == "EN"
    agg <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(Tahun, CountryDisplay) %>%
      summarise(HalalPct = round(mean(Preferensi_Layanan_Halal_Persen, na.rm = TRUE), 1), .groups = "drop")
    p <- plot_ly(agg, x = ~Tahun, y = ~HalalPct, color = ~CountryDisplay, colors = COUNTRY_COLORS, type = "scatter", mode = "lines+markers",
                 line = list(width = 3, shape = "spline"), marker = list(size = 8),
                 text = ~paste0("<b>", CountryDisplay, " (", Tahun, ")</b><br>Halal Pref: ", HalalPct, "%"), hoverinfo = "text")
    style_plotly(p, is_dark(), x_title = if (lang() == "ID") "Tahun" else "Year", y_title = if (lang() == "ID") "Preferensi Layanan Halal (%)" else "Halal Service Preference (%)", margin_custom = list(t = 65, r = 20, b = 48, l = 55))
  })
  
  # TAB 5: LAB STATISTIK & REGRESI
  reg_fit_data <- reactive({
    df <- filtered_data()
    req(input$stat_var_x, input$stat_var_y)
    if (nrow(df) < 3) return(NULL)
    x_col <- input$stat_var_x; y_col <- input$stat_var_y
    plot_df <- df %>%
      mutate(.x = .data[[x_col]], .y = .data[[y_col]]) %>%
      filter(is.finite(.x), is.finite(.y))
    if (nrow(plot_df) < 3 || sd(plot_df$.x) == 0 || sd(plot_df$.y) == 0) return(NULL)
    
    fit <- lm(.y ~ .x, data = plot_df)
    s <- summary(fit)
    ci <- tryCatch(confint(fit), error = function(e) matrix(c(NA, NA, NA, NA), nrow = 2))
    f <- s$fstatistic
    p_model <- if (!is.null(f) && length(f) >= 3) pf(f[1], f[2], f[3], lower.tail = FALSE) else NA
    ct <- tryCatch(cor.test(plot_df$.x, plot_df$.y), error = function(e) NULL)
    
    list(
      plot_df  = plot_df,
      fit      = fit,
      summary  = s,
      confint  = ci,
      p_model  = p_model,
      f_stat   = if (!is.null(f)) f[1] else NA,
      cor_test = ct,
      n        = nrow(plot_df),
      r2       = s$r.squared,
      adj_r2   = s$adj.r.squared,
      rse      = s$sigma,
      df_res   = s$df[2],
      b0       = coef(fit)[1],
      b1       = coef(fit)[2],
      se0      = s$coefficients[1, 2],
      se1      = s$coefficients[2, 2],
      t0       = s$coefficients[1, 3],
      t1       = s$coefficients[2, 3],
      p0       = s$coefficients[1, 4],
      p1       = s$coefficients[2, 4],
      x_name   = x_col,
      y_name   = y_col
    )
  })
  
  output$stat_regression_metrics <- renderUI({
    m <- reg_fit_data()
    t <- tr()
    is_id <- lang() == "ID"
    if (is.null(m)) {
      return(tags$div(class = "alert alert-warning rounded-4 mb-3", t$no_data))
    }
    
    b0_fmt <- round(m$b0, 2)
    b1_fmt <- round(abs(m$b1), 3)
    sign_op <- if (m$b1 >= 0) " + " else " - "
    eq_str <- paste0("ŷ = ", b0_fmt, sign_op, b1_fmt, " · X")
    
    p_str <- if (is.na(m$p_model)) "-" else if (m$p_model < 0.001) "< 0.001 (***)" else formatC(m$p_model, format = "f", digits = 4)
    sig_badge <- if (!is.na(m$p_model) && m$p_model < 0.05) {
      tags$span(class = "reg-badge-sig", if (is_id) "Signifikan (p < 0.05)" else "Significant (p < 0.05)")
    } else {
      tags$span(class = "reg-badge-ns", if (is_id) "Tidak Signifikan (p ≥ 0.05)" else "Not Significant")
    }
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      tags$div(
        class = "reg-metric-card",
        tags$div(class = "reg-metric-label", t$reg_eq_title),
        tags$div(class = "reg-metric-value", eq_str),
        tags$div(class = "reg-metric-sub", if (is_id) "Estimator OLS Linier" else "OLS Linear Estimate")
      ),
      tags$div(
        class = "reg-metric-card",
        tags$div(class = "reg-metric-label", t$reg_r2_title),
        tags$div(class = "reg-metric-value", paste0(formatC(m$r2 * 100, format = "f", digits = 1), "%")),
        tags$div(class = "reg-metric-sub", paste0("Adj. R²: ", formatC(m$adj_r2 * 100, format = "f", digits = 1), "%"))
      ),
      tags$div(
        class = "reg-metric-card",
        tags$div(class = "reg-metric-label", t$reg_sig_title),
        tags$div(class = "reg-metric-value", p_str),
        tags$div(class = "reg-metric-sub", sig_badge)
      ),
      tags$div(
        class = "reg-metric-card",
        tags$div(class = "reg-metric-label", t$reg_rse_title),
        tags$div(class = "reg-metric-value", formatC(m$rse, format = "f", digits = 2)),
        tags$div(class = "reg-metric-sub", paste0("N = ", m$n, " • df = ", m$df_res))
      )
    )
  })
  
  output$reg_coef_table_ui <- renderUI({
    m <- reg_fit_data()
    if (is.null(m)) return(NULL)
    is_id <- lang() == "ID"
    
    get_stars <- function(p) {
      if (is.na(p)) ""
      else if (p < 0.001) "***"
      else if (p < 0.01) "**"
      else if (p < 0.05) "*"
      else if (p < 0.1) "."
      else "ns"
    }
    
    tags$div(
      tags$h6(
        class = "fw-bold mb-2 d-flex align-items-center justify-content-between",
        tags$span(style = "color: var(--venice-blue);", bs_icon("table"), " ", tr()$reg_table_title),
        tags$span(style = "font-size: 0.72rem; color: var(--text-muted); font-weight: normal;",
                  "Signif: *** <0.001, ** <0.01, * <0.05, . <0.1")
      ),
      tags$table(
        class = "reg-table",
        tags$thead(
          tags$tr(
            tags$th(if (is_id) "Parameter" else "Term"),
            tags$th(if (is_id) "Koef (β)" else "Estimate (β)"),
            tags$th("Std. Error"),
            tags$th("t-Stat"),
            tags$th("p-Value"),
            tags$th("95% CI")
          )
        ),
        tags$tbody(
          tags$tr(
            tags$td(tags$strong(if (is_id) "Konstanta (β₀)" else "Intercept (β₀)")),
            tags$td(tags$code(formatC(m$b0, format = "f", digits = 2))),
            tags$td(formatC(m$se0, format = "f", digits = 2)),
            tags$td(formatC(m$t0, format = "f", digits = 2)),
            tags$td(paste0(format.pval(m$p0, digits = 3, eps = 0.0001), " ", get_stars(m$p0))),
            tags$td(tags$small(paste0("[", formatC(m$confint[1, 1], format = "f", digits = 1), ", ", formatC(m$confint[1, 2], format = "f", digits = 1), "]")))
          ),
          tags$tr(
            tags$td(tags$strong(str_trunc(m$x_name, 22))),
            tags$td(tags$code(class = "fw-bold", formatC(m$b1, format = "f", digits = 3))),
            tags$td(formatC(m$se1, format = "f", digits = 3)),
            tags$td(formatC(m$t1, format = "f", digits = 2)),
            tags$td(tags$strong(paste0(format.pval(m$p1, digits = 3, eps = 0.0001), " ", get_stars(m$p1)))),
            tags$td(tags$small(paste0("[", formatC(m$confint[2, 1], format = "f", digits = 2), ", ", formatC(m$confint[2, 2], format = "f", digits = 2), "]")))
          )
        )
      )
    )
  })
  
  output$reg_interpretation_ui <- renderUI({
    m <- reg_fit_data()
    if (is.null(m)) return(NULL)
    is_id <- lang() == "ID"
    b1_dir <- if (m$b1 > 0) { if (is_id) "peningkatan" else "increase" } else { if (is_id) "penurunan" else "decrease" }
    r_val <- if (!is.null(m$cor_test)) m$cor_test$estimate else cor(m$plot_df$.x, m$plot_df$.y)
    r_str <- if (abs(r_val) >= 0.7) { if (is_id) "kuat" else "strong" } else if (abs(r_val) >= 0.4) { if (is_id) "moderat/sedang" else "moderate" } else { if (is_id) "lemah" else "weak" }
    
    body_txt <- if (is_id) {
      tagList(
        tags$p(class = "mb-1",
               tags$strong("• Efek Marginal: "),
               paste0("Setiap penambahan 1 unit pada variabel ", tags$em(m$x_name), ", diestimasikan terjadi ", b1_dir, " sebesar "),
               tags$strong(paste0(formatC(abs(m$b1), format = "f", digits = 3), " unit")),
               paste0(" pada ", tags$em(m$y_name), " (ceteris paribus).")
        ),
        tags$p(class = "mb-1",
               tags$strong("• Daya Jelas Model: "),
               paste0("Model regresi ini mampu menjelaskan "),
               tags$strong(paste0(formatC(m$r2 * 100, format = "f", digits = 1), "%")),
               paste0(" variasi pada data (korelasi Pearson r = ", formatC(r_val, format = "f", digits = 2), ", kategori ", r_str, ").")
        ),
        tags$p(class = "mb-0",
               tags$strong("• Uji Hipotesis: "),
               if (!is.na(m$p1) && m$p1 < 0.05) {
                 paste0("Terdapat bukti statistik yang signifikan (p = ", format.pval(m$p1, digits = 3, eps = 0.0001), " < 0.05) untuk menolak H₀, membuktikan pengaruh nyata variabel independen terhadap variabel dependen.")
               } else {
                 paste0("Belum cukup bukti statistik (p = ", format.pval(m$p1, digits = 3, eps = 0.0001), " ≥ 0.05) untuk menyatakan hubungan linier yang signifikan pada tingkat kepercayaan 95%.")
               }
        )
      )
    } else {
      tagList(
        tags$p(class = "mb-1",
               tags$strong("• Marginal Effect: "),
               paste0("Each 1-unit increase in ", tags$em(m$x_name), " is associated with an expected "),
               tags$strong(paste0(b1_dir, " of ", formatC(abs(m$b1), format = "f", digits = 3), " units")),
               paste0(" in ", tags$em(m$y_name), " holding other factors constant.")
        ),
        tags$p(class = "mb-1",
               tags$strong("• Explanatory Power: "),
               paste0("This linear model accounts for "),
               tags$strong(paste0(formatC(m$r2 * 100, format = "f", digits = 1), "%")),
               paste0(" of the variation (Pearson r = ", formatC(r_val, format = "f", digits = 2), ", ", r_str, " association).")
        ),
        tags$p(class = "mb-0",
               tags$strong("• Hypothesis Test: "),
               if (!is.na(m$p1) && m$p1 < 0.05) {
                 paste0("Statistically significant relationship observed (p = ", format.pval(m$p1, digits = 3, eps = 0.0001), " < 0.05), rejecting the null hypothesis H₀.")
               } else {
                 paste0("Insufficient statistical evidence (p = ", format.pval(m$p1, digits = 3, eps = 0.0001), " ≥ 0.05) to conclude a linear relationship at the 95% confidence level.")
               }
        )
      )
    }
    
    tags$div(
      class = "reg-interpret-box",
      tags$div(class = "fw-bold mb-1 d-flex align-items-center gap-1", style = "color: var(--venice-blue);", bs_icon("lightbulb-fill"), " ", tr()$reg_interp_title),
      body_txt
    )
  })
  
  output$plt_stat_scatter <- renderPlotly({
    m <- reg_fit_data()
    if (is.null(m)) return(empty_plotly(tr()$no_data, is_dark()))
    
    is_en <- lang() == "EN"
    plot_df <- m$plot_df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en))
    reg_mode <- if (is.null(input$stat_reg_mode)) "pooled" else input$stat_reg_mode
    show_ci <- if (is.null(input$stat_show_ci)) TRUE else isTRUE(input$stat_show_ci)
    
    p <- plot_ly(
      plot_df, x = ~.x, y = ~.y, color = ~CountryDisplay, colors = COUNTRY_COLORS,
      type = "scatter", mode = "markers", marker = list(size = 8.5, opacity = 0.8),
      text = ~paste0("<b>", CountryDisplay, " (", Periode, " ", Tahun, ")</b><br>", m$x_name, ": ", round(.x, 2), "<br>", m$y_name, ": ", round(.y, 2)),
      hoverinfo = "text"
    )
    
    if (reg_mode == "pooled") {
      new_x <- data.frame(.x = seq(min(plot_df$.x), max(plot_df$.x), length.out = 100))
      preds <- predict(m$fit, newdata = new_x, interval = "confidence", level = 0.95)
      new_x$fit <- preds[, "fit"]
      new_x$lwr <- preds[, "lwr"]
      new_x$upr <- preds[, "upr"]
      
      if (show_ci) {
        ci_fill <- if (is_dark()) "rgba(132, 179, 206, 0.2)" else "rgba(22, 88, 123, 0.12)"
        p <- p %>% add_ribbons(
          data = new_x, x = ~.x, ymin = ~lwr, ymax = ~upr,
          name = "95% Confidence Band", fillcolor = ci_fill,
          line = list(color = "transparent"), inherit = FALSE, hoverinfo = "none"
        )
      }
      
      line_col <- if (is_dark()) "#84B3CE" else "#16587B"
      p <- p %>% add_lines(
        data = new_x, x = ~.x, y = ~fit,
        name = "Pooled OLS Trendline",
        line = list(color = line_col, width = 3), inherit = FALSE,
        hoverinfo = "text",
        text = paste0("OLS Fit: ŷ = ", round(m$b0, 2), if (m$b1 >= 0) " + " else " - ", round(abs(m$b1), 3), "·X")
      )
    } else {
      countries <- unique(plot_df$CountryDisplay)
      for (ctry in countries) {
        c_sub <- plot_df %>% filter(CountryDisplay == ctry)
        if (nrow(c_sub) >= 3 && sd(c_sub$.x) > 0) {
          c_fit <- lm(.y ~ .x, data = c_sub)
          c_nx <- data.frame(.x = seq(min(c_sub$.x), max(c_sub$.x), length.out = 60))
          c_nx$fit <- predict(c_fit, newdata = c_nx)
          col_val <- COUNTRY_COLORS[ctry]
          p <- p %>% add_lines(
            data = c_nx, x = ~.x, y = ~fit,
            name = paste0(ctry, " (R² = ", round(summary(c_fit)$r.squared * 100, 1), "%)"),
            line = list(color = col_val, width = 2.4, dash = "dash"),
            inherit = FALSE
          )
        }
      }
    }
    
    style_plotly(p, is_dark(), x_title = m$x_name, y_title = m$y_name)
  })
  
  output$plt_corr_matrix <- renderPlotly({
    df <- filtered_data()
    if (nrow(df) < 3) return(empty_plotly(tr()$no_data, is_dark()))
    num_df <- df %>% select(all_of(NUMERIC_VARS))
    keep <- sapply(num_df, function(v) is.finite(sd(v, na.rm = TRUE)) && sd(v, na.rm = TRUE) > 0)
    num_df <- num_df[, keep, drop = FALSE]
    if (ncol(num_df) < 2) return(empty_plotly(tr()$no_data, is_dark()))
    cmat <- round(cor(num_df, use = "complete.obs"), 2)
    
    lbl_map_id <- c(
      "Jumlah kunjungan"                = "Kunjungan",
      "Rata_Rata_Pengeluaran_USD"       = "Pengeluaran",
      "Estimasi_Total_Pengeluaran_USD"  = "Total Pasar",
      "Rata_Rata_Lama_Tinggal_Hari"     = "Lama Tinggal",
      "Lead_Time_Pemesanan_Hari"        = "Lead Time",
      "Persentase_Pesawat_Udara"        = "% Pesawat",
      "Persentase_Tujuan_Liburan"       = "% Liburan",
      "Persentase_Wisatawan_Berulang"   = "% Repeat",
      "Preferensi_Layanan_Halal_Persen" = "% Halal",
      "Indeks_Kepuasan_Wisatawan"       = "Kepuasan"
    )
    lbl_map_en <- c(
      "Jumlah kunjungan"                = "Visits",
      "Rata_Rata_Pengeluaran_USD"       = "Spend",
      "Estimasi_Total_Pengeluaran_USD"  = "Market Size",
      "Rata_Rata_Lama_Tinggal_Hari"     = "Stay Length",
      "Lead_Time_Pemesanan_Hari"        = "Lead Time",
      "Persentase_Pesawat_Udara"        = "% Flight",
      "Persentase_Tujuan_Liburan"       = "% Leisure",
      "Persentase_Wisatawan_Berulang"   = "% Repeat",
      "Preferensi_Layanan_Halal_Persen" = "% Halal",
      "Indeks_Kepuasan_Wisatawan"       = "Satisfaction"
    )
    lbl_map <- if (lang() == "ID") lbl_map_id else lbl_map_en
    display_names <- unname(ifelse(!is.na(lbl_map[colnames(cmat)]), lbl_map[colnames(cmat)], str_trunc(colnames(cmat), 12)))
    
    mid_col <- if (is_dark()) "#122836" else "#F5EEDD"
    text_sub <- if (is_dark()) "#84B3CE" else "#5E7A8A"
    
    p <- plot_ly(
      x = display_names, y = display_names, z = cmat, type = "heatmap", zmin = -1, zmax = 1,
      colorscale = list(c(0, "#C49A6C"), c(0.5, mid_col), c(1, "#16587B")),
      hovertemplate = "<b>%{x}</b> × <b>%{y}</b><br>Korelasi: <b>%{z:.2f}</b><extra></extra>"
    ) %>%
      layout(
        xaxis = list(tickangle = -35, tickfont = list(size = 9.5, color = text_sub)),
        yaxis = list(tickfont = list(size = 9.5, color = text_sub))
      )
    style_plotly(p, is_dark(), show_legend = FALSE, margin_custom = list(t = 25, r = 20, b = 70, l = 85))
  })
  
  output$tbl_summary_stats <- renderDT({
    df <- filtered_data()
    if (nrow(df) == 0) return(NULL)
    is_en <- lang() == "EN"
    summary_df <- df %>%
      mutate(CountryDisplay = clean_country_name(`Negara Tujuan`, is_en)) %>%
      group_by(CountryDisplay) %>%
      summarise(
        `N Baris`            = n(),
        `Total Kunjungan`    = sum(`Jumlah kunjungan`, na.rm = TRUE),
        `Avg Spend (USD)`    = round(mean(Rata_Rata_Pengeluaran_USD, na.rm = TRUE), 2),
        `Total Pasar (USD)`  = round(sum(Estimasi_Total_Pengeluaran_USD, na.rm = TRUE), 0),
        `Avg ALOS (Hari)`    = round(mean(Rata_Rata_Lama_Tinggal_Hari, na.rm = TRUE), 2),
        `Avg Lead Time`      = round(mean(Lead_Time_Pemesanan_Hari, na.rm = TRUE), 1),
        `Repeat Visitor (%)` = round(mean(Persentase_Wisatawan_Berulang, na.rm = TRUE), 1),
        `Halal Pref (%)`     = round(mean(Preferensi_Layanan_Halal_Persen, na.rm = TRUE), 1),
        `Kepuasan (1-5)`     = round(mean(Indeks_Kepuasan_Wisatawan, na.rm = TRUE), 2),
        .groups = "drop"
      ) %>%
      rename(`Negara Tujuan` = CountryDisplay)
    datatable(summary_df, rownames = FALSE, options = list(dom = "t", scrollX = TRUE, pageLength = 10)) %>%
      formatCurrency(c("Avg Spend (USD)", "Total Pasar (USD)"), currency = "$", digits = 0) %>%
      formatRound(c("Total Kunjungan"), digits = 0)
  })
  
  output$tbl_raw_data <- renderDT({
    datatable(filtered_data(), rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE, autoWidth = TRUE)) %>%
      formatRound(c("Jumlah kunjungan", "Estimasi_Total_Pengeluaran_USD"), digits = 0)
  })
  
  # TAB 6: DYNAMIC BUSINESS INSIGHTS & STRATEGY ENGINE
  insights_payload <- reactive({
    df <- filtered_data()
    if (nrow(df) == 0) return(NULL)
    by_country <- df %>%
      group_by(`Negara Tujuan`) %>%
      summarise(
        Visits = sum(`Jumlah kunjungan`, na.rm = TRUE), MarketUSD = sum(Estimasi_Total_Pengeluaran_USD, na.rm = TRUE),
        AvgSpend = mean(Rata_Rata_Pengeluaran_USD, na.rm = TRUE), ALOS = mean(Rata_Rata_Lama_Tinggal_Hari, na.rm = TRUE),
        LeadTime = mean(Lead_Time_Pemesanan_Hari, na.rm = TRUE), Repeat = mean(Persentase_Wisatawan_Berulang, na.rm = TRUE),
        Halal = mean(Preferensi_Layanan_Halal_Persen, na.rm = TRUE), Sat = mean(Indeks_Kepuasan_Wisatawan, na.rm = TRUE),
        .groups = "drop"
      )
    
    qris_recent <- df %>% filter(Tahun >= 2023)
    qris_share <- if (nrow(qris_recent) > 0) round(mean(qris_recent$Metode_Pembayaran_Dominan == "E-Wallet / QRIS Cross-Border") * 100, 1) else round(mean(df$Metode_Pembayaran_Dominan == "E-Wallet / QRIS Cross-Border") * 100, 1)
    peak_avg <- df %>% filter(Musim_Perjalanan == "Peak Season") %>% summarise(m = mean(`Jumlah kunjungan`, na.rm = TRUE)) %>% pull(m)
    low_avg  <- df %>% filter(Musim_Perjalanan == "Low Season") %>% summarise(m = mean(`Jumlah kunjungan`, na.rm = TRUE)) %>% pull(m)
    peak_lift <- if (!is.na(peak_avg) && !is.na(low_avg) && low_avg > 0) round(((peak_avg - low_avg) / low_avg) * 100, 1) else NA
    reg_hub <- df %>% filter(Kota_Asal_Keberangkatan_Utama != "Jabodetabek") %>% count(Kota_Asal_Keberangkatan_Utama, sort = TRUE) %>% slice_head(n = 2) %>% pull(Kota_Asal_Keberangkatan_Utama)
    top_cat <- df %>% count(Kategori_Pengeluaran_Terbesar, sort = TRUE) %>% slice_head(n = 2) %>% pull(Kategori_Pengeluaran_Terbesar)
    
    list(
      total_market = sum(df$Estimasi_Total_Pengeluaran_USD, na.rm = TRUE),
      total_visits = sum(df$`Jumlah kunjungan`, na.rm = TRUE),
      top_vol      = by_country %>% slice_max(Visits, n = 1, with_ties = FALSE),
      top_spend    = by_country %>% slice_max(AvgSpend, n = 1, with_ties = FALSE),
      top_halal    = by_country %>% slice_max(Halal, n = 1, with_ties = FALSE),
      top_repeat   = by_country %>% slice_max(Repeat, n = 1, with_ties = FALSE),
      qris_share   = qris_share,
      digital_book = round(mean(df$Pola_Pemesanan_Dominan %in% c("OTA (Online Travel Agent)", "Pemesanan Langsung (Direct)")) * 100, 1),
      peak_lift    = peak_lift,
      avg_lead     = round(mean(df$Lead_Time_Pemesanan_Hari, na.rm = TRUE), 0),
      reg_hub      = if (length(reg_hub) > 0) paste(reg_hub, collapse = " & ") else "Surabaya & Medan",
      top_cat      = if (length(top_cat) > 0) paste(top_cat, collapse = " & ") else "Akomodasi & Belanja",
      airbnb_share = round(mean(df$Tipe_Akomodasi_Dominan == "Apartemen / Airbnb") * 100, 1)
    )
  })
  
  output$insight_hero_banner <- renderUI({
    ins <- insights_payload(); t <- tr()
    if (is.null(ins)) return(tags$div(class = "alert alert-warning rounded-4", t$no_data))
    is_en <- lang() == "EN"
    tags$div(
      class = "insight-hero",
      tags$div(
        class = "d-flex flex-wrap align-items-center justify-content-between gap-3",
        tags$div(
          style = "max-width: 760px;",
          tags$div(style = "font-size: 0.74rem; font-weight: 700; letter-spacing: 0.1em; text-transform: uppercase; opacity: 0.9;",
                   if (lang() == "ID") "INTELLIGENCE ENGINE • PELUANG BISNIS PARIWISATA" else "INTELLIGENCE ENGINE • TOURISM BUSINESS OPPORTUNITIES"),
          tags$h3(t$ins_header),
          tags$p(style = "opacity: 0.92; font-size: 0.9rem; margin-bottom: 0.8rem;", t$ins_sub),
          tags$div(
            class = "d-flex flex-wrap gap-2", style = "font-family: 'JetBrains Mono', monospace; font-size: 0.81rem;",
            tags$span(style = "background: rgba(245,238,221,0.22); padding: 6px 14px; border-radius: 999px; border: 1px solid rgba(245,238,221,0.3);", paste0("TAM: $", fmt_compact(ins$total_market))),
            tags$span(style = "background: rgba(245,238,221,0.22); padding: 6px 14px; border-radius: 999px; border: 1px solid rgba(245,238,221,0.3);", paste0(if (lang() == "ID") "Volume Utama: " else "Top Volume: ", clean_country_name(ins$top_vol$`Negara Tujuan`, is_en))),
            tags$span(style = "background: rgba(245,238,221,0.22); padding: 6px 14px; border-radius: 999px; border: 1px solid rgba(245,238,221,0.3);", paste0(if (lang() == "ID") "Spend Tertinggi: " else "Highest Spend: ", clean_country_name(ins$top_spend$`Negara Tujuan`, is_en), " ($", round(ins$top_spend$AvgSpend), ")"))
          )
        ),
        downloadButton("download_insight_md", label = t$ins_dl_btn, class = "btn btn-sm fw-bold", style = "background: #F5EEDD; color: #16587B; border: none; border-radius: 10px; padding: 0.55rem 1.1rem; box-shadow: 0 2px 8px rgba(0,0,0,0.1);")
      )
    )
  })
  
  output$insight_cards_grid <- renderUI({
    ins <- insights_payload()
    if (is.null(ins)) return(NULL)
    is_id <- lang() == "ID"
    is_en <- !is_id
    
    top_halal_name <- clean_country_name(ins$top_halal$`Negara Tujuan`, is_en)
    top_spend_name <- clean_country_name(ins$top_spend$`Negara Tujuan`, is_en)
    top_repeat_name <- clean_country_name(ins$top_repeat$`Negara Tujuan`, is_en)
    
    cards_data <- list(
      list(
        pill_cls = "pill-high", pill_txt = if (is_id) "PRIORITAS TINGGI • HALAL TOURISM" else "HIGH IMPACT • HALAL TOURISM", icon = "patch-check-fill",
        title = if (is_id) "Ekosistem Wisata Ramah Muslim & Kuliner Halal" else "Muslim-Friendly Tourism & Halal Culinary Ecosystem",
        metric = paste0(top_halal_name, ": ", round(ins$top_halal$Halal, 1), "% ", if (is_id) "preferensi layanan halal" else "halal service preference"),
        body = if (is_id) paste0("Permintaan layanan halal sangat tinggi, dipimpin oleh ", top_halal_name, " (", round(ins$top_halal$Halal, 1), "%), sementara pasar Thailand & Singapura menunjukkan tren kenaikan konsisten.") else paste0("Demand for halal services remains structurally strong, led by ", top_halal_name, " (", round(ins$top_halal$Halal, 1), "%), with rising adoption across Singapore and Thailand."),
        action = if (is_id) "Aksi Bisnis: Kembangkan paket tur 'Halal-Guaranteed', direktori restoran halal terkurasi di Bangkok/Singapura, dan kemitraan hotel dengan fasilitas ibadah." else "Business Action: Launch 'Halal-Guaranteed' curated packages, verified halal dining passes in Bangkok/Singapore, and Muslim-friendly hotel partnerships."
      ),
      list(
        pill_cls = "pill-growth", pill_txt = if (is_id) "PERTUMBUHAN CEPAT • FINTECH" else "FAST GROWTH • FINTECH", icon = "qr-code-scan",
        title = if (is_id) "Integrasi Pembayaran QRIS Cross-Border & Cashback" else "QRIS Cross-Border Payments & Merchant Loyalty",
        metric = paste0(ins$qris_share, "% ", if (is_id) "dominasi E-Wallet/QRIS (≥2023)" else "E-Wallet/QRIS dominance (≥2023)"),
        body = if (is_id) paste0("Transaksi non-tunai lintas negara meningkat tajam pasca-2022, menggantikan uang tunai. Kategori belanja terbesar terkonsentrasi pada ", ins$top_cat, ".") else paste0("Cross-border cashless transactions surged post-2022, displacing cash. Top wallet categories concentrate in ", ins$top_cat, "."),
        action = if (is_id) "Aksi Bisnis: Kolaborasi dengan bank/e-wallet Indonesia untuk promo cashback QRIS di merchant ritel, F&B, dan klinik kesehatan di Singapura, Malaysia, dan Thailand." else "Business Action: Partner with Indonesian e-wallets/banks to offer cross-border QRIS cashback across retail, F&B, and healthcare merchants in Singapore, Malaysia, and Thailand."
      ),
      list(
        pill_cls = "pill-quick", pill_txt = if (is_id) "QUICK WIN • DIGITAL MARKETING" else "QUICK WIN • DIGITAL MARKETING", icon = "megaphone-fill",
        title = if (is_id) "Strategi Kampanye Berbasis Lead Time & Peak Season" else "Lead-Time Timed Campaigns & Dynamic Pricing",
        metric = paste0("Digital Booking: ", ins$digital_book, "% | Avg Lead Time: H-", ins$avg_lead, if (!is.na(ins$peak_lift)) paste0(" | Peak Lift: +", ins$peak_lift, "%") else ""),
        body = if (is_id) paste0("Mayoritas wisatawan memesan secara digital (", ins$digital_book, "% OTA & Direct) rata-rata ", ins$avg_lead, " hari sebelum keberangkatan, dengan lonjakan tajam saat liburan sekolah (Juni–Juli) dan akhir tahun.") else paste0("Most travelers book digitally (", ins$digital_book, "% OTA & Direct) an average of ", ins$avg_lead, " days ahead, with sharp demand surges during mid-year and year-end peaks."),
        action = if (is_id) paste0("Aksi Bisnis: Luncurkan promo early-bird minimal H-", ins$avg_lead + 10, " via OTA/media sosial dan terapkan bundling 'Low-Season Escape' di Feb/Sep/Nov.") else paste0("Business Action: Trigger early-bird digital campaigns at least ", ins$avg_lead + 10, " days prior via OTAs and bundle value-added stays during Low Season.")
      ),
      list(
        pill_cls = "pill-strategy", pill_txt = if (is_id) "STRATEGIS • DIFERENSIASI PRODUK" else "STRATEGIC • PRODUCT POSITIONING", icon = "gem",
        title = if (is_id) "Diferensiasi Segmen: Medis (MY), Premium (SG), Leisure (TH)" else "Niche Positioning: Medical (MY), Premium (SG), Leisure (TH)",
        metric = paste0(top_spend_name, ": $", round(ins$top_spend$AvgSpend), "/pax | ALOS: ", round(ins$top_spend$ALOS, 1), " ", tr()$days_unit),
        body = if (is_id) "Setiap negara memiliki DNA permintaan berbeda: Singapura unggul di spend per kapita & MICE singkat, Malaysia kuat di wisata medis & VFR, sementara Thailand unggul di lama tinggal & wisata belanja/rekreasi Gen Z." else "Each market carries distinct demand DNA: Singapore leads in per-capita spend & short-haul MICE, Malaysia excels in medical tourism & VFR, while Thailand leads in stay duration & Gen Z leisure.",
        action = if (is_id) "Aksi Bisnis: Bangun layanan concierge wisata medis (Penang/KL), paket VIP konser/MICE 3H2M (Singapura), serta tur kuliner & thrift-shopping Gen Z (Bangkok)." else "Business Action: Build medical concierge services (Penang/KL), 3D2N concert/MICE VIP packages (Singapore), and Gen Z culinary/shopping tours (Bangkok)."
      ),
      list(
        pill_cls = "pill-growth", pill_txt = if (is_id) "RETENSI • LOYALTY & HOSPITALITY" else "RETENTION • LOYALTY & HOSPITALITY", icon = "arrow-repeat",
        title = if (is_id) "Monetisasi Repeat Visitor & Akomodasi Keluarga/Airbnb" else "Monetizing Repeat Visitors & Group Apartments",
        metric = paste0("Repeat Top: ", top_repeat_name, " (", round(ins$top_repeat$Repeat, 1), "%) | Airbnb Share: ", ins$airbnb_share, "%"),
        body = if (is_id) paste0("Tingkat kunjungan berulang mencapai ", round(ins$top_repeat$Repeat, 1), "% di ", top_repeat_name, ". Di sisi akomodasi, preferensi Apartemen/Airbnb terus tumbuh untuk rombongan keluarga & grup teman.") else paste0("Repeat visitation reaches ", round(ins$top_repeat$Repeat, 1), "% in ", top_repeat_name, ". Meanwhile, Apartment/Airbnb stays are gaining traction among Indonesian families and friend groups."),
        action = if (is_id) "Aksi Bisnis: Tawarkan program membership lintas perjalanan (poin tiket + hotel) dan kurasi properti serviced apartment ramah keluarga berkapasitas 4–8 orang." else "Business Action: Launch multi-trip loyalty memberships (flight + stay points) and curate family-ready serviced apartments for 4–8 guests."
      ),
      list(
        pill_cls = "pill-quick", pill_txt = if (is_id) "EKSPANSI PASAR • REGIONAL HUB" else "MARKET EXPANSION • REGIONAL HUBS", icon = "geo-alt-fill",
        title = if (is_id) "Ekspansi Penjualan ke Hub Keberangkatan Non-Jabodetabek" else "Sales Expansion Beyond Jabodetabek Departure Hubs",
        metric = paste0(if (is_id) "Hub Regional Teratas: " else "Top Regional Hubs: ", ins$reg_hub),
        body = if (is_id) paste0("Selain Jabodetabek, koridor keberangkatan kuat muncul dari ", ins$reg_hub, " yang ditopang rute penerbangan langsung (direct flight) serta akses kapal ferry lintas batas.") else paste0("Beyond Greater Jakarta, high-potential corridors emerge from ", ins$reg_hub, ", supported by direct regional flights and cross-border ferry connectivity."),
        action = if (is_id) "Aksi Bisnis: Buka paket keberangkatan langsung dari Medan/Surabaya/Batam (termasuk paket ferry + hotel akhir pekan) dengan iklan geo-targeted lokal." else "Business Action: Offer direct departure bundles from Medan/Surabaya/Batam (including weekend ferry + hotel deals) backed by localized geo-targeted ads."
      )
    )
    
    make_card <- function(item) {
      tags$div(
        class = "insight-card",
        tags$div(
          class = "insight-card-top",
          tags$div(
            class = "insight-card-header",
            tags$span(class = paste("priority-pill", item$pill_cls), item$pill_txt),
            tags$span(class = "insight-card-icon", bs_icon(item$icon))
          ),
          tags$h5(class = "insight-card-title", item$title),
          tags$div(class = "insight-metric-box", item$metric),
          tags$p(class = "insight-card-body", item$body)
        ),
        tags$div(class = "action-box", tags$strong(item$action))
      )
    }
    
    do.call(layout_column_wrap, c(list(width = 1/3, heights_equal = "row", gap = "1.1rem"), lapply(cards_data, make_card)))
  })
  
  output$download_insight_md <- downloadHandler(
    filename = function() paste0("business_insight_report_", Sys.Date(), ".md"),
    content = function(file) {
      ins <- insights_payload()
      req(!is.null(ins))
      lines <- c(
        "# Laporan Ringkas Insight & Peluang Bisnis Pariwisata Outbound Indonesia (SG, MY, TH)",
        paste0("Tanggal Generate: ", Sys.Date()), "",
        "## Ringkasan Pasar (Sesuai Filter Aktif)",
        paste0("- **Total Kunjungan:** ", comma(ins$total_visits)),
        paste0("- **Estimasi Total Pasar (TAM):** $", comma(round(ins$total_market))),
        paste0("- **Negara Volume Terbesar:** ", clean_country_name(ins$top_vol$`Negara Tujuan`), " (", comma(ins$top_vol$Visits), " kunjungan)"),
        paste0("- **Pengeluaran Per Orang Tertinggi:** ", clean_country_name(ins$top_spend$`Negara Tujuan`), " ($", round(ins$top_spend$AvgSpend, 2), "/pax)"), "",
        "## Peluang Bisnis Utama",
        paste0("1. **Wisata Ramah Muslim (Halal):** Permintaan tertinggi di ", clean_country_name(ins$top_halal$`Negara Tujuan`), " (", round(ins$top_halal$Halal, 1), "%)."),
        paste0("2. **Fintech & QRIS Cross-Border:** Adopsi E-Wallet/QRIS mencapai ", ins$qris_share, "% pada periode terbaru; fokus promo pada kategori ", ins$top_cat, "."),
        paste0("3. **Digital Booking & Campaign Timing:** ", ins$digital_book, "% pemesanan via OTA/Direct dengan rata-rata lead time H-", ins$avg_lead, "."),
        paste0("4. **Loyalty & Serviced Apartment:** Repeat visitor mencapai ", round(ins$top_repeat$Repeat, 1), "% di ", clean_country_name(ins$top_repeat$`Negara Tujuan`), " dengan porsi Airbnb/Apartemen ", ins$airbnb_share, "%."),
        paste0("5. **Ekspansi Regional Hub:** Garap pasar non-Jabodetabek khususnya dari ", ins$reg_hub, ".")
      )
      writeLines(lines, file)
    }
  )
}

# 8. Run Application -----------------------------------------------------------
shinyApp(ui = ui, server = server)
