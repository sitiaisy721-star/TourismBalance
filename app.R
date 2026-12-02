# =====================================================================
# Dashboard Keseimbangan Wisata: Over Tourism dan Undertourism
# Kelompok 6 - Pemrograman for Data Science
# Edisi Global Multi-Bahasa & UI/UX Modern Terpadu
# =====================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(plotly)
library(DT)

# ---------------------------------------------------------------------
# 1. SUMBER DATA & KONEKSI SUPABASE
# ---------------------------------------------------------------------
if (!nzchar(Sys.getenv("SUPA_HOST"))) {
  if (file.exists(".Renviron")) {
    readRenviron(".Renviron")
  } else {
    Sys.setenv(
      SUPA_HOST = "aws-1-ap-northeast-2.pooler.supabase.com",
      SUPA_PORT = "5432",
      SUPA_DB = "postgres",
      SUPA_USER = "postgres.gbgmiusbqhgmfmphquws",
      SUPA_PASS = "Kelompok6gacorcuyy"
    )
  }
}

muat_data <- function() {
  d <- NULL
  if (nzchar(Sys.getenv("SUPA_HOST"))) {
    d <- tryCatch({
      con <- DBI::dbConnect(
        RPostgres::Postgres(),
        host = Sys.getenv("SUPA_HOST"), port = as.integer(Sys.getenv("SUPA_PORT", "5432")),
        dbname = Sys.getenv("SUPA_DB", "postgres"),
        user = Sys.getenv("SUPA_USER"), password = Sys.getenv("SUPA_PASS")
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      DBI::dbGetQuery(con, "SELECT * FROM tourism")
    }, error = function(e) {
      warning("Koneksi Supabase gagal, beralih ke data lokal: ", e$message)
      NULL
    })
  }
  
  if (is.null(d) || nrow(d) == 0) {
    if (file.exists("data_tourism.csv")) {
      d <- read.csv("data_tourism.csv", stringsAsFactors = FALSE)
    } else {
      stop("Data tidak ditemukan di database maupun file data_tourism.csv")
    }
  }
  
  d$tahun <- as.integer(d$tahun)
  num <- c("kedatangan_turis","pendapatan_wisata","populasi","luas_wilayah",
           "pdb_per_kapita","emisi_co2","rasio_turis_penduduk","kepadatan_turis_km2",
           "pertumbuhan_turis","jumlah_situs_unesco","indeks_daya_saing_wisata",
           "jumlah_penerbangan")
  for (k in intersect(num, names(d))) d[[k]] <- suppressWarnings(as.numeric(d[[k]]))
  
  if (!"rasio_turis_penduduk" %in% names(d) || all(is.na(d$rasio_turis_penduduk)))
    d$rasio_turis_penduduk <- d$kedatangan_turis / d$populasi
  if (!"kepadatan_turis_km2" %in% names(d) || all(is.na(d$kepadatan_turis_km2)))
    d$kepadatan_turis_km2 <- d$kedatangan_turis / d$luas_wilayah
  
  d$negara <- sub(" (cadangan)", "", d$negara, fixed = TRUE)
  d
}

hitung_kelompok <- function(d) {
  r75 <- quantile(d$rasio_turis_penduduk, 0.75, na.rm = TRUE)
  k75 <- quantile(d$kepadatan_turis_km2, 0.75, na.rm = TRUE)
  r25 <- quantile(d$rasio_turis_penduduk, 0.25, na.rm = TRUE)
  u50 <- median(d$jumlah_situs_unesco, na.rm = TRUE)
  d %>% mutate(kelompok = case_when(
    is.na(rasio_turis_penduduk) | is.na(kepadatan_turis_km2) ~ NA_character_,
    rasio_turis_penduduk >= r75 & kepadatan_turis_km2 >= k75 ~ "Over tourism",
    rasio_turis_penduduk <= r25 & jumlah_situs_unesco >= u50 ~ "Undertourism",
    TRUE ~ "Seimbang"))
}

warna_kategori <- c(
  "Over tourism" = "#f43f5e",
  "Seimbang"     = "#f59e0b",
  "Undertourism" = "#0d9488"
)

rekomendasi_styling <- list(
  "Over tourism" = list(
    icon = "fire",
    warna_teks = "#be123c",
    warna_bg = "#fff1f2",
    warna_border = "#f43f5e",
    badge_bg = "#ffe4e6",
    badge_color = "#be123c"
  ),
  "Undertourism" = list(
    icon = "compass",
    warna_teks = "#0f766e",
    warna_bg = "#f0fdfa",
    warna_border = "#0d9488",
    badge_bg = "#ccfbf1",
    badge_color = "#134e4a"
  ),
  "Seimbang" = list(
    icon = "check-circle",
    warna_teks = "#92400e",
    warna_bg = "#fffbeb",
    warna_border = "#f59e0b",
    badge_bg = "#fef3c7",
    badge_color = "#78350f"
  )
)

fmt <- function(x) format(round(x, 2), big.mark = ".", decimal.mark = ",")

# ---------------------------------------------------------------------
# 2. KAMUS TERJEMAHAN MULTI-BAHASA (16 BAHASA DUNIA)
# ---------------------------------------------------------------------
i18n <- list(
  "id" = list(
    "menu_ringkasan" = "Peta Masalah",
    "menu_tren" = "Tren Multitahun",
    "menu_kelompok" = "Kelompok & Strategi",
    "menu_regresi" = "Analisis Statistik",
    "menu_data" = "Dataset Lengkap",
    "menu_peluang" = "Peluang Bisnis",
    "sidebar_course" = "Pemrograman for Data Science",
    "sidebar_group" = "Kelompok 6",
    "sidebar_panel" = "10 Negara Panel (2010-2019)",
    "box_ring_param" = "Parameter & Proporsi",
    "box_ring_bar" = "Peringkat Beban Wisata: Rasio Turis terhadap Populasi",
    "lbl_select_year" = "Pilih Tahun Analisis:",
    "lbl_avg_ratio_year" = "RATA-RATA RASIO TAHUN INI",
    "unit_tourists_per_capita" = "turis/jiwa",
    "desc_avg_ratio" = "Turis per penduduk di seluruh 10 negara",
    "subhead_composition" = "Komposisi Keseimbangan Wisata",
    "donut_countries_label" = "Negara",
    "bar_xaxis_title" = "Rasio Beban Wisata (Kedatangan Turis / Total Populasi Penduduk)",
    "tt_status" = "Status",
    "tt_ratio" = "Rasio Beban",
    "tt_total_tourists" = "Total Turis",
    "tt_population" = "Populasi",
    "tt_people" = "jiwa",
    "kpi_total_countries" = "Total Negara",
    "kpi_panel_data" = "Panel Data",
    "kpi_total_countries_sub" = "10 Negara Observasi",
    "kpi_over_tourism" = "Over Tourism",
    "kpi_over_sub" = "Kategori beban tinggi",
    "kpi_under_tourism" = "Undertourism",
    "kpi_under_sub" = "Potensi belum optimal",
    "kpi_top_burden" = "Beban Tertinggi",
    "kpi_top_sub" = "Turis per penduduk",
    "unit_countries" = "Negara",
    "box_tren_cfg" = "Konfigurasi Tren",
    "box_tren_chart" = "Dinamika Historis Pariwisata (2010 - 2019)",
    "lbl_trend_ind" = "Indikator Utama:",
    "ind_kedatangan" = "Kedatangan turis (jiwa)",
    "ind_rasio" = "Rasio turis per penduduk",
    "ind_kepadatan" = "Kepadatan turis (per km²)",
    "ind_pertumbuhan" = "Pertumbuhan turis (%)",
    "btn_select_all" = "Pilih Semua",
    "btn_clear_all" = "Hapus Semua",
    "lbl_select_countries" = "Pilihan Negara:",
    "trend_xaxis_title" = "Tahun",
    "empty_trend_title" = "Tidak Ada Negara Terpilih",
    "empty_trend_desc" = "Silakan pilih minimal satu negara pada daftar pilihan di sebelah kiri untuk melihat visualisasi tren.",
    "box_kel_filter" = "Klasifikasi Destinasi",
    "box_kel_table" = "Matriks Keseimbangan Destinasi",
    "box_kel_recom" = "Rekomendasi Kebijakan dan Arahan Strategis",
    "quadrant_title" = "Ambang Batas Kuadran:",
    "quadrant_over_desc" = "Rasio turis & kepadatan ≥ Q3 (persentil 75%).",
    "quadrant_under_desc" = "Rasio turis ≤ Q1 (persentil 25%) dan situs UNESCO ≥ Median.",
    "quadrant_bal_desc" = "Destinasi di luar ambang batas ekstrem.",
    "col_country" = "Negara",
    "col_ratio" = "Rasio Turis/Jiwa",
    "col_density" = "Kepadatan/km²",
    "col_unesco" = "Situs UNESCO",
    "col_wef" = "Indeks WEF",
    "col_category" = "Kelompok",
    "cat_over" = "Over tourism",
    "cat_balanced" = "Seimbang",
    "cat_under" = "Undertourism",
    "recom_over_desc" = "Tekanan wisatawan melebihi daya dukung infrastruktur dan ekosistem lokal.",
    "recom_over_p1" = "Kendalikan arus masuk melalui sistem reservasi kunjungan wajib dan kuota harian.",
    "recom_over_p2" = "Terapkan retribusi / pajak keberlanjutan wisata (tourist eco-tax) secara terukur.",
    "recom_over_p3" = "Diversifikasi rute dan alihkan kunjungan ke destinasi penyangga di sekitarnya.",
    "recom_under_desc" = "Memiliki modalitas daya tarik budaya/UNESCO tinggi namun belum optimal menyerap wisatawan.",
    "recom_under_p1" = "Perkuat diplomasi pariwisata internasional dan narasi promosi berbasis warisan budaya.",
    "recom_under_p2" = "Tingkatkan konektivitas rute penerbangan langsung dan akses transportasi antarwilayah.",
    "recom_under_p3" = "Revitalisasi fasilitas amenitas dan standar pelayanan pariwisata lokal.",
    "recom_bal_desc" = "Proporsi kunjungan wisatawan berada pada koridor daya tampung yang proporsional.",
    "recom_bal_p1" = "Pertahankan stabilitas dengan sistem monitoring tren kunjungan secara berkala.",
    "recom_bal_p2" = "Antisipasi risiko lonjakan musiman yang berpotensi memicu kejenuhan kawasan.",
    "recom_bal_p3" = "Fokus pada peningkatan lama tinggal (length of stay) dan pengeluaran rata-rata wisatawan.",
    "recom_identified" = "Negara Teridentifikasi:",
    "empty_recom_cat" = "Tidak ada negara dalam kategori ini untuk tahun terpilih.",
    "box_reg_spec" = "Spesifikasi Model",
    "box_reg_chart" = "Hubungan dan Garis Regresi Linier",
    "lbl_reg_x" = "Variabel Penjelas (X):",
    "reg_x_pdb" = "PDB per kapita (USD)",
    "reg_x_penerbangan" = "Jumlah penumpang penerbangan",
    "reg_x_wef" = "Indeks daya saing wisata (WEF)",
    "reg_x_unesco" = "Jumlah situs UNESCO",
    "reg_x_co2" = "Emisi CO2 (metrik ton)",
    "label_reg_log" = "Transformasi Skala Logaritmik (Log-Log Model)",
    "reg_dep_title" = "Variabel Dependen (Y):",
    "reg_dep_desc" = "Rasio Turis per Penduduk. Transformasi log digunakan untuk mengestimasi elastisitas persentase.",
    "reg_r2_title" = "Koefisien Determinasi (R²)",
    "reg_r2_strong" = "Kuat",
    "reg_r2_mod" = "Sedang",
    "reg_r2_weak" = "Rendah",
    "reg_sig_title" = "Signifikansi Statistik",
    "reg_sig_yes" = "Signifikan (p < 0.05)",
    "reg_sig_no" = "Tidak Signifikan (p ≥ 0.05)",
    "reg_slope_title" = "Arah Pengaruh (Slope)",
    "reg_slope_pos" = "Positif (+)",
    "reg_slope_neg" = "Negatif (-)",
    "reg_ci_label" = "95% Interval Keyakinan",
    "reg_line_label" = "Garis Regresi Linier",
    "reg_summary_toggle" = "Tampilkan Ringkasan Statistik R Lengkap (Summary LM)",
    "box_data" = "Dataset Wisata dan Indikator Pembangunan",
    "data_subtitle" = "Data panel 10 negara selama 10 tahun (2010 - 2019).",
    "btn_download_csv" = "Unduh CSV",
    "dt_search" = "Cari:",
    "dt_length" = "Tampilkan _MENU_ entri",
    "dt_info" = "Menampilkan _START_ sampai _END_ dari _TOTAL_ data",
    "dt_prev" = "Sebelumnya",
    "dt_next" = "Selanjutnya",
    "dt_empty" = "Tidak ada data yang tersedia",
    "menu_bisnis"    = "Peluang & Strategi Bisnis",
    "box_bis_filter" = "Filter Analisis",
    "box_bis_content"= "Analisis Peluang & Strategi per Kategori",
    "bis_dest_label" = "Destinasi Terkait:",
    "bis_no_dest"    = "Tidak ada destinasi dalam kategori ini.",
    "bis_title_peluang"= "Peluang Bisnis",
    "bis_title_strategi"= "Strategi Eksekusi",
    "bis_over_intro" = "Tekanan wisata tinggi membuka celah bisnis premium dan manajemen arus.",
    "bis_over_p1"    = "Jasa manajemen kunjungan: sistem reservasi, kuota, & antrian digital.",
    "bis_over_p2"    = "Produk wisata alternatif: paket off-peak & destinasi penyangga terdekat.",
    "bis_over_p3"    = "Layanan premium kapasitas terbatas: private tour, eco-lodge eksklusif.",
    "bis_over_s1"    = "Bangun platform digital reservasi terintegrasi dengan pemda setempat.",
    "bis_over_s2"    = "Kembangkan paket bundling destinasi sekunder untuk defleksi arus.",
    "bis_over_s3"    = "Tawarkan eco-tax consulting kepada operator wisata lokal.",
    "bis_under_intro"= "Potensi warisan budaya tinggi namun serapan wisatawan masih rendah.",
    "bis_under_p1"   = "Paket wisata heritage & budaya autentik yang belum terjamah.",
    "bis_under_p2"   = "Investasi infrastruktur hospitality: hotel butik, restoran lokal berkelas.",
    "bis_under_p3"   = "Peluang branding destinasi baru melalui konten digital & influencer travel.",
    "bis_under_s1"   = "Produksi konten storytelling berbasis UNESCO & keunikan lokal.",
    "bis_under_s2"   = "Jalin kemitraan dengan maskapai untuk rute langsung baru.",
    "bis_under_s3"   = "Buat program insentif bagi operator wisata yang membuka paket baru.",
    "bis_bal_intro"  = "Daya tampung proporsional menciptakan ruang tumbuh berkelanjutan.",
    "bis_bal_p1"     = "Peningkatan yield per wisatawan: paket premium & upselling aktivitas.",
    "bis_bal_p2"     = "Diversifikasi produk wisata: kuliner, wellness, petualangan ringan.",
    "bis_bal_p3"     = "Platform loyalitas wisatawan untuk mendorong kunjungan ulang.",
    "bis_bal_s1"     = "Kembangkan sistem monitoring real-time untuk antisipasi lonjakan.",
    "bis_bal_s2"     = "Fokus pada perpanjangan lama tinggal (length of stay) & spend per trip.",
    "bis_bal_s3"     = "Perkuat ekosistem UMKM lokal sebagai pendukung ekonomi wisata."
  ),
  "en" = list(
    "menu_ringkasan" = "Summary & Burden",
    "menu_tren" = "Multi-Year Trends",
    "menu_kelompok" = "Groups & Strategies",
    "menu_regresi" = "Regression Model",
    "menu_data" = "Complete Dataset",
    "menu_peluang" = "Opportunities & Strategy",
    "sidebar_course" = "Programming & Data Science",
    "sidebar_group" = "Group 6",
    "sidebar_panel" = "10 Panel Countries (2010-2019)",
    "box_ring_param" = "Parameters & Proportions",
    "box_ring_bar" = "Tourism Burden Ranking: Tourists per Resident",
    "lbl_select_year" = "Select Analysis Year:",
    "lbl_avg_ratio_year" = "AVERAGE RATIO THIS YEAR",
    "unit_tourists_per_capita" = "tourists/person",
    "desc_avg_ratio" = "Tourists per resident across all 10 countries",
    "subhead_composition" = "Tourism Balance Composition",
    "donut_countries_label" = "Countries",
    "bar_xaxis_title" = "Tourism Burden Ratio (Tourist Arrivals / Total Resident Population)",
    "tt_status" = "Status",
    "tt_ratio" = "Burden Ratio",
    "tt_total_tourists" = "Total Tourists",
    "tt_population" = "Population",
    "tt_people" = "people",
    "kpi_total_countries" = "Total Countries",
    "kpi_panel_data" = "Panel Data",
    "kpi_total_countries_sub" = "10 Observation Countries",
    "kpi_over_tourism" = "Over-tourism",
    "kpi_over_sub" = "High burden category",
    "kpi_under_tourism" = "Under-tourism",
    "kpi_under_sub" = "Untapped potential",
    "kpi_top_burden" = "Highest Burden",
    "kpi_top_sub" = "Tourists per resident",
    "unit_countries" = "Countries",
    "box_tren_cfg" = "Trend Configuration",
    "box_tren_chart" = "Historical Tourism Dynamics (2010 - 2019)",
    "lbl_trend_ind" = "Key Indicator:",
    "ind_kedatangan" = "Tourist arrivals (persons)",
    "ind_rasio" = "Tourists per resident ratio",
    "ind_kepadatan" = "Tourist density (per km²)",
    "ind_pertumbuhan" = "Tourist arrival growth (%)",
    "btn_select_all" = "Select All",
    "btn_clear_all" = "Clear All",
    "lbl_select_countries" = "Select Countries:",
    "trend_xaxis_title" = "Year",
    "empty_trend_title" = "No Countries Selected",
    "empty_trend_desc" = "Please select at least one country from the list on the left to display historical trends.",
    "box_kel_filter" = "Destination Classification",
    "box_kel_table" = "Destination Balance Matrix",
    "box_kel_recom" = "Policy Recommendations & Strategic Guidance",
    "quadrant_title" = "Quadrant Thresholds:",
    "quadrant_over_desc" = "Tourist ratio & density ≥ Q3 (75th percentile).",
    "quadrant_under_desc" = "Tourist ratio ≤ Q1 (25th percentile) and UNESCO sites ≥ Median.",
    "quadrant_bal_desc" = "Destinations outside extreme thresholds.",
    "col_country" = "Country",
    "col_ratio" = "Tourist/Resident Ratio",
    "col_density" = "Density/km²",
    "col_unesco" = "UNESCO Sites",
    "col_wef" = "WEF Index",
    "col_category" = "Category",
    "cat_over" = "Over-tourism",
    "cat_balanced" = "Balanced",
    "cat_under" = "Under-tourism",
    "recom_over_desc" = "Tourist pressure exceeds local infrastructure and ecosystem carrying capacity.",
    "recom_over_p1" = "Manage inbound flows with mandatory timed reservation systems and daily visitation caps.",
    "recom_over_p2" = "Implement structured tourism eco-taxes and sustainability levies.",
    "recom_over_p3" = "Diversify tourist itineraries and redirect visits towards peripheral buffer destinations.",
    "recom_under_desc" = "High cultural and UNESCO heritage endowment but suboptimal visitor absorption.",
    "recom_under_p1" = "Strengthen international tourism branding anchored in distinctive cultural heritage narratives.",
    "recom_under_p2" = "Expand direct flight connectivity and inter-regional transport infrastructure.",
    "recom_under_p3" = "Upgrade visitor amenities and hospitality service excellence standards.",
    "recom_bal_desc" = "Visitor volume remains within sustainable environmental and social limits.",
    "recom_bal_p1" = "Maintain equilibrium through continuous real-time visitor trend monitoring.",
    "recom_bal_p2" = "Anticipate seasonal overcrowding risks to safeguard destination livability.",
    "recom_bal_p3" = "Focus on extending average length of stay and maximizing visitor yield over raw volume.",
    "recom_identified" = "Identified Countries:",
    "empty_recom_cat" = "No countries in this category for the selected year.",
    "box_reg_spec" = "Model Specification",
    "box_reg_chart" = "Relationship & Linear Regression Fit",
    "lbl_reg_x" = "Explanatory Variable (X):",
    "reg_x_pdb" = "GDP per capita (USD)",
    "reg_x_penerbangan" = "Air passenger volume",
    "reg_x_wef" = "Tourism Competitiveness Index (WEF)",
    "reg_x_unesco" = "UNESCO World Heritage sites",
    "reg_x_co2" = "CO2 emissions (metric tons)",
    "label_reg_log" = "Logarithmic Scale Transformation (Log-Log Model)",
    "reg_dep_title" = "Dependent Variable (Y):",
    "reg_dep_desc" = "Tourists per resident ratio. Log transformation estimates percentage elasticity.",
    "reg_r2_title" = "Coefficient of Determination (R²)",
    "reg_r2_strong" = "Strong",
    "reg_r2_mod" = "Moderate",
    "reg_r2_weak" = "Weak",
    "reg_sig_title" = "Statistical Significance",
    "reg_sig_yes" = "Significant (p < 0.05)",
    "reg_sig_no" = "Not Significant (p ≥ 0.05)",
    "reg_slope_title" = "Effect Direction (Slope)",
    "reg_slope_pos" = "Positive (+)",
    "reg_slope_neg" = "Negative (-)",
    "reg_ci_label" = "95% Confidence Interval",
    "reg_line_label" = "Linear Regression Line",
    "reg_summary_toggle" = "Display Full R Model Statistics Summary (LM Output)",
    "box_data" = "Tourism & Development Indicators Dataset",
    "data_subtitle" = "Panel dataset of 10 countries across 10 years (2010 - 2019).",
    "btn_download_csv" = "Download CSV",
    "dt_search" = "Search:",
    "dt_length" = "Show _MENU_ entries",
    "dt_info" = "Showing _START_ to _END_ of _TOTAL_ entries",
    "dt_prev" = "Previous",
    "dt_next" = "Next",
    "dt_empty" = "No data available in table",
    "menu_bisnis"    = "Business Opportunities & Strategy",
    "box_bis_filter" = "Analysis Filter",
    "box_bis_content"= "Opportunity & Strategy Analysis by Category",
    "bis_dest_label" = "Related Destinations:",
    "bis_no_dest"    = "No destinations in this category.",
    "bis_title_peluang"= "Business Opportunities",
    "bis_title_strategi"= "Execution Strategy",
    "bis_over_intro" = "High tourism pressure creates premium business and flow management opportunities.",
    "bis_over_p1"    = "Visit management services: digital reservation systems, quotas & queues.",
    "bis_over_p2"    = "Alternative tourism products: off-peak packages & nearby buffer destinations.",
    "bis_over_p3"    = "Limited-capacity premium services: private tours, exclusive eco-lodges.",
    "bis_over_s1"    = "Build an integrated digital reservation platform with local government.",
    "bis_over_s2"    = "Develop bundled secondary destination packages to deflect visitor flows.",
    "bis_over_s3"    = "Offer eco-tax consulting services to local tour operators.",
    "bis_under_intro"= "High cultural heritage potential yet tourism absorption remains low.",
    "bis_under_p1"   = "Authentic heritage & cultural tourism packages in undiscovered destinations.",
    "bis_under_p2"   = "Hospitality infrastructure investment: boutique hotels, upscale local restaurants.",
    "bis_under_p3"   = "New destination branding via digital content & travel influencers.",
    "bis_under_s1"   = "Produce UNESCO & local uniqueness-based storytelling content.",
    "bis_under_s2"   = "Partner with airlines to establish new direct routes.",
    "bis_under_s3"   = "Create incentive programs for operators launching new packages.",
    "bis_bal_intro"  = "Proportional capacity creates space for sustainable growth.",
    "bis_bal_p1"     = "Per-visitor yield improvement: premium packages & activity upselling.",
    "bis_bal_p2"     = "Tourism product diversification: culinary, wellness, light adventure.",
    "bis_bal_p3"     = "Visitor loyalty platforms to encourage return visits.",
    "bis_bal_s1"     = "Develop real-time monitoring systems to anticipate demand surges.",
    "bis_bal_s2"     = "Focus on extending average length of stay & spend per trip.",
    "bis_bal_s3"     = "Strengthen local SME ecosystems as tourism economy enablers."
  ),
  "es" = list(
    "menu_ringkasan" = "Resumen y Carga",
    "menu_tren" = "Tendencias Multianuales",
    "menu_kelompok" = "Grupos y Estrategias",
    "menu_regresi" = "Modelo de Regresión",
    "menu_data" = "Conjunto de Datos",
    "menu_peluang" = "Oportunidades y Estrategia",
    "sidebar_course" = "Programación y Ciencia de Datos",
    "sidebar_group" = "Grupo 6",
    "sidebar_panel" = "Panel de 10 Países (2010-2019)",
    "box_ring_param" = "Parámetros y Proporciones",
    "box_ring_bar" = "Clasificación de Carga Turística: Turistas por Habitante",
    "lbl_select_year" = "Seleccionar Año de Análisis:",
    "lbl_avg_ratio_year" = "PROMEDIO DE RATIO ESTE AÑO",
    "unit_tourists_per_capita" = "turistas/hab.",
    "desc_avg_ratio" = "Turistas por habitante en los 10 países",
    "subhead_composition" = "Composición del Equilibrio Turístico",
    "donut_countries_label" = "Países",
    "bar_xaxis_title" = "Ratio de Carga Turística (Llegadas de Turistas / Población Residente)",
    "tt_status" = "Estado",
    "tt_ratio" = "Ratio de Carga",
    "tt_total_tourists" = "Total de Turistas",
    "tt_population" = "Población",
    "tt_people" = "personas",
    "kpi_total_countries" = "Total de Países",
    "kpi_panel_data" = "Datos de Panel",
    "kpi_total_countries_sub" = "10 Países Observados",
    "kpi_over_tourism" = "Sobreturismo",
    "kpi_over_sub" = "Categoría de alta presión",
    "kpi_under_tourism" = "Subturismo",
    "kpi_under_sub" = "Potencial no optimizado",
    "kpi_top_burden" = "Mayor Carga",
    "kpi_top_sub" = "Turistas por residente",
    "unit_countries" = "Países",
    "box_tren_cfg" = "Configuración de Tendencias",
    "box_tren_chart" = "Dinámica Histórica del Turismo (2010 - 2019)",
    "lbl_trend_ind" = "Indicador Principal:",
    "ind_kedatangan" = "Llegadas de turistas (personas)",
    "ind_rasio" = "Ratio turistas por residente",
    "ind_kepadatan" = "Densidad de turistas (por km²)",
    "ind_pertumbuhan" = "Crecimiento de turistas (%)",
    "btn_select_all" = "Seleccionar Todos",
    "btn_clear_all" = "Borrar Todos",
    "lbl_select_countries" = "Países Seleccionados:",
    "trend_xaxis_title" = "Año",
    "empty_trend_title" = "Ningún País Seleccionado",
    "empty_trend_desc" = "Seleccione al menos un país en la lista de la izquierda para ver las tendencias.",
    "box_kel_filter" = "Clasificación de Destinos",
    "box_kel_table" = "Matriz de Equilibrio de Destinos",
    "box_kel_recom" = "Recomendaciones de Políticas y Estrategias",
    "quadrant_title" = "Límites de los Cuadrantes:",
    "quadrant_over_desc" = "Ratio y densidad de turistas ≥ Q3 (percentil 75).",
    "quadrant_under_desc" = "Ratio de turistas ≤ Q1 (percentil 25) y sitios UNESCO ≥ Mediana.",
    "quadrant_bal_desc" = "Destinos fuera de los umbrales extremos.",
    "col_country" = "País",
    "col_ratio" = "Ratio Turistas/Hab.",
    "col_density" = "Densidad/km²",
    "col_unesco" = "Sitios UNESCO",
    "col_wef" = "Índice WEF",
    "col_category" = "Grupo",
    "cat_over" = "Sobreturismo",
    "cat_balanced" = "Equilibrado",
    "cat_under" = "Subturismo",
    "recom_over_desc" = "La presión turística supera la capacidad de carga de la infraestructura y el ecosistema.",
    "recom_over_p1" = "Controlar flujos mediante reservas obligatorias y cupos diarios de visitantes.",
    "recom_over_p2" = "Aplicar ecotasas turísticas e impuestos de sostenibilidad medidos.",
    "recom_over_p3" = "Diversificar rutas y redistribuir visitas hacia destinos de amortiguamiento.",
    "recom_under_desc" = "Alto patrimonio cultural/UNESCO con absorción turística aún no optimizada.",
    "recom_under_p1" = "Fortalecer la diplomacia turística y la promoción basada en el patrimonio cultural.",
    "recom_under_p2" = "Aumentar conectividad aérea directa e infraestructura de transporte regional.",
    "recom_under_p3" = "Revitalizar servicios turísticos y estándares de calidad hospitalaria.",
    "recom_bal_desc" = "La afluencia se mantiene en límites sostenibles y armónicos.",
    "recom_bal_p1" = "Mantener estabilidad con monitoreo periódico de flujos turísticos.",
    "recom_bal_p2" = "Anticipar picos estacionales para evitar saturación territorial.",
    "recom_bal_p3" = "Enfocarse en extender la estancia media y aumentar el gasto por visitante.",
    "recom_identified" = "Países Identificados:",
    "empty_recom_cat" = "No hay países en esta categoría para el año seleccionado.",
    "box_reg_spec" = "Especificación del Modelo",
    "box_reg_chart" = "Relación y Ajuste de Regresión Lineal",
    "lbl_reg_x" = "Variable Explicativa (X):",
    "reg_x_pdb" = "PIB per cápita (USD)",
    "reg_x_penerbangan" = "Pasajeros de vuelos aéreos",
    "reg_x_wef" = "Índice de Competitividad Turística (WEF)",
    "reg_x_unesco" = "Sitios de Patrimonio UNESCO",
    "reg_x_co2" = "Emisiones de CO2 (toneladas métricas)",
    "label_reg_log" = "Transformación a Escala Logarítmica (Modelo Log-Log)",
    "reg_dep_title" = "Variable Dependiente (Y):",
    "reg_dep_desc" = "Ratio de Turistas por Residente. La transformación logarítmica estima la elasticidad porcentual.",
    "reg_r2_title" = "Coeficiente de Determinación (R²)",
    "reg_r2_strong" = "Fuerte",
    "reg_r2_mod" = "Moderado",
    "reg_r2_weak" = "Bajo",
    "reg_sig_title" = "Significancia Estadística",
    "reg_sig_yes" = "Significativo (p < 0.05)",
    "reg_sig_no" = "No Significativo (p ≥ 0.05)",
    "reg_slope_title" = "Dirección del Efecto (Pendiente)",
    "reg_slope_pos" = "Positivo (+)",
    "reg_slope_neg" = "Negativo (-)",
    "reg_ci_label" = "IC del 95%",
    "reg_line_label" = "Línea de Regresión Lineal",
    "reg_summary_toggle" = "Mostrar Resumen Estadístico Completo de R (Salida LM)",
    "box_data" = "Conjunto de Datos de Turismo e Indicadores de Desarrollo",
    "data_subtitle" = "Datos de panel de 10 países durante 10 años (2010 - 2019).",
    "btn_download_csv" = "Descargar CSV",
    "dt_search" = "Buscar:",
    "dt_length" = "Mostrar _MENU_ entradas",
    "dt_info" = "Mostrando _START_ a _END_ de _TOTAL_ registros",
    "dt_prev" = "Anterior",
    "dt_next" = "Siguiente",
    "dt_empty" = "No hay datos disponibles en la tabla",
    "menu_bisnis"    = "Oportunidades & Estrategia de Negocios",
    "box_bis_filter" = "Filtro de Análisis",
    "box_bis_content"= "Análisis de Oportunidades & Estrategia por Categoría",
    "bis_dest_label" = "Destinos Relacionados:",
    "bis_no_dest"    = "No hay destinos en esta categoría.",
    "bis_title_peluang"= "Oportunidades de Negocio",
    "bis_title_strategi"= "Estrategia de Ejecución",
    "bis_over_intro" = "Alta presión turística abre oportunidades de negocio premium y gestión de flujos.",
    "bis_over_p1"    = "Servicios de gestión de visitas: sistemas de reserva digital, cuotas y colas.",
    "bis_over_p2"    = "Productos turísticos alternativos: paquetes fuera de temporada & destinos tampón.",
    "bis_over_p3"    = "Servicios premium de capacidad limitada: tours privados, eco-lodges exclusivos.",
    "bis_over_s1"    = "Construir plataforma digital de reservas integrada con el gobierno local.",
    "bis_over_s2"    = "Desarrollar paquetes de destinos secundarios para desviar flujos de visitantes.",
    "bis_over_s3"    = "Ofrecer consultoría eco-fiscal a operadores turísticos locales.",
    "bis_under_intro"= "Alto potencial de patrimonio cultural pero absorción turística aún baja.",
    "bis_under_p1"   = "Paquetes de turismo heritage & cultural auténtico en destinos sin descubrir.",
    "bis_under_p2"   = "Inversión en infraestructura hotelera: hoteles boutique, restaurantes locales.",
    "bis_under_p3"   = "Nueva marca de destino mediante contenido digital e influencers de viajes.",
    "bis_under_s1"   = "Producir contenido de storytelling basado en UNESCO & singularidad local.",
    "bis_under_s2"   = "Asociarse con aerolíneas para establecer nuevas rutas directas.",
    "bis_under_s3"   = "Crear programas de incentivos para operadores que lancen nuevos paquetes.",
    "bis_bal_intro"  = "Capacidad proporcional crea espacio para un crecimiento sostenible.",
    "bis_bal_p1"     = "Mejora del rendimiento por visitante: paquetes premium & upselling de actividades.",
    "bis_bal_p2"     = "Diversificación de productos turísticos: culinaria, bienestar, aventura ligera.",
    "bis_bal_p3"     = "Plataformas de fidelidad de visitantes para fomentar visitas repetidas.",
    "bis_bal_s1"     = "Desarrollar sistemas de monitoreo en tiempo real para anticipar picos de demanda.",
    "bis_bal_s2"     = "Enfocarse en extender la estancia media & gasto por viaje.",
    "bis_bal_s3"     = "Fortalecer ecosistemas PYME locales como facilitadores de la economía turística."
  ),
  "fr" = list(
    "menu_ringkasan" = "Aperçu & Charge",
    "menu_tren" = "Tendances Pluriannuelles",
    "menu_kelompok" = "Groupes & Stratégies",
    "menu_regresi" = "Modèle de Régression",
    "menu_data" = "Jeu de Données",
    "menu_peluang" = "Opportunités & Stratégie",
    "sidebar_course" = "Programmation & Science des Données",
    "sidebar_group" = "Groupe 6",
    "sidebar_panel" = "Panel de 10 Pays (2010-2019)",
    "box_ring_param" = "Paramètres & Proportions",
    "box_ring_bar" = "Classement de la Charge Touristique : Touristes par Habitant",
    "lbl_select_year" = "Sélectionner l'Année d'Analyse :",
    "lbl_avg_ratio_year" = "RATIO MOYEN CETTE ANNÉE",
    "unit_tourists_per_capita" = "touristes/hab.",
    "desc_avg_ratio" = "Touristes par habitant à travers les 10 pays",
    "subhead_composition" = "Composition de l'Équilibre Touristique",
    "donut_countries_label" = "Pays",
    "bar_xaxis_title" = "Ratio de Charge Touristique (Arrivées de Touristes / Population Résidente)",
    "tt_status" = "Statut",
    "tt_ratio" = "Ratio de Charge",
    "tt_total_tourists" = "Total Touristes",
    "tt_population" = "Population",
    "tt_people" = "personnes",
    "kpi_total_countries" = "Total Pays",
    "kpi_panel_data" = "Données de Panel",
    "kpi_total_countries_sub" = "10 Pays Observés",
    "kpi_over_tourism" = "Surtourisme",
    "kpi_over_sub" = "Catégorie à forte charge",
    "kpi_under_tourism" = "Sous-tourisme",
    "kpi_under_sub" = "Potentiel sous-optimal",
    "kpi_top_burden" = "Charge Maximale",
    "kpi_top_sub" = "Touristes par habitant",
    "unit_countries" = "Pays",
    "box_tren_cfg" = "Configuration des Tendances",
    "box_tren_chart" = "Dynamique Historique du Tourisme (2010 - 2019)",
    "lbl_trend_ind" = "Indicateur Principal :",
    "ind_kedatangan" = "Arrivées de touristes (personnes)",
    "ind_rasio" = "Ratio touristes par habitant",
    "ind_kepadatan" = "Densité touristique (par km²)",
    "ind_pertumbuhan" = "Croissance des touristes (%)",
    "btn_select_all" = "Tout Sélectionner",
    "btn_clear_all" = "Tout Effacer",
    "lbl_select_countries" = "Pays Sélectionnés :",
    "trend_xaxis_title" = "Année",
    "empty_trend_title" = "Aucun Pays Sélectionné",
    "empty_trend_desc" = "Veuillez sélectionner au moins un pays dans la liste à gauche pour afficher les tendances.",
    "box_kel_filter" = "Classification des Destinations",
    "box_kel_table" = "Matrice d'Équilibre des Destinations",
    "box_kel_recom" = "Recommandations Stratégiques et Politiques",
    "quadrant_title" = "Seuils des Quadrants :",
    "quadrant_over_desc" = "Ratio & densité de touristes ≥ Q3 (75e percentile).",
    "quadrant_under_desc" = "Ratio de touristes ≤ Q1 (25e percentile) et sites UNESCO ≥ Médiane.",
    "quadrant_bal_desc" = "Destinations en dehors des seuils extrêmes.",
    "col_country" = "Pays",
    "col_ratio" = "Ratio Touriste/Hab.",
    "col_density" = "Densité/km²",
    "col_unesco" = "Sites UNESCO",
    "col_wef" = "Indice WEF",
    "col_category" = "Groupe",
    "cat_over" = "Surtourisme",
    "cat_balanced" = "Équilibré",
    "cat_under" = "Sous-tourisme",
    "recom_over_desc" = "La pression touristique dépasse la capacité des infrastructures et des écosystèmes locaux.",
    "recom_over_p1" = "Réguler les flux via des réservations horodatées obligatoires et des quotas journaliers.",
    "recom_over_p2" = "Appliquer des écotaxes touristiques et redevances de durabilité ciblées.",
    "recom_over_p3" = "Diversifier les circuits et rediriger les visiteurs vers des destinations tampons.",
    "recom_under_desc" = "Richesse patrimoniale/UNESCO élevée mais sous-exploitée touristiquement.",
    "recom_under_p1" = "Renforcer l'attractivité internationale ancrée dans le récit culturel patrimonial.",
    "recom_under_p2" = "Développer les liaisons aériennes directes et la connectivité des transports régionaux.",
    "recom_under_p3" = "Rehausser le niveau des infrastructures d'accueil et des standards de service.",
    "recom_bal_desc" = "Le volume de visiteurs s'inscrit dans un corridor de capacité harmonieux.",
    "recom_bal_p1" = "Maintenir la stabilité grâce à une veille continue des flux de fréquentation.",
    "recom_bal_p2" = "Anticiper les tensions saisonnières pour préserver la qualité de vie locale.",
    "recom_bal_p3" = "Prioriser l'allongement de la durée de séjour et la valeur ajoutée par visiteur.",
    "recom_identified" = "Pays Identifiés :",
    "empty_recom_cat" = "Aucun pays dans cette catégorie pour l'année sélectionnée.",
    "box_reg_spec" = "Spécification du Modèle",
    "box_reg_chart" = "Relation et Régression Linéaire",
    "lbl_reg_x" = "Variable Explicative (X) :",
    "reg_x_pdb" = "PIB par habitant (USD)",
    "reg_x_penerbangan" = "Passagers aériens transportés",
    "reg_x_wef" = "Indice de Compétitivité Touristique (WEF)",
    "reg_x_unesco" = "Sites du Patrimoine Mondial UNESCO",
    "reg_x_co2" = "Émissions de CO2 (tonnes métriques)",
    "label_reg_log" = "Transformation Échelle Logarithmique (Modèle Log-Log)",
    "reg_dep_title" = "Variable Dépendante (Y) :",
    "reg_dep_desc" = "Ratio touristes par habitant. La transformation logarithmique permet d'estimer l'élasticité.",
    "reg_r2_title" = "Coefficient de Détermination (R²)",
    "reg_r2_strong" = "Fort",
    "reg_r2_mod" = "Modéré",
    "reg_r2_weak" = "Faible",
    "reg_sig_title" = "Signification Statistique",
    "reg_sig_yes" = "Significatif (p < 0.05)",
    "reg_sig_no" = "Non Significatif (p ≥ 0.05)",
    "reg_slope_title" = "Sens de l'Effet (Pente)",
    "reg_slope_pos" = "Positif (+)",
    "reg_slope_neg" = "Négatif (-)",
    "reg_ci_label" = "IC à 95%",
    "reg_line_label" = "Droite de Régression Linéaire",
    "reg_summary_toggle" = "Afficher le Résumé Statistique R Complet (Sortie LM)",
    "box_data" = "Jeu de Données Tourisme et Indicateurs de Développement",
    "data_subtitle" = "Données de panel de 10 pays sur 10 ans (2010 - 2019).",
    "btn_download_csv" = "Télécharger CSV",
    "dt_search" = "Rechercher :",
    "dt_length" = "Afficher _MENU_ entrées",
    "dt_info" = "Affichage de _START_ à _END_ sur _TOTAL_ entrées",
    "dt_prev" = "Précédent",
    "dt_next" = "Suivant",
    "dt_empty" = "Aucune donnée disponible",
    "menu_bisnis"    = "Opportunités & Stratégie d'Affaires",
    "box_bis_filter" = "Filtre d'Analyse",
    "box_bis_content"= "Analyse des Opportunités & Stratégies par Catégorie",
    "bis_dest_label" = "Destinations Associées:",
    "bis_no_dest"    = "Aucune destination dans cette catégorie.",
    "bis_title_peluang"= "Opportunités d'Affaires",
    "bis_title_strategi"= "Stratégie d'Exécution",
    "bis_over_intro" = "Une forte pression touristique crée des opportunités de marché premium.",
    "bis_over_p1"    = "Services de gestion des visites: réservation numérique, quotas & files.",
    "bis_over_p2"    = "Produits touristiques alternatifs: offres hors saison & destinations tampons.",
    "bis_over_p3"    = "Services premium à capacité limitée: visites privées, éco-lodges exclusifs.",
    "bis_over_s1"    = "Créer une plateforme de réservation numérique intégrée avec les autorités locales.",
    "bis_over_s2"    = "Développer des offres groupées vers des destinations secondaires.",
    "bis_over_s3"    = "Proposer des conseils en écotaxe aux opérateurs touristiques locaux.",
    "bis_under_intro"= "Fort potentiel patrimonial mais absorption touristique encore faible.",
    "bis_under_p1"   = "Forfaits tourisme patrimoine & culturel authentique dans des destinations inédites.",
    "bis_under_p2"   = "Investissement en infrastructures hôtelières: hôtels boutique, restaurants locaux.",
    "bis_under_p3"   = "Nouvelle marque de destination via le contenu numérique & influenceurs voyage.",
    "bis_under_s1"   = "Produire du contenu narratif basé sur l'UNESCO & les particularités locales.",
    "bis_under_s2"   = "Partenariat avec des compagnies aériennes pour de nouvelles routes directes.",
    "bis_under_s3"   = "Créer des programmes d'incitation pour les opérateurs lançant de nouveaux forfaits.",
    "bis_bal_intro"  = "Une capacité proportionnelle crée un espace pour une croissance durable.",
    "bis_bal_p1"     = "Amélioration du rendement par visiteur: forfaits premium & upselling d'activités.",
    "bis_bal_p2"     = "Diversification des produits touristiques: culinaire, bien-être, aventure légère.",
    "bis_bal_p3"     = "Plateformes de fidélité pour encourager les visites répétées.",
    "bis_bal_s1"     = "Développer des systèmes de surveillance en temps réel pour anticiper les pics.",
    "bis_bal_s2"     = "Se concentrer sur l'allongement de la durée de séjour & des dépenses par voyage.",
    "bis_bal_s3"     = "Renforcer les écosystèmes PME locaux comme moteurs de l'économie touristique."
  ),
  "de" = list(
    "menu_ringkasan" = "Übersicht & Belastung",
    "menu_tren" = "Mehrjährige Trends",
    "menu_kelompok" = "Gruppen & Strategien",
    "menu_regresi" = "Regressionsmodell",
    "menu_data" = "Vollständiger Datensatz",
    "menu_peluang" = "Chancen & Strategie",
    "sidebar_course" = "Programmierung & Data Science",
    "sidebar_group" = "Gruppe 6",
    "sidebar_panel" = "10 Panel-Länder (2010-2019)",
    "box_ring_param" = "Parameter & Proportionen",
    "box_ring_bar" = "Tourismusbelastung: Touristen pro Einwohner",
    "lbl_select_year" = "Analysejahr auswählen:",
    "lbl_avg_ratio_year" = "DURCHSCHNITTSQUOTE DIESES JAHR",
    "unit_tourists_per_capita" = "Touristen/Einw.",
    "desc_avg_ratio" = "Touristen pro Einwohner über alle 10 Länder",
    "subhead_composition" = "Zusammensetzung des Tourismusgleichgewichts",
    "donut_countries_label" = "Länder",
    "bar_xaxis_title" = "Tourismusbelastungsquote (Ankünfte / Einwohnerzahl)",
    "tt_status" = "Status",
    "tt_ratio" = "Belastungsquote",
    "tt_total_tourists" = "Gesamttouristen",
    "tt_population" = "Bevölkerung",
    "tt_people" = "Personen",
    "kpi_total_countries" = "Länder Gesamt",
    "kpi_panel_data" = "Paneldaten",
    "kpi_total_countries_sub" = "10 Beobachtungsländer",
    "kpi_over_tourism" = "Overtourismus",
    "kpi_over_sub" = "Hohe Belastungskategorie",
    "kpi_under_tourism" = "Untertourismus",
    "kpi_under_sub" = "Ungenutztes Potenzial",
    "kpi_top_burden" = "Höchste Belastung",
    "kpi_top_sub" = "Touristen pro Einwohner",
    "unit_countries" = "Länder",
    "box_tren_cfg" = "Trendkonfiguration",
    "box_tren_chart" = "Historische Tourismusdynamik (2010 - 2019)",
    "lbl_trend_ind" = "Hauptindikator:",
    "ind_kedatangan" = "Touristenankünfte (Personen)",
    "ind_rasio" = "Quote Touristen pro Einwohner",
    "ind_kepadatan" = "Touristendichte (pro km²)",
    "ind_pertumbuhan" = "Touristenwachstum (%)",
    "btn_select_all" = "Alle auswählen",
    "btn_clear_all" = "Alle abwählen",
    "lbl_select_countries" = "Länderauswahl:",
    "trend_xaxis_title" = "Jahr",
    "empty_trend_title" = "Kein Land ausgewählt",
    "empty_trend_desc" = "Bitte wählen Sie mindestens ein Land aus der linken Liste, um die Trenddynamik darzustellen.",
    "box_kel_filter" = "Destinationsklassifikation",
    "box_kel_table" = "Destinations-Gleichgewichtsmatrix",
    "box_kel_recom" = "Politische Empfehlungen & Strategische Leitlinien",
    "quadrant_title" = "Quadrantenschwellen:",
    "quadrant_over_desc" = "Touristenquote & -dichte ≥ Q3 (75. Perzentil).",
    "quadrant_under_desc" = "Touristenquote ≤ Q1 (25. Perzentil) und UNESCO-Stätten ≥ Median.",
    "quadrant_bal_desc" = "Destinationen außerhalb extremer Schwellenwerte.",
    "col_country" = "Land",
    "col_ratio" = "Quote Touristen/Einw.",
    "col_density" = "Dichte/km²",
    "col_unesco" = "UNESCO-Stätten",
    "col_wef" = "WEF-Index",
    "col_category" = "Gruppe",
    "cat_over" = "Overtourismus",
    "cat_balanced" = "Ausgewogen",
    "cat_under" = "Untertourismus",
    "recom_over_desc" = "Besucherdruck übersteigt die Tragfähigkeit von Infrastruktur und Ökosystemen.",
    "recom_over_p1" = "Besucherströme durch verbindliche Zeitfensterreservierungen und Tageskontingente steuern.",
    "recom_over_p2" = "Ökologische Nachhaltigkeitsabgaben (Tourismus-Ökosteuer) zielgerichtet erheben.",
    "recom_over_p3" = "Reiserouten diversifizieren und Besucher in umliegende Pufferregionen leiten.",
    "recom_under_desc" = "Hohes kulturelles UNESCO-Potenzial bei noch suboptimaler touristischer Auslastung.",
    "recom_under_p1" = "Internationale Tourismusdiplomatie und kulturbasierte Vermarktung stärken.",
    "recom_under_p2" = "Direkte Flugverbindungen und regionale Verkehrsinfrastruktur ausbauen.",
    "recom_under_p3" = "Gästeservice, Beherbergungsqualität und touristische Einrichtungen modernisieren.",
    "recom_bal_desc" = "Besucheraufkommen bewegt sich in einem nachhaltigen, harmonischen Korridor.",
    "recom_bal_p1" = "Gleichgewicht durch kontinuierliches Monitoring von Besuchertrends sichern.",
    "recom_bal_p2" = "Saisonale Überlastungsspitzen frühzeitig antizipieren.",
    "recom_bal_p3" = "Fokus auf Verlängerung der Verweildauer und Steigerung der Wertschöpfung pro Gast.",
    "recom_identified" = "Identifizierte Länder:",
    "empty_recom_cat" = "Keine Länder in dieser Kategorie für das ausgewählte Jahr.",
    "box_reg_spec" = "Modellspezifikation",
    "box_reg_chart" = "Zusammenhang & Lineare Regression",
    "lbl_reg_x" = "Erklärende Variable (X):",
    "reg_x_pdb" = "BIP pro Kopf (USD)",
    "reg_x_penerbangan" = "Fluggastaufkommen",
    "reg_x_wef" = "Tourismus-Wettbewerbsfähigkeitsindex (WEF)",
    "reg_x_unesco" = "UNESCO-Welterbestätten",
    "reg_x_co2" = "CO2-Emissionen (metrische Tonnen)",
    "label_reg_log" = "Logarithmische Skalentransformation (Log-Log-Modell)",
    "reg_dep_title" = "Abhängige Variable (Y):",
    "reg_dep_desc" = "Quote Touristen pro Einwohner. Log-Transformation schätzt die prozentuale Elastizität.",
    "reg_r2_title" = "Bestimmtheitsmaß (R²)",
    "reg_r2_strong" = "Stark",
    "reg_r2_mod" = "Mittel",
    "reg_r2_weak" = "Schwach",
    "reg_sig_title" = "Statistische Signifikanz",
    "reg_sig_yes" = "Signifikant (p < 0.05)",
    "reg_sig_no" = "Nicht signifikant (p ≥ 0.05)",
    "reg_slope_title" = "Wirkungsrichtung (Steigung)",
    "reg_slope_pos" = "Positiv (+)",
    "reg_slope_neg" = "Negativ (-)",
    "reg_ci_label" = "95%-Konfidenzintervall",
    "reg_line_label" = "Lineare Regressionsgerade",
    "reg_summary_toggle" = "Vollständige R-Modellstatistik anzeigen (Summary LM)",
    "box_data" = "Tourismus- und Entwicklungsindikatoren-Datensatz",
    "data_subtitle" = "Paneldatensatz von 10 Ländern über 10 Jahre (2010 - 2019).",
    "btn_download_csv" = "CSV herunterladen",
    "dt_search" = "Suchen:",
    "dt_length" = "Zeige _MENU_ Einträge",
    "dt_info" = "Zeige _START_ bis _END_ von _TOTAL_ Einträgen",
    "dt_prev" = "Zurück",
    "dt_next" = "Weiter",
    "dt_empty" = "Keine Daten in der Tabelle verfügbar",
    "menu_bisnis"    = "Geschäftsmöglichkeiten & Strategie",
    "box_bis_filter" = "Analysefilter",
    "box_bis_content"= "Chancen- & Strategieanalyse nach Kategorie",
    "bis_dest_label" = "Zugehörige Reiseziele:",
    "bis_no_dest"    = "Keine Reiseziele in dieser Kategorie.",
    "bis_title_peluang"= "Geschäftsmöglichkeiten",
    "bis_title_strategi"= "Ausführungsstrategie",
    "bis_over_intro" = "Hoher Tourismsdruck eröffnet Premium-Geschäfts- und Besucherstrommanagement.",
    "bis_over_p1"    = "Besucherverwaltungsdienste: digitale Reservierungssysteme, Kontingente & Warteschlangen.",
    "bis_over_p2"    = "Alternative Tourismusprodukte: Nebensaisonpakete & nahegelegene Pufferziele.",
    "bis_over_p3"    = "Premium-Dienstleistungen mit begrenzter Kapazität: Privattouren, exklusive Öko-Lodges.",
    "bis_over_s1"    = "Integrierte digitale Reservierungsplattform mit lokalen Behörden aufbauen.",
    "bis_over_s2"    = "Gebündelte Sekundärziel-Pakete zur Besucherflusssteuerung entwickeln.",
    "bis_over_s3"    = "Ökosteuerberatung für lokale Reiseveranstalter anbieten.",
    "bis_under_intro"= "Hohes Kulturerbepotenzial, aber Tourismusabsorption noch gering.",
    "bis_under_p1"   = "Authentische Kultur- & Erbe-Tourismuspakete in unentdeckten Destinationen.",
    "bis_under_p2"   = "Investitionen in die Hotelinfrastruktur: Boutique-Hotels, gehobene lokale Restaurants.",
    "bis_under_p3"   = "Neue Destinationsmarke durch digitale Inhalte & Reise-Influencer.",
    "bis_under_s1"   = "UNESCO-basierte und lokal geprägte Storytelling-Inhalte produzieren.",
    "bis_under_s2"   = "Partnerschaften mit Fluggesellschaften für neue Direktverbindungen aufbauen.",
    "bis_under_s3"   = "Anreizprogramme für Veranstalter schaffen, die neue Pakete einführen.",
    "bis_bal_intro"  = "Proportionale Kapazität schafft Raum für nachhaltiges Wachstum.",
    "bis_bal_p1"     = "Ertragssteigerung pro Besucher: Premium-Pakete & Aktivitäts-Upselling.",
    "bis_bal_p2"     = "Diversifizierung der Tourismusprodukte: Kulinarik, Wellness, leichte Abenteuer.",
    "bis_bal_p3"     = "Besucherloyalitätsplattformen zur Förderung von Wiederholungsbesuchen.",
    "bis_bal_s1"     = "Echtzeit-Überwachungssysteme zur Antizipation von Nachfragespitzen entwickeln.",
    "bis_bal_s2"     = "Fokus auf Verlängerung der Aufenthaltsdauer & Ausgaben pro Reise.",
    "bis_bal_s3"     = "Lokale KMU-Ökosysteme als Motor der Tourismuswirtschaft stärken."
  ),
  "pt" = list(
    "menu_ringkasan" = "Resumo e Carga",
    "menu_tren" = "Tendências Multianuais",
    "menu_kelompok" = "Grupos e Estratégias",
    "menu_regresi" = "Modelo de Regressão",
    "menu_data" = "Conjunto de Dados",
    "menu_peluang" = "Oportunidades e Estratégia",
    "sidebar_course" = "Programação e Ciência de Dados",
    "sidebar_group" = "Grupo 6",
    "sidebar_panel" = "Painel de 10 Países (2010-2019)",
    "box_ring_param" = "Parâmetros e Proporções",
    "box_ring_bar" = "Classificação da Carga Turística: Turistas por Habitante",
    "lbl_select_year" = "Selecionar Ano de Análise:",
    "lbl_avg_ratio_year" = "MÉDIA DO RÁCIO ESTE ANO",
    "unit_tourists_per_capita" = "turistas/hab.",
    "desc_avg_ratio" = "Turistas por habitante nos 10 países",
    "subhead_composition" = "Composição do Equilíbrio Turístico",
    "donut_countries_label" = "Países",
    "bar_xaxis_title" = "Rácio de Carga Turística (Chegadas de Turistas / População Residente)",
    "tt_status" = "Estado",
    "tt_ratio" = "Rácio de Carga",
    "tt_total_tourists" = "Total de Turistas",
    "tt_population" = "População",
    "tt_people" = "pessoas",
    "kpi_total_countries" = "Total de Países",
    "kpi_panel_data" = "Dados em Painel",
    "kpi_total_countries_sub" = "10 Países de Observação",
    "kpi_over_tourism" = "Sobreturismo",
    "kpi_over_sub" = "Categoria de alta pressão",
    "kpi_under_tourism" = "Subturismo",
    "kpi_under_sub" = "Potencial subaproveitado",
    "kpi_top_burden" = "Maior Carga",
    "kpi_top_sub" = "Turistas por residente",
    "unit_countries" = "Países",
    "box_tren_cfg" = "Configuração de Tendências",
    "box_tren_chart" = "Dinâmica Histórica do Turismo (2010 - 2019)",
    "lbl_trend_ind" = "Indicador Principal:",
    "ind_kedatangan" = "Chegadas de turistas (pessoas)",
    "ind_rasio" = "Rácio de turistas por habitante",
    "ind_kepadatan" = "Densidade de turistas (por km²)",
    "ind_pertumbuhan" = "Crescimento de turistas (%)",
    "btn_select_all" = "Selecionar Todos",
    "btn_clear_all" = "Limpar Todos",
    "lbl_select_countries" = "Seleção de Países:",
    "trend_xaxis_title" = "Ano",
    "empty_trend_title" = "Nenhum País Selecionado",
    "empty_trend_desc" = "Por favor, selecione pelo menos um país na lista à esquerda para visualizar as tendências.",
    "box_kel_filter" = "Classificação de Destinos",
    "box_kel_table" = "Matriz de Equilíbrio dos Destinos",
    "box_kel_recom" = "Recomendações Políticas e Orientações Estratégicas",
    "quadrant_title" = "Limiares dos Quadrantes:",
    "quadrant_over_desc" = "Rácio e densidade de turistas ≥ Q3 (percentil 75).",
    "quadrant_under_desc" = "Rácio de turistas ≤ Q1 (percentil 25) e sítios UNESCO ≥ Mediana.",
    "quadrant_bal_desc" = "Destinos fora dos limiares extremos.",
    "col_country" = "País",
    "col_ratio" = "Rácio Turistas/Hab.",
    "col_density" = "Densidade/km²",
    "col_unesco" = "Sítios UNESCO",
    "col_wef" = "Índice WEF",
    "col_category" = "Grupo",
    "cat_over" = "Sobreturismo",
    "cat_balanced" = "Equilibrado",
    "cat_under" = "Subturismo",
    "recom_over_desc" = "A pressão turística excede a capacidade de suporte das infraestruturas e ecossistemas locais.",
    "recom_over_p1" = "Controlar fluxos com reservas com hora marcada obrigatórias e limites diários de visitantes.",
    "recom_over_p2" = "Implementar taxas ecológicas de sustentabilidade turística proporcionais.",
    "recom_over_p3" = "Diversificar roteiros e redirecionar fluxos para destinos tampão periféricos.",
    "recom_under_desc" = "Elevado património cultural/UNESCO, mas captação turística ainda subotimizada.",
    "recom_under_p1" = "Reforçar a promoção internacional alicerçada no património cultural autêntico.",
    "recom_under_p2" = "Ampliar rotas de voos diretos e conetividade de transporte inter-regional.",
    "recom_under_p3" = "Revitalizar equipamentos turísticos e padrões de serviço de hospitalidade.",
    "recom_bal_desc" = "Volume de visitantes permanece dentro dos limites de capacidade sustentáveis.",
    "recom_bal_p1" = "Preservar a estabilidade através da monitorização contínua de tendências turísticas.",
    "recom_bal_p2" = "Antecipar picos sazonais que possam gerar saturação urbana ou ambiental.",
    "recom_bal_p3" = "Focar no aumento da duração média de estadia e no rendimento por turista.",
    "recom_identified" = "Países Identificados:",
    "empty_recom_cat" = "Nenhum país nesta categoria para o ano selecionado.",
    "box_reg_spec" = "Especificação do Modelo",
    "box_reg_chart" = "Relação e Linha de Regressão Linear",
    "lbl_reg_x" = "Variável Explicativa (X):",
    "reg_x_pdb" = "PIB per capita (USD)",
    "reg_x_penerbangan" = "Passageiros de aviação comercial",
    "reg_x_wef" = "Índice de Competitividade Turística (WEF)",
    "reg_x_unesco" = "Sítios Património Mundial UNESCO",
    "reg_x_co2" = "Emissões de CO2 (toneladas métricas)",
    "label_reg_log" = "Transformação em Escala Logarítmica (Modelo Log-Log)",
    "reg_dep_title" = "Variável Dependente (Y):",
    "reg_dep_desc" = "Rácio de Turistas por Habitante. A transformação logarítmica estima a elasticidade percentual.",
    "reg_r2_title" = "Coeficiente de Determinação (R²)",
    "reg_r2_strong" = "Forte",
    "reg_r2_mod" = "Moderado",
    "reg_r2_weak" = "Fraco",
    "reg_sig_title" = "Significância Estatística",
    "reg_sig_yes" = "Significativo (p < 0.05)",
    "reg_sig_no" = "Não Significativo (p ≥ 0.05)",
    "reg_slope_title" = "Sentido do Efeito (Declive)",
    "reg_slope_pos" = "Positivo (+)",
    "reg_slope_neg" = "Negativo (-)",
    "reg_ci_label" = "IC de 95%",
    "reg_line_label" = "Linha de Regressão Linear",
    "reg_summary_toggle" = "Exibir Resumo Estatístico Completo do R (Saída LM)",
    "box_data" = "Conjunto de Dados de Turismo e Indicadores de Desenvolvimento",
    "data_subtitle" = "Dados de painel de 10 países ao longo de 10 anos (2010 - 2019).",
    "btn_download_csv" = "Transferir CSV",
    "dt_search" = "Pesquisar:",
    "dt_length" = "Mostrar _MENU_ registos",
    "dt_info" = "A mostrar _START_ até _END_ de _TOTAL_ registos",
    "dt_prev" = "Anterior",
    "dt_next" = "Seguinte",
    "dt_empty" = "Sem dados disponíveis na tabela",
    "menu_bisnis"    = "Oportunidades & Estratégia de Negócios",
    "box_bis_filter" = "Filtro de Análise",
    "box_bis_content"= "Análise de Oportunidades & Estratégias por Categoria",
    "bis_dest_label" = "Destinos Relacionados:",
    "bis_no_dest"    = "Sem destinos nesta categoria.",
    "bis_title_peluang"= "Oportunidades de Negócio",
    "bis_title_strategi"= "Estratégia de Execução",
    "bis_over_intro" = "Alta pressão turística abre oportunidades de negócio premium e gestão de fluxos.",
    "bis_over_p1"    = "Serviços de gestão de visitas: sistemas de reserva digital, cotas & filas.",
    "bis_over_p2"    = "Produtos turísticos alternativos: pacotes fora da época & destinos tampão próximos.",
    "bis_over_p3"    = "Serviços premium de capacidade limitada: tours privados, eco-lodges exclusivos.",
    "bis_over_s1"    = "Construir plataforma digital de reservas integrada com o governo local.",
    "bis_over_s2"    = "Desenvolver pacotes agrupados de destinos secundários para desviar fluxos.",
    "bis_over_s3"    = "Oferecer consultoria em ecotaxa a operadores turísticos locais.",
    "bis_under_intro"= "Alto potencial de patrimônio cultural mas absorção turística ainda baixa.",
    "bis_under_p1"   = "Pacotes de turismo heritage & cultural autêntico em destinos inexplorados.",
    "bis_under_p2"   = "Investimento em infraestrutura hoteleira: hotéis boutique, restaurantes locais.",
    "bis_under_p3"   = "Nova marca de destino via conteúdo digital & influenciadores de viagem.",
    "bis_under_s1"   = "Produzir conteúdo de storytelling baseado na UNESCO & singularidade local.",
    "bis_under_s2"   = "Parcerias com companhias aéreas para novas rotas diretas.",
    "bis_under_s3"   = "Criar programas de incentivo para operadores que lançam novos pacotes.",
    "bis_bal_intro"  = "Capacidade proporcional cria espaço para crescimento sustentável.",
    "bis_bal_p1"     = "Melhoria do rendimento por visitante: pacotes premium & upselling de atividades.",
    "bis_bal_p2"     = "Diversificação de produtos turísticos: culinária, bem-estar, aventura leve.",
    "bis_bal_p3"     = "Plataformas de fidelidade para incentivar visitas repetidas.",
    "bis_bal_s1"     = "Desenvolver sistemas de monitoramento em tempo real para antecipar picos.",
    "bis_bal_s2"     = "Focar no prolongamento da estadia & gastos por viagem.",
    "bis_bal_s3"     = "Fortalecer ecossistemas de PME locais como impulsionadores da economia turística."
  ),
  "it" = list(
    "menu_ringkasan" = "Riepilogo e Carico",
    "menu_tren" = "Tendenze Pluriennali",
    "menu_kelompok" = "Gruppi e Strategie",
    "menu_regresi" = "Modello di Regressione",
    "menu_data" = "Dataset Completo",
    "menu_peluang" = "Opportunità e Strategia",
    "sidebar_course" = "Programmazione e Scienza dei Dati",
    "sidebar_group" = "Gruppo 6",
    "sidebar_panel" = "Panel di 10 Paesi (2010-2019)",
    "box_ring_param" = "Parametri e Proporzioni",
    "box_ring_bar" = "Classifica del Carico Turistico: Turisti per Abitante",
    "lbl_select_year" = "Seleziona Anno di Analisi:",
    "lbl_avg_ratio_year" = "RAPPORTO MEDIO QUEST'ANNO",
    "unit_tourists_per_capita" = "turisti/ab.",
    "desc_avg_ratio" = "Turisti per abitante in tutti i 10 paesi",
    "subhead_composition" = "Composizione dell'Equilibrio Turistico",
    "donut_countries_label" = "Paesi",
    "bar_xaxis_title" = "Rapporto di Carico Turistico (Arrivi Turistici / Popolazione Residente)",
    "tt_status" = "Stato",
    "tt_ratio" = "Rapporto di Carico",
    "tt_total_tourists" = "Totale Turisti",
    "tt_population" = "Popolazione",
    "tt_people" = "persone",
    "kpi_total_countries" = "Totale Paesi",
    "kpi_panel_data" = "Dati Panel",
    "kpi_total_countries_sub" = "10 Paesi Osservati",
    "kpi_over_tourism" = "Sovraturismo",
    "kpi_over_sub" = "Categoria ad alto carico",
    "kpi_under_tourism" = "Sottoturismo",
    "kpi_under_sub" = "Potenziale inespresso",
    "kpi_top_burden" = "Carico Più Elevato",
    "kpi_top_sub" = "Turisti per residente",
    "unit_countries" = "Paesi",
    "box_tren_cfg" = "Configurazione Tendenze",
    "box_tren_chart" = "Dinamiche Storiche del Turismo (2010 - 2019)",
    "lbl_trend_ind" = "Indicatore Principale:",
    "ind_kedatangan" = "Arrivi turistici (persone)",
    "ind_rasio" = "Rapporto turisti per abitante",
    "ind_kepadatan" = "Densità turistica (per km²)",
    "ind_pertumbuhan" = "Crescita dei turisti (%)",
    "btn_select_all" = "Seleziona Tutti",
    "btn_clear_all" = "Deseleziona Tutti",
    "lbl_select_countries" = "Selezione Paesi:",
    "trend_xaxis_title" = "Anno",
    "empty_trend_title" = "Nessun Paese Selezionato",
    "empty_trend_desc" = "Seleziona almeno un paese dall'elenco a sinistra per visualizzare le tendenze storiche.",
    "box_kel_filter" = "Classificazione delle Destinazioni",
    "box_kel_table" = "Matrice di Equilibrio delle Destinazioni",
    "box_kel_recom" = "Raccomandazioni Politiche e Linee Strategiche",
    "quadrant_title" = "Soglie dei Quadranti:",
    "quadrant_over_desc" = "Rapporto turisti e densità ≥ Q3 (75° percentile).",
    "quadrant_under_desc" = "Rapporto turisti ≤ Q1 (25° percentile) e siti UNESCO ≥ Mediana.",
    "quadrant_bal_desc" = "Destinazioni al di fuori delle soglie estreme.",
    "col_country" = "Paese",
    "col_ratio" = "Rapporto Turisti/Ab.",
    "col_density" = "Densità/km²",
    "col_unesco" = "Siti UNESCO",
    "col_wef" = "Indice WEF",
    "col_category" = "Gruppo",
    "cat_over" = "Sovraturismo",
    "cat_balanced" = "Bilanciato",
    "cat_under" = "Sottoturismo",
    "recom_over_desc" = "La pressione turistica supera la capacità di carico delle infrastrutture e degli ecosistemi locali.",
    "recom_over_p1" = "Controllare i flussi con sistemi di prenotazione obbligatoria e tetti massimi giornalieri.",
    "recom_over_p2" = "Applicare tasse ecologiche e imposte di soggiorno orientate alla sostenibilità.",
    "recom_over_p3" = "Diversificare gli itinerari e reindirizzare i flussi verso destinazioni cuscinetto limitrofe.",
    "recom_under_desc" = "Elevato patrimonio culturale/UNESCO con assorbimento turistico non ancora ottimizzato.",
    "recom_under_p1" = "Rafforzare la promozione internazionale basata sul patrimonio culturale distintivo.",
    "recom_under_p2" = "Espandere i collegamenti aerei diretti e la connettività di trasporto interregionale.",
    "recom_under_p3" = "Riqualificare i servizi ricettivi e gli standard di qualità dell'accoglienza.",
    "recom_bal_desc" = "Il volume di visitatori rientra in una fascia di capienza equilibrata e sostenibile.",
    "recom_bal_p1" = "Mantenere la stabilità attraverso il monitoraggio continuo dei flussi turistici.",
    "recom_bal_p2" = "Prevenire i picchi stagionali che potrebbero innescare fenomeni di saturazione.",
    "recom_bal_p3" = "Puntare sull'estensione della permanenza media e sulla spesa per visitatore.",
    "recom_identified" = "Paesi Identificati:",
    "empty_recom_cat" = "Nessun paese in questa categoria per l'anno selezionato.",
    "box_reg_spec" = "Specifiche del Modello",
    "box_reg_chart" = "Relazione e Retta di Regressione Lineare",
    "lbl_reg_x" = "Variabile Esplicativa (X):",
    "reg_x_pdb" = "PIL pro capite (USD)",
    "reg_x_penerbangan" = "Passeggeri del trasporto aereo",
    "reg_x_wef" = "Indice di Competitività Turistica (WEF)",
    "reg_x_unesco" = "Siti Patrimonio dell'Umanità UNESCO",
    "reg_x_co2" = "Emissioni di CO2 (tonnellate metriche)",
    "label_reg_log" = "Trasformazione in Scala Logaritmica (Modello Log-Log)",
    "reg_dep_title" = "Variabile Dipendente (Y):",
    "reg_dep_desc" = "Rapporto turisti per abitante. La trasformazione logaritmica stima l'elasticità percentuale.",
    "reg_r2_title" = "Coefficiente di Determinazione (R²)",
    "reg_r2_strong" = "Forte",
    "reg_r2_mod" = "Moderato",
    "reg_r2_weak" = "Basso",
    "reg_sig_title" = "Significatività Statistica",
    "reg_sig_yes" = "Significativo (p < 0.05)",
    "reg_sig_no" = "Non Significativo (p ≥ 0.05)",
    "reg_slope_title" = "Direzione dell'Effetto (Pendenza)",
    "reg_slope_pos" = "Positivo (+)",
    "reg_slope_neg" = "Negativo (-)",
    "reg_ci_label" = "IC al 95%",
    "reg_line_label" = "Retta di Regressione Lineare",
    "reg_summary_toggle" = "Mostra Riepilogo Statistico Completo di R (Output LM)",
    "box_data" = "Dataset del Turismo e Indicatori di Sviluppo",
    "data_subtitle" = "Dati panel di 10 paesi su 10 anni (2010 - 2019).",
    "btn_download_csv" = "Scarica CSV",
    "dt_search" = "Cerca:",
    "dt_length" = "Mostra _MENU_ voci",
    "dt_info" = "Visualizzazione da _START_ a _END_ di _TOTAL_ voci",
    "dt_prev" = "Precedente",
    "dt_next" = "Successivo",
    "dt_empty" = "Nessun dato disponibile nella tabella",
    "menu_bisnis"    = "Opportunità & Strategia d'Impresa",
    "box_bis_filter" = "Filtro Analisi",
    "box_bis_content"= "Analisi Opportunità & Strategia per Categoria",
    "bis_dest_label" = "Destinazioni Correlate:",
    "bis_no_dest"    = "Nessuna destinazione in questa categoria.",
    "bis_title_peluang"= "Opportunità di Business",
    "bis_title_strategi"= "Strategia di Esecuzione",
    "bis_over_intro" = "Alta pressione turistica apre opportunità di business premium e gestione dei flussi.",
    "bis_over_p1"    = "Servizi di gestione visite: sistemi di prenotazione digitale, quote & code.",
    "bis_over_p2"    = "Prodotti turistici alternativi: pacchetti fuori stagione & destinazioni tampone.",
    "bis_over_p3"    = "Servizi premium a capacità limitata: tour privati, eco-lodge esclusivi.",
    "bis_over_s1"    = "Costruire piattaforma di prenotazione digitale integrata con le autorità locali.",
    "bis_over_s2"    = "Sviluppare pacchetti destinazioni secondarie per deviare i flussi di visitatori.",
    "bis_over_s3"    = "Offrire consulenza eco-fiscale agli operatori turistici locali.",
    "bis_under_intro"= "Alto potenziale del patrimonio culturale ma assorbimento turistico ancora basso.",
    "bis_under_p1"   = "Pacchetti di turismo heritage & culturale autentico in destinazioni inesplorate.",
    "bis_under_p2"   = "Investimento in infrastrutture alberghiere: hotel boutique, ristoranti locali.",
    "bis_under_p3"   = "Nuova brand destination tramite contenuto digitale & influencer di viaggio.",
    "bis_under_s1"   = "Produrre contenuti narrativi basati su UNESCO & unicità locale.",
    "bis_under_s2"   = "Partnership con compagnie aeree per nuove rotte dirette.",
    "bis_under_s3"   = "Creare programmi di incentivo per operatori che lanciano nuovi pacchetti.",
    "bis_bal_intro"  = "Capacità proporzionale crea spazio per una crescita sostenibile.",
    "bis_bal_p1"     = "Miglioramento del rendimento per visitatore: pacchetti premium & upselling attività.",
    "bis_bal_p2"     = "Diversificazione prodotti turistici: culinaria, benessere, avventura leggera.",
    "bis_bal_p3"     = "Piattaforme di fidelizzazione per incoraggiare visite ripetute.",
    "bis_bal_s1"     = "Sviluppare sistemi di monitoraggio in tempo reale per anticipare i picchi di domanda.",
    "bis_bal_s2"     = "Concentrarsi sull'estensione della durata del soggiorno & spesa per viaggio.",
    "bis_bal_s3"     = "Rafforzare gli ecosistemi PMI locali come abilitatori dell'economia turistica."
  ),
  "ar" = list(
    "menu_ringkasan" = "الملخص والعبء",
    "menu_tren" = "الاتجاهات متعددة السنوات",
    "menu_kelompok" = "الفئات والاستراتيجيات",
    "menu_regresi" = "نموذج الانحدار",
    "menu_data" = "مجموعة البيانات الكاملة",
    "menu_peluang" = "الفرص والاستراتيجية",
    "sidebar_course" = "البرمجة وعلم البيانات",
    "sidebar_group" = "المجموعة 6",
    "sidebar_panel" = "لوحة 10 دول (2010-2019)",
    "box_ring_param" = "المعايير والنسب",
    "box_ring_bar" = "تصنيف عبء السياحة: عدد السياح لكل مقيم",
    "lbl_select_year" = "اختر سنة التحليل:",
    "lbl_avg_ratio_year" = "متوسط النسبة هذا العام",
    "unit_tourists_per_capita" = "سائح/فرد",
    "desc_avg_ratio" = "السياح لكل مقيم عبر جميع الدول العشر",
    "subhead_composition" = "تكوين توازن السياحة",
    "donut_countries_label" = "دول",
    "bar_xaxis_title" = "نسبة عبء السياحة (الوافدون / إجمالي السكان المقيمين)",
    "tt_status" = "الحالة",
    "tt_ratio" = "نسبة العبء",
    "tt_total_tourists" = "إجمالي السياح",
    "tt_population" = "السكان",
    "tt_people" = "نسمة",
    "kpi_total_countries" = "إجمالي الدول",
    "kpi_panel_data" = "بيانات اللوحة",
    "kpi_total_countries_sub" = "10 دول تحت الملاحظة",
    "kpi_over_tourism" = "السياحة المفرطة",
    "kpi_over_sub" = "فئة العبء المرتفع",
    "kpi_under_tourism" = "سياحة منخفضة",
    "kpi_under_sub" = "إمكانات غير مستغلة",
    "kpi_top_burden" = "أعلى عبء سياحي",
    "kpi_top_sub" = "سائح لكل مقيم",
    "unit_countries" = "دول",
    "box_tren_cfg" = "تكوين الاتجاه",
    "box_tren_chart" = "الديناميكيات التاريخية للسياحة (2010 - 2019)",
    "lbl_trend_ind" = "المؤشر الرئيسي:",
    "ind_kedatangan" = "وافدو السياحة (أفراد)",
    "ind_rasio" = "نسبة السياح لكل مقيم",
    "ind_kepadatan" = "كثافة السياح (لكل كم²)",
    "ind_pertumbuhan" = "نمو السياح (%)",
    "btn_select_all" = "تحديد الكل",
    "btn_clear_all" = "إلغاء التحديد",
    "lbl_select_countries" = "الدول المختارة:",
    "trend_xaxis_title" = "السنة",
    "empty_trend_title" = "لم يتم اختيار أي دولة",
    "empty_trend_desc" = "يرجى تحديد دولة واحدة على الأقل من القائمة لعرض اتجاهاتها التاريخية.",
    "box_kel_filter" = "تصنيف الوجهات",
    "box_kel_table" = "مصفوفة توازن الوجهات السياحية",
    "box_kel_recom" = "التوصيات السياساتية والتوجيهات الاستراتيجية",
    "quadrant_title" = "حدود الربع الإحصائي:",
    "quadrant_over_desc" = "نسبة السياح والكثافة ≥ الربع الثالث (المئين 75).",
    "quadrant_under_desc" = "نسبة السياح ≤ الربع الأول (المئين 25) ومواقع اليونسكو ≥ الوسيط.",
    "quadrant_bal_desc" = "وجهات سياحية خارج الحدود القصوى.",
    "col_country" = "الدولة",
    "col_ratio" = "نسبة السياح/فرد",
    "col_density" = "الكثافة/كم²",
    "col_unesco" = "مواقع اليونسكو",
    "col_wef" = "مؤشر WEF",
    "col_category" = "الفئة",
    "cat_over" = "سياحة مفرطة",
    "cat_balanced" = "متوازن",
    "cat_under" = "سياحة منخفضة",
    "recom_over_desc" = "الضغط السياحي يتجاوز القدرة الاستيعابية للبنية التحتية والبيئة الطبيعية.",
    "recom_over_p1" = "تنظيم التدفقات عبر نظام حجز زمني إلزامي وتحديد حصص يومية للزوار.",
    "recom_over_p2" = "تطبيق ضرائب بيئية ورسوم استدامة سياحية مدروسة.",
    "recom_over_p3" = "تنويع المسارات السياحية وتوجيه الزوار نحو وجهات بديلة ومناطق مجاورة.",
    "recom_under_desc" = "وفرة تراثية وثقافية عالية لليونسكو مع تدفقات سياحية دون المستوى الأمثل.",
    "recom_under_p1" = "تعزيز الدبلوماسية السياحية الدولية وحملات الترويج القائمة على الهوية التراثية.",
    "recom_under_p2" = "توسيع مسارات الرحلات الجوية المباشرة وشبكات الربط بين المناطق.",
    "recom_under_p3" = "تطوير المرافق والخدمات السياحية ورفع معايير جودة الضيافة.",
    "recom_bal_desc" = "أعداد الزوار تقع ضمن نطاق القدرة الاستيعابية المستدامة.",
    "recom_bal_p1" = "الحفاظ على التوازن عبر المراقبة المستمرة لاتجاهات الزوار.",
    "recom_bal_p2" = "استباق المخاطر الموسمية لتفادي ازدحام المناطق السياحية.",
    "recom_bal_p3" = "التركيز على إطالة مدة الإقامة وزيادة متوسط إنفاق السائح.",
    "recom_identified" = "الدول المحددة:",
    "empty_recom_cat" = "لا توجد دول في هذه الفئة للسنة المختارة.",
    "box_reg_spec" = "مواصفات النموذج الإحصائي",
    "box_reg_chart" = "العلاقة وخط الانحدار الخطي",
    "lbl_reg_x" = "المتغير المفسر (X):",
    "reg_x_pdb" = "الناتج المحلي الإجمالي للفرد (بالدولار)",
    "reg_x_penerbangan" = "عدد المسافرين جواً",
    "reg_x_wef" = "مؤشر التنافسية السياحية (WEF)",
    "reg_x_unesco" = "مواقع التراث العالمي لليونسكو",
    "reg_x_co2" = "انبعاثات ثاني أكسيد الكربون (طن متري)",
    "label_reg_log" = "التحويل اللوغاريتمي (نموذج Log-Log)",
    "reg_dep_title" = "المتغير التابع (Y):",
    "reg_dep_desc" = "نسبة السياح لكل مقيم. يُستخدم التحويل اللوغاريتمي لتقدير المرونة النسبية.",
    "reg_r2_title" = "معامل التحديد (R²)",
    "reg_r2_strong" = "قوي",
    "reg_r2_mod" = "متوسط",
    "reg_r2_weak" = "ضعيف",
    "reg_sig_title" = "الدلالة الإحصائية",
    "reg_sig_yes" = "دال إحصائياً (p < 0.05)",
    "reg_sig_no" = "غير دال إحصائياً (p ≥ 0.05)",
    "reg_slope_title" = "اتجاه التأثير (الميل)",
    "reg_slope_pos" = "إيجابي (+)",
    "reg_slope_neg" = "سلبي (-)",
    "reg_ci_label" = "فترة ثقة 95%",
    "reg_line_label" = "خط الانحدار الخطي",
    "reg_summary_toggle" = "عرض ملخص نموذج R الإحصائي الكامل (LM Summary)",
    "box_data" = "مجموعة بيانات السياحة ومؤشرات التنمية",
    "data_subtitle" = "بيانات اللوحة لعشر دول على مدى 10 سنوات (2010 - 2019).",
    "btn_download_csv" = "تنزيل ملف CSV",
    "dt_search" = "بحث:",
    "dt_length" = "عرض _MENU_ سجلات",
    "dt_info" = "عرض من _START_ إلى _END_ من أصل _TOTAL_ مدخل",
    "dt_prev" = "السابق",
    "dt_next" = "التالي",
    "dt_empty" = "لا توجد بيانات متاحة في الجدول",
    "menu_bisnis"    = "الفرص واستراتيجية الأعمال",
    "box_bis_filter" = "فلتر التحليل",
    "box_bis_content"= "تحليل الفرص والاستراتيجية حسب الفئة",
    "bis_dest_label" = "الوجهات ذات الصلة:",
    "bis_no_dest"    = "لا توجد وجهات في هذه الفئة.",
    "bis_title_peluang"= "فرص الأعمال",
    "bis_title_strategi"= "استراتيجية التنفيذ",
    "bis_over_intro" = "الضغط السياحي المرتفع يفتح فرص أعمال متميزة وإدارة التدفق.",
    "bis_over_p1"    = "خدمات إدارة الزيارات: أنظمة الحجز الرقمي والحصص والطوابير.",
    "bis_over_p2"    = "منتجات سياحية بديلة: باقات خارج الموسم ووجهات احتياطية قريبة.",
    "bis_over_p3"    = "خدمات متميزة بطاقة محدودة: جولات خاصة ومنتجعات بيئية حصرية.",
    "bis_over_s1"    = "بناء منصة حجز رقمية متكاملة مع السلطات المحلية.",
    "bis_over_s2"    = "تطوير باقات وجهات ثانوية لتحويل تدفقات الزوار.",
    "bis_over_s3"    = "تقديم استشارات الضريبة البيئية لمشغلي السياحة المحليين.",
    "bis_under_intro"= "إمكانات تراثية ثقافية عالية لكن الامتصاص السياحي لا يزال منخفضاً.",
    "bis_under_p1"   = "باقات سياحة تراثية وثقافية أصيلة في وجهات غير مكتشفة.",
    "bis_under_p2"   = "الاستثمار في بنية الضيافة: فنادق بوتيك ومطاعم محلية راقية.",
    "bis_under_p3"   = "علامة تجارية جديدة للوجهة عبر المحتوى الرقمي والمؤثرين في السفر.",
    "bis_under_s1"   = "إنتاج محتوى سرد قائم على اليونسكو والتميز المحلي.",
    "bis_under_s2"   = "الشراكة مع شركات الطيران لإنشاء رحلات مباشرة جديدة.",
    "bis_under_s3"   = "إنشاء برامج حوافز للمشغلين الذين يطلقون باقات جديدة.",
    "bis_bal_intro"  = "السعة التناسبية تخلق مساحة للنمو المستدام.",
    "bis_bal_p1"     = "تحسين العائد لكل زائر: الباقات المتميزة وبيع الأنشطة.",
    "bis_bal_p2"     = "تنويع المنتجات السياحية: الطهي والعافية والمغامرات الخفيفة.",
    "bis_bal_p3"     = "منصات ولاء الزوار لتشجيع الزيارات المتكررة.",
    "bis_bal_s1"     = "تطوير أنظمة مراقبة في الوقت الفعلي لتوقع ذروات الطلب.",
    "bis_bal_s2"     = "التركيز على تمديد مدة الإقامة والإنفاق لكل رحلة.",
    "bis_bal_s3"     = "تعزيز مجتمعات المؤسسات الصغيرة المحلية كمحركات للاقتصاد السياحي."
  ),
  "hi" = list(
    "menu_ringkasan" = "सारांश और भार",
    "menu_tren" = "दीर्घकालिक रुझान",
    "menu_kelompok" = "समूह और रणनीतियाँ",
    "menu_regresi" = "प्रतिगमन मॉडल",
    "menu_data" = "पूर्ण डेटासेट",
    "menu_peluang" = "अवसर और रणनीति",
    "sidebar_course" = "प्रोग्रामिंग और डेटा साइंस",
    "sidebar_group" = "समूह 6",
    "sidebar_panel" = "10 पैनल देश (2010-2019)",
    "box_ring_param" = "पैरामीटर और अनुपात",
    "box_ring_bar" = "पर्यटन भार रैंकिंग: प्रति निवासी पर्यटक",
    "lbl_select_year" = "विश्लेषण वर्ष चुनें:",
    "lbl_avg_ratio_year" = "इस वर्ष का औसत अनुपात",
    "unit_tourists_per_capita" = "पर्यटक/व्यक्ति",
    "desc_avg_ratio" = "सभी 10 देशों में प्रति निवासी पर्यटक",
    "subhead_composition" = "पर्यटन संतुलन संरचना",
    "donut_countries_label" = "देश",
    "bar_xaxis_title" = "पर्यटन भार अनुपात (पर्यटक आगमन / कुल निवासी जनसंख्या)",
    "tt_status" = "स्थिति",
    "tt_ratio" = "भार अनुपात",
    "tt_total_tourists" = "कुल पर्यटक",
    "tt_population" = "जनसंख्या",
    "tt_people" = "लोग",
    "kpi_total_countries" = "कुल देश",
    "kpi_panel_data" = "पैनल डेटा",
    "kpi_total_countries_sub" = "10 अवलोकन देश",
    "kpi_over_tourism" = "अत्यधिक पर्यटन",
    "kpi_over_sub" = "उच्च भार श्रेणी",
    "kpi_under_tourism" = "अल्प-पर्यटन",
    "kpi_under_sub" = "अप्रयुक्त क्षमता",
    "kpi_top_burden" = "सर्वाधिक भार",
    "kpi_top_sub" = "प्रति निवासी पर्यटक",
    "unit_countries" = "देश",
    "box_tren_cfg" = "रुझान विन्यास",
    "box_tren_chart" = "ऐतिहासिक पर्यटन गतिशीलता (2010 - 2019)",
    "lbl_trend_ind" = "प्रमुख संकेतक:",
    "ind_kedatangan" = "पर्यटक आगमन (व्यक्ति)",
    "ind_rasio" = "प्रति निवासी पर्यटक अनुपात",
    "ind_kepadatan" = "पर्यटक घनत्व (प्रति किमी²)",
    "ind_pertumbuhan" = "पर्यटक वृद्धि दर (%)",
    "btn_select_all" = "सभी चुनें",
    "btn_clear_all" = "सभी हटाएं",
    "lbl_select_countries" = "देश चयन:",
    "trend_xaxis_title" = "वर्ष",
    "empty_trend_title" = "कोई देश चयनित नहीं",
    "empty_trend_desc" = "ऐतिहासिक रुझान देखने के लिए कृपया बाईं ओर की सूची से कम से कम एक देश चुनें।",
    "box_kel_filter" = "गंतव्य वर्गीकरण",
    "box_kel_table" = "गंतव्य संतुलन मैट्रिक्स",
    "box_kel_recom" = "नीतिगत सिफारिशें और रणनीतिक मार्गदर्शन",
    "quadrant_title" = "चतुर्थक सीमाएं:",
    "quadrant_over_desc" = "पर्यटक अनुपात और घनत्व ≥ Q3 (75वां प्रतिशतक)।",
    "quadrant_under_desc" = "पर्यटक अनुपात ≤ Q1 (25वां प्रतिशतक) और यूनेस्को स्थल ≥ माध्यिका।",
    "quadrant_bal_desc" = "अत्यधिक सीमाओं से बाहर के गंतव्य।",
    "col_country" = "देश",
    "col_ratio" = "पर्यटक/निवासी अनुपात",
    "col_density" = "घनत्व/किमी²",
    "col_unesco" = "यूनेस्को स्थल",
    "col_wef" = "WEF सूचकांक",
    "col_category" = "समूह",
    "cat_over" = "अत्यधिक पर्यटन",
    "cat_balanced" = "संतुलित",
    "cat_under" = "अल्प-पर्यटन",
    "recom_over_desc" = "पर्यटक दबाव स्थानीय बुनियादी ढांचे और पर्यावरण की वहन क्षमता से अधिक है।",
    "recom_over_p1" = "अनिवार्य आरक्षण प्रणाली और दैनिक सीमा के माध्यम से प्रवाह को नियंत्रित करें।",
    "recom_over_p2" = "सतत पर्यटन पर्यावरण-कर (इको-टैक्स) लागू करें।",
    "recom_over_p3" = "पर्यटन मार्गों में विविधता लाएं और पर्यटकों को पड़ोसी गंतव्यों की ओर पुनर्निर्देशित करें।",
    "recom_under_desc" = "उच्च सांस्कृतिक/यूनेस्को विरासत क्षमता, परंतु पर्यटकों का आगमन सीमित।",
    "recom_under_p1" = "सांस्कृतिक विरासत आधारित अंतर्राष्ट्रीय पर्यटन संवर्धन को मजबूत करें।",
    "recom_under_p2" = "सीधी उड़ान कनेक्टिविटी और अंतर-क्षेत्रीय परिवहन का विस्तार करें।",
    "recom_under_p3" = "पर्यटक सुविधाओं और आतिथ्य सेवा मानकों का उन्नयन करें।",
    "recom_bal_desc" = "पर्यटक संख्या सतत और संतुलित क्षमता के भीतर है।",
    "recom_bal_p1" = "पर्यटक रुझानों की निरंतर निगरानी द्वारा संतुलन बनाए रखें।",
    "recom_bal_p2" = "मौसमी भीड़भाड़ के जोखिम का पहले से अनुमान लगाएं।",
    "recom_bal_p3" = "ठहरने की अवधि बढ़ाने और प्रति पर्यटक खर्च में वृद्धि पर ध्यान दें।",
    "recom_identified" = "पहचाने गए देश:",
    "empty_recom_cat" = "चयनित वर्ष के लिए इस श्रेणी में कोई देश नहीं है।",
    "box_reg_spec" = "मॉडल विनिर्देश",
    "box_reg_chart" = "संबंध और रैखिक प्रतिगमन रेखा",
    "lbl_reg_x" = "व्याख्यात्मक चर (X):",
    "reg_x_pdb" = "प्रति व्यक्ति सकल घरेलू उत्पाद (USD)",
    "reg_x_penerbangan" = "हवाई यात्रियों की संख्या",
    "reg_x_wef" = "पर्यटन प्रतिस्पर्धा सूचकांक (WEF)",
    "reg_x_unesco" = "यूनेस्को विश्व धरोहर स्थल",
    "reg_x_co2" = "CO2 उत्सर्जन (मीट्रिक टन)",
    "label_reg_log" = "लघुगणकीय पैमाना परिवर्तन (Log-Log मॉडल)",
    "reg_dep_title" = "आश्रित चर (Y):",
    "reg_dep_desc" = "प्रति निवासी पर्यटक अनुपात। प्रतिशत लोच का आकलन करने के लिए लॉग रूपांतरण का उपयोग किया जाता है।",
    "reg_r2_title" = "निर्धारण गुणांक (R²)",
    "reg_r2_strong" = "मजबूत",
    "reg_r2_mod" = "मध्यम",
    "reg_r2_weak" = "कमजोर",
    "reg_sig_title" = "सांख्यिकीय महत्व",
    "reg_sig_yes" = "सार्थक (p < 0.05)",
    "reg_sig_no" = "गैर-सार्थक (p ≥ 0.05)",
    "reg_slope_title" = "प्रभाव की दिशा (ढलान)",
    "reg_slope_pos" = "सकारात्मक (+)",
    "reg_slope_neg" = "नकारात्मक (-)",
    "reg_ci_label" = "95% विश्वास अंतराल",
    "reg_line_label" = "रैखिक प्रतिगमन रेखा",
    "reg_summary_toggle" = "पूर्ण R सांख्यिकीय सारांश देखें (LM Output)",
    "box_data" = "पर्यटन और विकास संकेतक डेटासेट",
    "data_subtitle" = "10 वर्षों (2010 - 2019) में 10 देशों का पैनल डेटासेट।",
    "btn_download_csv" = "CSV डाउनलोड करें",
    "dt_search" = "खोजें:",
    "dt_length" = "_MENU_ प्रविष्टियां दिखाएं",
    "dt_info" = "_TOTAL_ में से _START_ से _END_ प्रविष्टियां प्रदर्शित",
    "dt_prev" = "पिछला",
    "dt_next" = "अगला",
    "dt_empty" = "तालिका में कोई डेटा उपलब्ध नहीं है",
    "menu_bisnis"    = "व्यवसाय अवसर और रणनीति",
    "box_bis_filter" = "विश्लेषण फ़िल्टर",
    "box_bis_content"= "श्रेणी के अनुसार अवसर और रणनीति विश्लेषण",
    "bis_dest_label" = "संबंधित गंतव्य:",
    "bis_no_dest"    = "इस श्रेणी में कोई गंतव्य नहीं।",
    "bis_title_peluang"= "व्यवसाय अवसर",
    "bis_title_strategi"= "कार्यान्वयन रणनीति",
    "bis_over_intro" = "उच्च पर्यटन दबाव प्रीमियम व्यापार और प्रवाह प्रबंधन के अवसर खोलता है।",
    "bis_over_p1"    = "यात्रा प्रबंधन सेवाएं: डिजिटल आरक्षण प्रणाली, कोटा और कतारें।",
    "bis_over_p2"    = "वैकल्पिक पर्यटन उत्पाद: ऑफ-पीक पैकेज और निकटवर्ती बफर गंतव्य।",
    "bis_over_p3"    = "सीमित क्षमता प्रीमियम सेवाएं: निजी पर्यटन, अनन्य इको-लॉज।",
    "bis_over_s1"    = "स्थानीय सरकार के साथ एकीकृत डिजिटल आरक्षण प्लेटफॉर्म बनाएं।",
    "bis_over_s2"    = "आगंतुक प्रवाह विक्षेपण के लिए द्वितीयक गंतव्य बंडल पैकेज विकसित करें।",
    "bis_over_s3"    = "स्थानीय पर्यटन ऑपरेटरों को इको-टैक्स परामर्श प्रदान करें।",
    "bis_under_intro"= "उच्च सांस्कृतिक विरासत क्षमता लेकिन पर्यटन अवशोषण अभी भी कम।",
    "bis_under_p1"   = "अनदेखे गंतव्यों में प्रामाणिक विरासत और सांस्कृतिक पर्यटन पैकेज।",
    "bis_under_p2"   = "आतिथ्य बुनियादी ढांचे में निवेश: बुटीक होटल, उच्च स्तरीय स्थानीय रेस्तरां।",
    "bis_under_p3"   = "डिजिटल सामग्री और यात्रा प्रभावशाली लोगों के माध्यम से नई गंतव्य ब्रांडिंग।",
    "bis_under_s1"   = "यूनेस्को और स्थानीय विशिष्टता आधारित कहानी सामग्री उत्पन्न करें।",
    "bis_under_s2"   = "नए सीधे मार्गों के लिए एयरलाइनों के साथ साझेदारी करें।",
    "bis_under_s3"   = "नए पैकेज लॉन्च करने वाले ऑपरेटरों के लिए प्रोत्साहन कार्यक्रम बनाएं।",
    "bis_bal_intro"  = "आनुपातिक क्षमता टिकाऊ विकास के लिए स्थान बनाती है।",
    "bis_bal_p1"     = "प्रति आगंतुक उपज सुधार: प्रीमियम पैकेज और गतिविधि अपसेलिंग।",
    "bis_bal_p2"     = "पर्यटन उत्पाद विविधीकरण: पाक कला, कल्याण, हल्का साहसिक।",
    "bis_bal_p3"     = "बार-बार आने वाले दौरों को प्रोत्साहित करने के लिए आगंतुक वफादारी प्लेटफॉर्म।",
    "bis_bal_s1"     = "मांग में उछाल की आशंका के लिए रियल-टाइम निगरानी प्रणाली विकसित करें।",
    "bis_bal_s2"     = "औसत ठहरने की अवधि और प्रति यात्रा खर्च बढ़ाने पर ध्यान दें।",
    "bis_bal_s3"     = "पर्यटन अर्थव्यवस्था को सक्षम बनाने के रूप में स्थानीय एमएसएमई को मजबूत करें।"
  ),
  "ja" = list(
    "menu_ringkasan" = "概要と観光負荷",
    "menu_tren" = "複数年の推移",
    "menu_kelompok" = "分類と政策戦略",
    "menu_regresi" = "回帰分析モデル",
    "menu_data" = "完全データセット",
    "menu_peluang" = "機会と戦略",
    "sidebar_course" = "プログラミング＆データサイエンス",
    "sidebar_group" = "第6グループ",
    "sidebar_panel" = "10カ国パネルデータ (2010-2019)",
    "box_ring_param" = "パラメータと構成比",
    "box_ring_bar" = "観光負荷ランキング：住民一人当たりの観光客数",
    "lbl_select_year" = "分析年を選択:",
    "lbl_avg_ratio_year" = "今年の平均負荷比率",
    "unit_tourists_per_capita" = "人/住民",
    "desc_avg_ratio" = "全10カ国の住民一人当たり観光客比率",
    "subhead_composition" = "観光バランスの構成比",
    "donut_countries_label" = "カ国",
    "bar_xaxis_title" = "観光負荷比率（観光客到着数 / 常住人口）",
    "tt_status" = "ステータス",
    "tt_ratio" = "負荷比率",
    "tt_total_tourists" = "総観光客数",
    "tt_population" = "人口",
    "tt_people" = "人",
    "kpi_total_countries" = "総対象国数",
    "kpi_panel_data" = "パネルデータ",
    "kpi_total_countries_sub" = "観測対象10カ国",
    "kpi_over_tourism" = "オーバーツーリズム",
    "kpi_over_sub" = "高負荷カテゴリー",
    "kpi_under_tourism" = "アンダーツーリズム",
    "kpi_under_sub" = "潜在余力あり",
    "kpi_top_burden" = "最高負荷国",
    "kpi_top_sub" = "住民一人当たり比率",
    "unit_countries" = "カ国",
    "box_tren_cfg" = "トレンド設定",
    "box_tren_chart" = "観光指標の経年変化 (2010 - 2019)",
    "lbl_trend_ind" = "主要指標:",
    "ind_kedatangan" = "観光客到着数（人）",
    "ind_rasio" = "住民一人当たり観光客比率",
    "ind_kepadatan" = "観光客密度（km²当たり）",
    "ind_pertumbuhan" = "観光客増加率（%）",
    "btn_select_all" = "全選択",
    "btn_clear_all" = "全解除",
    "lbl_select_countries" = "対象国の選択:",
    "trend_xaxis_title" = "年",
    "empty_trend_title" = "国が選択されていません",
    "empty_trend_desc" = "左側のリストから少なくとも1つの国を選択して、推移グラフを表示してください。",
    "box_kel_filter" = "目的地の分類基準",
    "box_kel_table" = "観光バランス評価マトリクス",
    "box_kel_recom" = "政策提言と戦略的ガイダンス",
    "quadrant_title" = "四分位数のしきい値基準:",
    "quadrant_over_desc" = "観光比率および密度 ≥ 第3四分位数（75パーセンタイル）。",
    "quadrant_under_desc" = "観光比率 ≤ 第1四分位数（25パーセンタイル）かつユネスコ遺産 ≥ 中央値。",
    "quadrant_bal_desc" = "極端なしきい値外の適正バランス目的地。",
    "col_country" = "国名",
    "col_ratio" = "観光客/住民比率",
    "col_density" = "密度/km²",
    "col_unesco" = "世界遺産数",
    "col_wef" = "WEF指数",
    "col_category" = "分類グループ",
    "cat_over" = "オーバーツーリズム",
    "cat_balanced" = "バランス良好",
    "cat_under" = "アンダーツーリズム",
    "recom_over_desc" = "観光客の集中が地域のインフラや自然環境の許容量を超過しています。",
    "recom_over_p1" = "事前予約制の導入と日次入場者数の上限設定による流入規制。",
    "recom_over_p2" = "持続可能性を支える観光環境税（エコタックス）の導入・運用。",
    "recom_over_p3" = "周遊ルートの多様化と周辺緩衝地域への誘客分散の促進。",
    "recom_under_desc" = "豊かな文化・ユネスコ遺産資源を持ちながら、観光客の受入が未充足です。",
    "recom_under_p1" = "独自の文化遺産ストーリーを活かした国際プロモーションの強化。",
    "recom_under_p2" = "直行航空便路線の拡充と広域交通アクセスの利便性向上。",
    "recom_under_p3" = "受入環境の整備と観光ホスピタリティサービスの品質向上。",
    "recom_bal_desc" = "観光客数が適正な環境・社会許容範囲内で安定して推移しています。",
    "recom_bal_p1" = "観光動向の定期的モニタリングによる現状の安定維持。",
    "recom_bal_p2" = "特定時期の急激な季節集中リスクを事前に予測・抑制。",
    "recom_bal_p3" = "平均滞在日数の延長と観光客一人当たり消費額の向上に注力。",
    "recom_identified" = "該当国:",
    "empty_recom_cat" = "選択された年度において、このカテゴリーに該当する国はありません。",
    "box_reg_spec" = "モデルの仕様設定",
    "box_reg_chart" = "相関関係と線形回帰直線",
    "lbl_reg_x" = "説明変数 (X):",
    "reg_x_pdb" = "一人当たりGDP（米ドル）",
    "reg_x_penerbangan" = "航空旅客輸送量",
    "reg_x_wef" = "観光競争力指数（WEF）",
    "reg_x_unesco" = "ユネスコ世界遺産登録数",
    "reg_x_co2" = "CO2排出量（メトリックトン）",
    "label_reg_log" = "対数変換を適用（Log-Logモデル）",
    "reg_dep_title" = "従属変数 (Y):",
    "reg_dep_desc" = "住民一人当たり観光客比率。対数変換によりパーセンテージ弾力性を推定します。",
    "reg_r2_title" = "決定係数 (R²)",
    "reg_r2_strong" = "強い相関",
    "reg_r2_mod" = "中程度",
    "reg_r2_weak" = "弱い相関",
    "reg_sig_title" = "統計的有意性",
    "reg_sig_yes" = "有意 (p < 0.05)",
    "reg_sig_no" = "非有意 (p ≥ 0.05)",
    "reg_slope_title" = "影響の方向（傾き）",
    "reg_slope_pos" = "正の傾き (+)",
    "reg_slope_neg" = "負の傾き (-)",
    "reg_ci_label" = "95%信頼区間",
    "reg_line_label" = "線形回帰直線",
    "reg_summary_toggle" = "R回帰分析の詳細統計（Summary LM）を表示",
    "box_data" = "観光・開発指標データセット",
    "data_subtitle" = "10カ国・10年間（2010 - 2019）のパネルデータセット。",
    "btn_download_csv" = "CSVをダウンロード",
    "dt_search" = "検索:",
    "dt_length" = "_MENU_ 件表示",
    "dt_info" = "_TOTAL_ 件中 _START_ 〜 _END_ 件を表示",
    "dt_prev" = "前へ",
    "dt_next" = "次へ",
    "dt_empty" = "テーブルにデータがありません",
    "menu_bisnis"    = "ビジネス機会と戦略",
    "box_bis_filter" = "分析フィルター",
    "box_bis_content"= "カテゴリ別機会・戦略分析",
    "bis_dest_label" = "関連目的地：",
    "bis_no_dest"    = "このカテゴリに目的地はありません。",
    "bis_title_peluang"= "ビジネス機会",
    "bis_title_strategi"= "実行戦略",
    "bis_over_intro" = "高い観光圧力がプレミアムビジネスと訪問者流量管理の機会を生み出します。",
    "bis_over_p1"    = "訪問管理サービス：デジタル予約システム、定員制、待機列管理。",
    "bis_over_p2"    = "代替観光商品：オフピークパッケージと近隣バッファー目的地。",
    "bis_over_p3"    = "限定容量プレミアムサービス：プライベートツアー、エクスクルーシブエコロッジ。",
    "bis_over_s1"    = "地方政府と連携した統合デジタル予約プラットフォームの構築。",
    "bis_over_s2"    = "訪問者の流れを分散させるための二次目的地バンドルパッケージの開発。",
    "bis_over_s3"    = "地元ツアーオペレーターへのエコタックスコンサルティングサービスの提供。",
    "bis_under_intro"= "高い文化遺産ポテンシャルがあるが観光吸収率はまだ低い。",
    "bis_under_p1"   = "未発見目的地での本物の文化遺産観光パッケージ。",
    "bis_under_p2"   = "ホスピタリティインフラへの投資：ブティックホテル、高級地元レストラン。",
    "bis_under_p3"   = "デジタルコンテンツとトラベルインフルエンサーによる新しい目的地ブランディング。",
    "bis_under_s1"   = "ユネスコと地域の独自性に基づくストーリーテリングコンテンツの制作。",
    "bis_under_s2"   = "新しい直行便路線のための航空会社とのパートナーシップ。",
    "bis_under_s3"   = "新しいパッケージを立ち上げるオペレーター向けのインセンティブプログラムの創設。",
    "bis_bal_intro"  = "適切な収容能力が持続可能な成長の余地を生み出します。",
    "bis_bal_p1"     = "訪問者一人当たりの収益改善：プレミアムパッケージとアクティビティのアップセリング。",
    "bis_bal_p2"     = "観光商品の多様化：料理、ウェルネス、軽度のアドベンチャー。",
    "bis_bal_p3"     = "リピート訪問を促進するための訪問者ロイヤルティプラットフォーム。",
    "bis_bal_s1"     = "需要の急増を予測するリアルタイム監視システムの開発。",
    "bis_bal_s2"     = "平均滞在期間と旅行あたりの支出延長に注力。",
    "bis_bal_s3"     = "観光経済の促進者として地元の中小企業エコシステムを強化する。"
  ),
  "ko" = list(
    "menu_ringkasan" = "요약 및 관광 부하",
    "menu_tren" = "다년간 추세 분석",
    "menu_kelompok" = "그룹 및 정책 전략",
    "menu_regresi" = "회귀 분석 모델",
    "menu_data" = "전체 데이터셋",
    "menu_peluang" = "기회 및 전략",
    "sidebar_course" = "프로그래밍 & 데이터 사이언스",
    "sidebar_group" = "6조",
    "sidebar_panel" = "10개국 패널 데이터 (2010-2019)",
    "box_ring_param" = "분석 파라미터 및 비율",
    "box_ring_bar" = "관광 부하 순위: 거주민 대비 관광객 비율",
    "lbl_select_year" = "분석 연도 선택:",
    "lbl_avg_ratio_year" = "올해의 평균 부하 비율",
    "unit_tourists_per_capita" = "명/주민",
    "desc_avg_ratio" = "10개국 전체의 주민 대비 관광객 평균 비율",
    "subhead_composition" = "관광 균형 구성비",
    "donut_countries_label" = "개국",
    "bar_xaxis_title" = "관광 부하 비율 (관광객 입국 수 / 총 거주 인구)",
    "tt_status" = "상태",
    "tt_ratio" = "부하 비율",
    "tt_total_tourists" = "총 관광객 수",
    "tt_population" = "인구",
    "tt_people" = "명",
    "kpi_total_countries" = "총 관측 국가",
    "kpi_panel_data" = "패널 데이터",
    "kpi_total_countries_sub" = "10개 관측 대상국",
    "kpi_over_tourism" = "오버투어리즘",
    "kpi_over_sub" = "고부하 압력 범주",
    "kpi_under_tourism" = "언더투어리즘",
    "kpi_under_sub" = "성장 잠재력 미흡",
    "kpi_top_burden" = "최고 부하 국가",
    "kpi_top_sub" = "주민 1인당 비율",
    "unit_countries" = "개국",
    "box_tren_cfg" = "추세 구성 설정",
    "box_tren_chart" = "관광 지표 연도별 동향 (2010 - 2019)",
    "lbl_trend_ind" = "주요 지표:",
    "ind_kedatangan" = "관광객 입국 수 (명)",
    "ind_rasio" = "주민 1인당 관광객 비율",
    "ind_kepadatan" = "관광객 밀도 (km²당)",
    "ind_pertumbuhan" = "관광객 증가율 (%)",
    "btn_select_all" = "전체 선택",
    "btn_clear_all" = "선택 해제",
    "lbl_select_countries" = "국가 선택:",
    "trend_xaxis_title" = "연도",
    "empty_trend_title" = "선택된 국가가 없습니다",
    "empty_trend_desc" = "추세 시각화를 보려면 왼쪽 목록에서 최소 1개국 이상을 선택해 주세요.",
    "box_kel_filter" = "목적지 분류 기준",
    "box_kel_table" = "관광 균형 매트릭스",
    "box_kel_recom" = "정책 권고사항 및 전략적 가이드",
    "quadrant_title" = "사분위수 기준치:",
    "quadrant_over_desc" = "관광 비율 및 밀도 ≥ Q3 (상위 75번째 백분위수).",
    "quadrant_under_desc" = "관광 비율 ≤ Q1 (하위 25번째 백분위수) 및 유네스코 유산 ≥ 중앙값.",
    "quadrant_bal_desc" = "극단적 임계치를 벗어난 적정 균형 목적지.",
    "col_country" = "국가",
    "col_ratio" = "주민 대비 관광객 비율",
    "col_density" = "밀도/km²",
    "col_unesco" = "유네스코 유산",
    "col_wef" = "WEF 지수",
    "col_category" = "그룹 분류",
    "cat_over" = "과잉 관광 (오버투어리즘)",
    "cat_balanced" = "균형 상태",
    "cat_under" = "저관광 (언더투어리즘)",
    "recom_over_desc" = "관광 압력이 지역 인프라 및 환경 수용 한계를 초과하고 있습니다.",
    "recom_over_p1" = "시간대별 의무 사전예약제 및 일일 입장 쿼터제를 통한 유입 관리.",
    "recom_over_p2" = "관광 지속가능성 생태세(Eco-tax)의 합리적 도입 및 적용.",
    "recom_over_p3" = "관광 루트 다변화 및 주변 완충 도시로의 방문객 분산 유도.",
    "recom_under_desc" = "우수한 유네스코 문화유산 자원을 보유하고 있으나 수용력이 미흡합니다.",
    "recom_under_p1" = "고유 문화유산 스토리를 활용한 국제 관광 마케팅 및 홍보 강화.",
    "recom_under_p2" = "직항 항공 노선 확충 및 지역 간 광역 교통 인프라 개선.",
    "recom_under_p3" = "관광 편의시설 리모델링 및 환대 서비스 품질 표준화.",
    "recom_bal_desc" = "관광객 방문 규모가 수용 가능한 균형 범위를 유지하고 있습니다.",
    "recom_bal_p1" = "관광 트렌드 정기 모니터링을 통한 안정적 균형 유지.",
    "recom_bal_p2" = "계절별 급격한 방문객 급증에 따른 과밀 위험 사전 예방.",
    "recom_bal_p3" = "평균 체류 기간 연장 및 1인당 관광 소비 증대에 주력.",
    "recom_identified" = "해당 국가:",
    "empty_recom_cat" = "선택한 연도에 이 카테고리에 속하는 국가가 없습니다.",
    "box_reg_spec" = "모델 사양 설정",
    "box_reg_chart" = "상관관계 및 선형 회귀 적합선",
    "lbl_reg_x" = "설명 변수 (X):",
    "reg_x_pdb" = "1인당 GDP (USD)",
    "reg_x_penerbangan" = "항공 여객 운송량",
    "reg_x_wef" = "관광 경쟁력 지수 (WEF)",
    "reg_x_unesco" = "유네스코 세계유산 수",
    "reg_x_co2" = "CO2 배출량 (메트릭 톤)",
    "label_reg_log" = "로그 변환 적용 (Log-Log 모델)",
    "reg_dep_title" = "종속 변수 (Y):",
    "reg_dep_desc" = "주민 1인당 관광객 비율. 로그 변환을 통해 퍼센트 탄력성을 추정합니다.",
    "reg_r2_title" = "결정계수 (R²)",
    "reg_r2_strong" = "강한 설명력",
    "reg_r2_mod" = "중간 수준",
    "reg_r2_weak" = "낮은 설명력",
    "reg_sig_title" = "통계적 유의성",
    "reg_sig_yes" = "유의함 (p < 0.05)",
    "reg_sig_no" = "유의하지 않음 (p ≥ 0.05)",
    "reg_slope_title" = "영향 방향 (기울기)",
    "reg_slope_pos" = "양의 관계 (+)",
    "reg_slope_neg" = "음의 관계 (-)",
    "reg_ci_label" = "95% 신뢰구간",
    "reg_line_label" = "선형 회귀선",
    "reg_summary_toggle" = "R 모델 통계 요약 (LM 출력) 전체 보기",
    "box_data" = "관광 및 개발 지표 데이터셋",
    "data_subtitle" = "10개국의 10개년(2010 - 2019) 패널 데이터셋.",
    "btn_download_csv" = "CSV 다운로드",
    "dt_search" = "검색:",
    "dt_length" = "_MENU_개씩 보기",
    "dt_info" = "전체 _TOTAL_개 중 _START_~_END_ 표시",
    "dt_prev" = "이전",
    "dt_next" = "다음",
    "dt_empty" = "데이터가 없습니다",
    "menu_bisnis"    = "비즈니스 기회 및 전략",
    "box_bis_filter" = "분석 필터",
    "box_bis_content"= "카테고리별 기회 및 전략 분석",
    "bis_dest_label" = "관련 여행지:",
    "bis_no_dest"    = "이 카테고리에는 여행지가 없습니다.",
    "bis_title_peluang"= "비즈니스 기회",
    "bis_title_strategi"= "실행 전략",
    "bis_over_intro" = "높은 관광 압력은 프리미엄 비즈니스 및 방문객 유입 관리의 기회를 제공합니다.",
    "bis_over_p1"    = "방문 관리 서비스: 디지털 예약 시스템, 정원제 및 대기열 관리.",
    "bis_over_p2"    = "대체 관광 상품: 비수기 패키지 및 인근 완충 여행지.",
    "bis_over_p3"    = "제한된 수용 인원 프리미엄 서비스: 프라이빗 투어, 전용 에코 롯지.",
    "bis_over_s1"    = "지방 정부와 통합 디지털 예약 플랫폼 구축.",
    "bis_over_s2"    = "방문객 분산을 위한 2차 여행지 연계 패키지 개발.",
    "bis_over_s3"    = "지역 여행사에 친환경 관광세 컨설팅 제공.",
    "bis_under_intro"= "문화유산 잠재력은 높으나 관광객 유입은 여전히 저조합니다.",
    "bis_under_p1"   = "미개척지의 정통 문화유산 관광 패키지.",
    "bis_under_p2"   = "호스피탈리티 인프라 투자: 부티크 호텔, 고급 현지 레스토랑.",
    "bis_under_p3"   = "디지털 콘텐츠 및 여행 인플루언서를 활용한 새로운 여행지 브랜딩.",
    "bis_under_s1"   = "유네스코 및 지역 고유성을 기반으로 한 스토리텔링 콘텐츠 제작.",
    "bis_under_s2"   = "새로운 직항 노선 개설을 위한 항공사 제휴.",
    "bis_under_s3"   = "신규 패키지를 출시하는 여행사를 위한 인센티브 프로그램 마련.",
    "bis_bal_intro"  = "균형 잡힌 수용 능력은 지속 가능한 성장을 위한 공간을 만듭니다.",
    "bis_bal_p1"     = "관광객 1인당 수익성 개선: 프리미엄 패키지 및 액티비티 업셀링.",
    "bis_bal_p2"     = "관광 상품 다변화: 미식, 웰니스, 가벼운 어드벤처.",
    "bis_bal_p3"     = "재방문을 촉진하기 위한 관광객 로열티 플랫폼.",
    "bis_bal_s1"     = "수요 급증을 예측하기 위한 실시간 모니터링 시스템 구축.",
    "bis_bal_s2"     = "평균 체류 기간 연장 및 여행당 지출 증대에 집중.",
    "bis_bal_s3"     = "관광 경제를 뒷받침하는 지역 중소기업 생태계 강화."
  ),
  "zh_cn" = list(
    "menu_ringkasan" = "概览与承载负荷",
    "menu_tren" = "多年历史趋势",
    "menu_kelompok" = "分组与政策策略",
    "menu_regresi" = "回归分析模型",
    "menu_data" = "完整数据集",
    "menu_peluang" = "机遇与战略",
    "sidebar_course" = "数据科学与编程",
    "sidebar_group" = "第6小组",
    "sidebar_panel" = "10国面板数据 (2010-2019)",
    "box_ring_param" = "分析参数与结构比例",
    "box_ring_bar" = "旅游承载负荷排名：常住人口人均接待游客数",
    "lbl_select_year" = "选择分析年份:",
    "lbl_avg_ratio_year" = "本年度平均负荷比率",
    "unit_tourists_per_capita" = "人次/居民",
    "desc_avg_ratio" = "10个样本国家常住人口人均游客接待比例",
    "subhead_composition" = "旅游平衡状态分布比例",
    "donut_countries_label" = "个国家",
    "bar_xaxis_title" = "旅游承载负荷比率（游客到访人次 / 常住人口总数）",
    "tt_status" = "分类状态",
    "tt_ratio" = "承载比率",
    "tt_total_tourists" = "游客总人次",
    "tt_population" = "常住人口",
    "tt_people" = "人",
    "kpi_total_countries" = "样本国家总数",
    "kpi_panel_data" = "面板数据",
    "kpi_total_countries_sub" = "10个观测国家",
    "kpi_over_tourism" = "过度旅游",
    "kpi_over_sub" = "高承载负荷类别",
    "kpi_under_tourism" = "客流不足",
    "kpi_under_sub" = "发展潜力未充分释放",
    "kpi_top_burden" = "最高负荷国家",
    "kpi_top_sub" = "居民人均游客数",
    "unit_countries" = "个国家",
    "box_tren_cfg" = "趋势指标配置",
    "box_tren_chart" = "旅游历史动态变化 (2010 - 2019)",
    "lbl_trend_ind" = "核心分析指标:",
    "ind_kedatangan" = "入境游客接待量（人次）",
    "ind_rasio" = "居民人均游客比率",
    "ind_kepadatan" = "游客空间密度（人次/km²）",
    "ind_pertumbuhan" = "游客接待增长率（%）",
    "btn_select_all" = "全选",
    "btn_clear_all" = "清除全选",
    "lbl_select_countries" = "国家选择:",
    "trend_xaxis_title" = "年份",
    "empty_trend_title" = "未选择任何国家",
    "empty_trend_desc" = "请在左侧列表中至少勾选一个国家以查看历史趋势图。",
    "box_kel_filter" = "目的地分类标准",
    "box_kel_table" = "目的地平衡状态矩阵",
    "box_kel_recom" = "政策建议与战略导向",
    "quadrant_title" = "四分位阈值判定准则:",
    "quadrant_over_desc" = "游客比率与密度 ≥ 第3四分位数 (前75%分位数)。",
    "quadrant_under_desc" = "游客比率 ≤ 第1四分位数 (后25%分位数) 且 世遗名录数 ≥ 中位数。",
    "quadrant_bal_desc" = "处于极端阈值区间之外的平衡目的地。",
    "col_country" = "国家",
    "col_ratio" = "游客/居民比率",
    "col_density" = "空间密度/km²",
    "col_unesco" = "世遗名录数",
    "col_wef" = "WEF指数",
    "col_category" = "类别归属",
    "cat_over" = "过度旅游",
    "cat_balanced" = "均衡发展",
    "cat_under" = "客流不足",
    "recom_over_desc" = "游客到访压力已超出当地基础设施与生态环境承载力极限。",
    "recom_over_p1" = "实施强制性分时段预约与每日客流上限管控机制。",
    "recom_over_p2" = "推行针对性旅游生态税与可持续发展专项附加费。",
    "recom_over_p3" = "拓展多元游览动线，积极引导游客分流至周边缓冲卫星城。",
    "recom_under_desc" = "拥有高价值的文化/世遗资源禀赋，但游客承载转化率不足。",
    "recom_under_p1" = "强化基于独特文化遗产品牌的国际旅游营销与叙事传播。",
    "recom_under_p2" = "加密直航航线网络，提升跨区域综合交通联通效率。",
    "recom_under_p3" = "升级旅游配套接待设施，树立高水准涉外服务标准。",
    "recom_bal_desc" = "游客接待规模保持在适宜、协调的环境与社会承载区间。",
    "recom_bal_p1" = "健全客流趋势常态化动态监测预警体系以保持稳定。",
    "recom_bal_p2" = "前瞻防范节假日极端季节性高峰，防止区域承载拥堵。",
    "recom_bal_p3" = "重点转向延长游客平均停留天数，提升单客综合消费产出。",
    "recom_identified" = "归属国家名单:",
    "empty_recom_cat" = "所选年份无国家归入该分类类别。",
    "box_reg_spec" = "计量模型设定",
    "box_reg_chart" = "相关性分布与线性回归拟合线",
    "lbl_reg_x" = "解释变量 (X):",
    "reg_x_pdb" = "人均GDP（美元）",
    "reg_x_penerbangan" = "民航旅客周转总量",
    "reg_x_wef" = "世界经济论坛旅游竞争力指数（WEF）",
    "reg_x_unesco" = "联合国教科文组织世遗总数",
    "reg_x_co2" = "碳排放总量（公吨）",
    "label_reg_log" = "对数变换（双对数 Log-Log 模型）",
    "reg_dep_title" = "被解释变量 (Y):",
    "reg_dep_desc" = "常住人口人均游客比率。对数变换用于估算百分比弹性系数。",
    "reg_r2_title" = "拟合优度判定系数 (R²)",
    "reg_r2_strong" = "拟合度强",
    "reg_r2_mod" = "拟合度中等",
    "reg_r2_weak" = "拟合度较弱",
    "reg_sig_title" = "统计显著性",
    "reg_sig_yes" = "显著 (p < 0.05)",
    "reg_sig_no" = "不显著 (p ≥ 0.05)",
    "reg_slope_title" = "影响方向（回归斜率）",
    "reg_slope_pos" = "正向影响 (+)",
    "reg_slope_neg" = "负向影响 (-)",
    "reg_ci_label" = "95%置信区间",
    "reg_line_label" = "线性回归拟合线",
    "reg_summary_toggle" = "查看完整 R 回归模型统计摘要 (LM Summary)",
    "box_data" = "跨国旅游与经济发展面板数据集",
    "data_subtitle" = "覆盖10个国家跨越10年（2010 - 2019）的宏观面板数据。",
    "btn_download_csv" = "导出 CSV 文件",
    "dt_search" = "搜索:",
    "dt_length" = "显示 _MENU_ 项",
    "dt_info" = "显示第 _START_ 至 _END_ 项结果，共 _TOTAL_ 项",
    "dt_prev" = "上页",
    "dt_next" = "下页",
    "dt_empty" = "表中无有效数据记录",
    "menu_bisnis"    = "商业机遇与战略",
    "box_bis_filter" = "分析筛选",
    "box_bis_content"= "按类别分析机遇与执行战略",
    "bis_dest_label" = "相关目的地：",
    "bis_no_dest"    = "该分类下暂无目的地。",
    "bis_title_peluang"= "商业机遇",
    "bis_title_strategi"= "执行战略",
    "bis_over_intro" = "高客流压力孕育高端定制与人流精准管理的商机。",
    "bis_over_p1"    = "客流管理服务：数字预约系统、分时配额与排队优化。",
    "bis_over_p2"    = "错峰替代产品：淡季专属包价与周边卫星缓冲目的地。",
    "bis_over_p3"    = "限额高端体验：私人定制深度游、独家精品生态营地。",
    "bis_over_s1"    = "与地方旅游局共建一体化数字预约中台。",
    "bis_over_s2"    = "开发周边次级目的地联动打包产品以分流客群。",
    "bis_over_s3"    = "为当地地接社提供生态补偿税与可持续运营咨询。",
    "bis_under_intro"= "文旅遗存富集，但游客承载转化率仍有巨大挖掘空间。",
    "bis_under_p1"   = "小众秘境深度人文与原生态非遗文旅路线。",
    "bis_under_p2"   = "精品接待设施投资：特色精品民宿、本土高端餐饮。",
    "bis_under_p3"   = "借助数智内容与旅行达人打造新兴目的地IP。",
    "bis_under_s1"   = "提炼联合国教科文组织(UNESCO)背书的深度叙事内容。",
    "bis_under_s2"   = "联合航司开拓直航或包机航线降低通达门槛。",
    "bis_under_s3"   = "设立专项奖励基金扶持开拓新线路的品牌旅行社。",
    "bis_bal_intro"  = "供需均衡状态构筑了高质量长效发展的坚实土壤。",
    "bis_bal_p1"     = "提升单客客单价(Yield)：高端升级包与在地体验二销。",
    "bis_bal_p2"     = "丰富旅游业态供给：沉浸美食、康养度假、轻户外研学。",
    "bis_bal_p3"     = "构建客群会员忠诚度体系以激发二次复游率。",
    "bis_bal_s1"     = "建立客流波动实时预警系统，防范突发性过载。",
    "bis_bal_s2"     = "主攻延长人均过夜天数(LOS)与单次行程总消费。",
    "bis_bal_s3"     = "赋能当地特色中小微商户，夯实协同文旅生态圈。"
  ),
  "zh_tw" = list(
    "menu_ringkasan" = "概覽與承載負荷",
    "menu_tren" = "多年歷史趨勢",
    "menu_kelompok" = "分組與政策策略",
    "menu_regresi" = "迴歸分析模型",
    "menu_data" = "完整數據集",
    "menu_peluang" = "機遇與戰略",
    "sidebar_course" = "數據科學與程式設計",
    "sidebar_group" = "第6組",
    "sidebar_panel" = "10國面板數據 (2010-2019)",
    "box_ring_param" = "分析參數與結構比例",
    "box_ring_bar" = "旅遊承載負荷排名：常住人口人均接待遊客人數",
    "lbl_select_year" = "選擇分析年份:",
    "lbl_avg_ratio_year" = "本年度平均負荷比率",
    "unit_tourists_per_capita" = "人次/居民",
    "desc_avg_ratio" = "10個樣本國家常住人口人均遊客接待比例",
    "subhead_composition" = "旅遊平衡狀態分佈比例",
    "donut_countries_label" = "個國家",
    "bar_xaxis_title" = "旅遊承載負荷比率（遊客到訪人次 / 常住人口總數）",
    "tt_status" = "分類狀態",
    "tt_ratio" = "承載比率",
    "tt_total_tourists" = "遊客總人次",
    "tt_population" = "常住人口",
    "tt_people" = "人",
    "kpi_total_countries" = "樣本國家總數",
    "kpi_panel_data" = "面板數據",
    "kpi_total_countries_sub" = "10個觀測國家",
    "kpi_over_tourism" = "過度旅遊",
    "kpi_over_sub" = "高承載負荷類別",
    "kpi_under_tourism" = "客流不足",
    "kpi_under_sub" = "發展潛力未充分釋放",
    "kpi_top_burden" = "最高負荷國家",
    "kpi_top_sub" = "居民人均遊客數",
    "unit_countries" = "個國家",
    "box_tren_cfg" = "趨勢指標配置",
    "box_tren_chart" = "旅遊歷史動態變化 (2010 - 2019)",
    "lbl_trend_ind" = "核心分析指標:",
    "ind_kedatangan" = "入境遊客接待量（人次）",
    "ind_rasio" = "居民人均遊客比率",
    "ind_kepadatan" = "遊客空間密度（人次/km²）",
    "ind_pertumbuhan" = "遊客接待增長率（%）",
    "btn_select_all" = "全選",
    "btn_clear_all" = "清除全選",
    "lbl_select_countries" = "國家選擇:",
    "trend_xaxis_title" = "年份",
    "empty_trend_title" = "未選擇任何國家",
    "empty_trend_desc" = "請在左側列表中至少勾選一個國家以檢視歷史趨勢圖。",
    "box_kel_filter" = "目的地分類標準",
    "box_kel_table" = "目的地平衡狀態矩陣",
    "box_kel_recom" = "政策建議與戰略導向",
    "quadrant_title" = "四分位閾值判定準則:",
    "quadrant_over_desc" = "遊客比率與密度 ≥ 第3四分位數 (前75%分位數)。",
    "quadrant_under_desc" = "遊客比率 ≤ 第1四分位數 (後25%分位數) 且 世遺名錄數 ≥ 中位數。",
    "quadrant_bal_desc" = "處於極端閾值區間之外的平衡目的地。",
    "col_country" = "國家",
    "col_ratio" = "遊客/居民比率",
    "col_density" = "空間密度/km²",
    "col_unesco" = "世遺名錄數",
    "col_wef" = "WEF指數",
    "col_category" = "類別歸屬",
    "cat_over" = "過度旅遊",
    "cat_balanced" = "均衡發展",
    "cat_under" = "客流不足",
    "recom_over_desc" = "遊客到訪壓力已超出當地基礎設施與生態環境承載力極限。",
    "recom_over_p1" = "實施強制性分時段預約與每日客流上限管控機制。",
    "recom_over_p2" = "推行針對性旅遊生態稅與可持續發展專項附加費。",
    "recom_over_p3" = "拓展多元遊覽動線，積極引導遊客分流至周邊緩衝衛星城。",
    "recom_under_desc" = "擁有高價值的文化/世遺資源稟賦，但遊客承載轉化率不足。",
    "recom_under_p1" = "強化基於獨特文化遺產品牌的國際旅遊行銷與敘事傳播。",
    "recom_under_p2" = "加密直航航線網絡，提升跨區域綜合交通聯通效率。",
    "recom_under_p3" = "升級旅遊配套接待設施，樹立高水準涉外服務標準。",
    "recom_bal_desc" = "遊客接待規模保持在適宜、協調的環境與社會承載區間。",
    "recom_bal_p1" = "健全客流趨勢常態化動態監測預警體系以保持穩定。",
    "recom_bal_p2" = "前瞻防範節假日極端季節性高峰，防止區域承載擁擠。",
    "recom_bal_p3" = "重點轉向延長遊客平均停留天數，提升單客綜合消費產出。",
    "recom_identified" = "歸屬國家名單:",
    "empty_recom_cat" = "所選年份無國家歸入該分類類別。",
    "box_reg_spec" = "計量模型設定",
    "box_reg_chart" = "相關性分佈與線性迴歸擬合線",
    "lbl_reg_x" = "解釋變數 (X):",
    "reg_x_pdb" = "人均GDP（美元）",
    "reg_x_penerbangan" = "民航旅客週轉總量",
    "reg_x_wef" = "世界經濟論壇旅遊競爭力指數（WEF）",
    "reg_x_unesco" = "聯合國教科文組織世遺總數",
    "reg_x_co2" = "碳排放總量（公噸）",
    "label_reg_log" = "對數變換（雙對數 Log-Log 模型）",
    "reg_dep_title" = "被解釋變數 (Y):",
    "reg_dep_desc" = "常住人口人均遊客比率。對數變換用於估算百分比彈性係數。",
    "reg_r2_title" = "擬合優度判定係數 (R²)",
    "reg_r2_strong" = "擬合度強",
    "reg_r2_mod" = "擬合度中等",
    "reg_r2_weak" = "擬合度較弱",
    "reg_sig_title" = "統計顯著性",
    "reg_sig_yes" = "顯著 (p < 0.05)",
    "reg_sig_no" = "不顯著 (p ≥ 0.05)",
    "reg_slope_title" = "影響方向（迴歸斜率）",
    "reg_slope_pos" = "正向影響 (+)",
    "reg_slope_neg" = "負向影響 (-)",
    "reg_ci_label" = "95%信賴區間",
    "reg_line_label" = "線性迴歸擬合線",
    "reg_summary_toggle" = "檢視完整 R 迴歸模型統計摘要 (LM Summary)",
    "box_data" = "跨國旅遊與經濟發展面板數據集",
    "data_subtitle" = "覆蓋10個國家跨越10年（2010 - 2019）的宏觀面板數據。",
    "btn_download_csv" = "匯出 CSV 檔案",
    "dt_search" = "搜尋:",
    "dt_length" = "顯示 _MENU_ 項",
    "dt_info" = "顯示第 _START_ 至 _END_ 項結果，共 _TOTAL_ 項",
    "dt_prev" = "上頁",
    "dt_next" = "下頁",
    "dt_empty" = "表中無有效數據記錄",
    "menu_bisnis"    = "商業機遇與戰略",
    "box_bis_filter" = "分析篩選",
    "box_bis_content"= "按類別分析機遇與執行戰略",
    "bis_dest_label" = "相關目的地：",
    "bis_no_dest"    = "該分類下暫無目的地。",
    "bis_title_peluang"= "商業機遇",
    "bis_title_strategi"= "執行戰略",
    "bis_over_intro" = "高客流壓力孕育高端定制與人流精準管理的商機。",
    "bis_over_p1"    = "客流管理服務：數位預約系統、分時配額與排隊優化。",
    "bis_over_p2"    = "錯峰替代產品：淡季專屬包價與周邊衛星緩衝目的地。",
    "bis_over_p3"    = "限額高端體驗：私人定制深度遊、獨家精品生態營地。",
    "bis_over_s1"    = "與地方旅遊局共建一體化數位預約中台。",
    "bis_over_s2"    = "開發周邊次級目的地聯動打包產品以分流客群。",
    "bis_over_s3"    = "為當地地接社提供生態補償稅與可持續運營諮詢。",
    "bis_under_intro"= "文旅遺存富集，但遊客承載轉化率仍有巨大挖掘空間。",
    "bis_under_p1"   = "小眾秘境深度人文與原生態非遺文旅路線。",
    "bis_under_p2"   = "精品接待設施投資：特色精品民宿、本土高端餐飲。",
    "bis_under_p3"   = "借助數智內容與旅行達人打造新興目的地IP。",
    "bis_under_s1"   = "提煉聯合國教科文組織(UNESCO)背書的深度敘事內容。",
    "bis_under_s2"   = "聯合航司開拓直航或包機航線降低通達門檻。",
    "bis_under_s3"   = "設立專項獎勵基金扶持開拓新線路的品牌旅行社。",
    "bis_bal_intro"  = "供需均衡狀態構築了高質量長效發展的堅實土壤。",
    "bis_bal_p1"     = "提升單客客單價(Yield)：高端升級包與在地體驗二銷。",
    "bis_bal_p2"     = "豐富旅遊業態供給：沉浸美食、康養度假、輕戶外研學。",
    "bis_bal_p3"     = "構建客群會員忠誠度體系以激發二次復遊率。",
    "bis_bal_s1"     = "建立客流波動實時預警系統，防範突發性過載。",
    "bis_bal_s2"     = "主攻延長人均過夜天數(LOS)與單次行程總消費。",
    "bis_bal_s3"     = "賦能當地特色中小微商戶，夯實協同文旅生態圈。"
  ),
  "ru" = list(
    "menu_ringkasan" = "Обзор и нагрузка",
    "menu_tren" = "Многолетние тренды",
    "menu_kelompok" = "Группы и стратегии",
    "menu_regresi" = "Регрессионная модель",
    "menu_data" = "Полный датасет",
    "menu_peluang" = "Возможности и стратегия",
    "sidebar_course" = "Программирование и Data Science",
    "sidebar_group" = "Группа 6",
    "sidebar_panel" = "10 панельных стран (2010-2019)",
    "box_ring_param" = "Параметры и пропорции",
    "box_ring_bar" = "Рейтинг туристической нагрузки: туристов на жителя",
    "lbl_select_year" = "Выберите год анализа:",
    "lbl_avg_ratio_year" = "СРЕДНИЙ КОЭФФИЦИЕНТ В ЭТОМ ГОДУ",
    "unit_tourists_per_capita" = "туристов/чел.",
    "desc_avg_ratio" = "Туристов на жителя по всем 10 странам",
    "subhead_composition" = "Структура туристического баланса",
    "donut_countries_label" = "стран",
    "bar_xaxis_title" = "Коэффициент туристической нагрузки (прибытия / постоянное население)",
    "tt_status" = "Категория",
    "tt_ratio" = "Коэффициент нагрузки",
    "tt_total_tourists" = "Всего туристов",
    "tt_population" = "Население",
    "tt_people" = "чел.",
    "kpi_total_countries" = "Всего стран",
    "kpi_panel_data" = "Панельные данные",
    "kpi_total_countries_sub" = "10 стран наблюдения",
    "kpi_over_tourism" = "Овертуризм",
    "kpi_over_sub" = "Категория высокой нагрузки",
    "kpi_under_tourism" = "Недотуризм",
    "kpi_under_sub" = "Неиспользованный потенциал",
    "kpi_top_burden" = "Максимальная нагрузка",
    "kpi_top_sub" = "Туристов на жителя",
    "unit_countries" = "стран",
    "box_tren_cfg" = "Конфигурация трендов",
    "box_tren_chart" = "Историческая динамика туризма (2010 - 2019)",
    "lbl_trend_ind" = "Ключевой показатель:",
    "ind_kedatangan" = "Прибытия туристов (чел.)",
    "ind_rasio" = "Коэффициент туристов на жителя",
    "ind_kepadatan" = "Плотность туристов (на км²)",
    "ind_pertumbuhan" = "Прирост турпотока (%)",
    "btn_select_all" = "Выбрать все",
    "btn_clear_all" = "Снять все",
    "lbl_select_countries" = "Выбор стран:",
    "trend_xaxis_title" = "Год",
    "empty_trend_title" = "Страны не выбраны",
    "empty_trend_desc" = "Пожалуйста, выберите хотя бы одну страну в списке слева для отображения трендов.",
    "box_kel_filter" = "Классификация направлений",
    "box_kel_table" = "Матрица баланса дестинаций",
    "box_kel_recom" = "Политические рекомендации и стратегии",
    "quadrant_title" = "Пороговые значения квартилей:",
    "quadrant_over_desc" = "Коэффициент и плотность туристов ≥ Q3 (75-й процентиль).",
    "quadrant_under_desc" = "Коэффициент туристов ≤ Q1 (25-й процентиль) и объекты ЮНЕСКО ≥ медианы.",
    "quadrant_bal_desc" = "Дестинации вне экстремальных пороговых значений.",
    "col_country" = "Страна",
    "col_ratio" = "Коэффициент турист/житель",
    "col_density" = "Плотность/км²",
    "col_unesco" = "Объекты ЮНЕСКО",
    "col_wef" = "Индекс WEF",
    "col_category" = "Категория",
    "cat_over" = "Овертуризм",
    "cat_balanced" = "Сбалансированный",
    "cat_under" = "Недотуризм",
    "recom_over_desc" = "Давление турпотока превышает пропускную способность местной инфраструктуры и экосистем.",
    "recom_over_p1" = "Регулировать поток через обязательное бронирование слотов и дневные лимиты.",
    "recom_over_p2" = "Ввести соразмерные экологические туристические сборы и налоги на устойчивость.",
    "recom_over_p3" = "Диверсифицировать маршруты и перенаправлять туристов в буферные города.",
    "recom_under_desc" = "Высокий потенциал наследия ЮНЕСКО при субоптимальном притоке туристов.",
    "recom_under_p1" = "Усилить международный маркетинг с опорой на уникальное культурное наследие.",
    "recom_under_p2" = "Расширять прямое авиасообщение и межрегиональную транспортную доступность.",
    "recom_under_p3" = "Модернизировать сервисную инфраструктуру и стандарты гостеприимства.",
    "recom_bal_desc" = "Объем посещений находится в пределах устойчивой пропускной способности.",
    "recom_bal_p1" = "Поддерживать баланс с помощью постоянного мониторинга динамики посещений.",
    "recom_bal_p2" = "Заранее прогнозировать сезонные пики во избежание перегрузки территорий.",
    "recom_bal_p3" = "Ориентироваться на увеличение длительности пребывания и доходов на туриста.",
    "recom_identified" = "Идентифицированные страны:",
    "empty_recom_cat" = "В выбранном году нет стран в этой категории.",
    "box_reg_spec" = "Спецификация модели",
    "box_reg_chart" = "Взаимосвязь и линия линейной регрессии",
    "lbl_reg_x" = "Объясняющая переменная (X):",
    "reg_x_pdb" = "ВВП на душу населения (USD)",
    "reg_x_penerbangan" = "Пассажиропоток авиаперевозок",
    "reg_x_wef" = "Индекс конкурентоспособности туризма (WEF)",
    "reg_x_unesco" = "Объекты всемирного наследия ЮНЕСКО",
    "reg_x_co2" = "Выбросы CO2 (метрические тонны)",
    "label_reg_log" = "Логарифмическая трансформация (модель Log-Log)",
    "reg_dep_title" = "Зависимая переменная (Y):",
    "reg_dep_desc" = "Коэффициент туристов на жителя. Лог-трансформация оценивает процентную эластичность.",
    "reg_r2_title" = "Коэффициент детерминации (R²)",
    "reg_r2_strong" = "Высокий",
    "reg_r2_mod" = "Умеренный",
    "reg_r2_weak" = "Слабый",
    "reg_sig_title" = "Статистическая значимость",
    "reg_sig_yes" = "Значимо (p < 0.05)",
    "reg_sig_no" = "Незначимо (p ≥ 0.05)",
    "reg_slope_title" = "Направление эффекта (наклон)",
    "reg_slope_pos" = "Положительный (+)",
    "reg_slope_neg" = "Отрицательный (-)",
    "reg_ci_label" = "95% дов. интервал",
    "reg_line_label" = "Линейная регрессия",
    "reg_summary_toggle" = "Показать полную сводку модели R (LM Summary)",
    "box_data" = "Датасет показателей туризма и развития",
    "data_subtitle" = "Панельные данные 10 стран за 10 лет (2010 - 2019).",
    "btn_download_csv" = "Скачать CSV",
    "dt_search" = "Поиск:",
    "dt_length" = "Показать _MENU_ записей",
    "dt_info" = "Записи с _START_ по _END_ из _TOTAL_",
    "dt_prev" = "Пред.",
    "dt_next" = "След.",
    "dt_empty" = "Нет данных в таблице",
    "menu_bisnis"    = "Бизнес-возможности и стратегия",
    "box_bis_filter" = "Фильтр анализа",
    "box_bis_content"= "Анализ возможностей и стратегий по категориям",
    "bis_dest_label" = "Связанные направления:",
    "bis_no_dest"    = "В этой категории нет направлений.",
    "bis_title_peluang"= "Бизнес-возможности",
    "bis_title_strategi"= "Стратегия реализации",
    "bis_over_intro" = "Высокое туристическое давление открывает ниши премиум-бизнеса и управления турпотоками.",
    "bis_over_p1"    = "Сервисы управления визитами: системы цифрового бронирования, квоты и очереди.",
    "bis_over_p2"    = "Альтернативные турпродукты: пакеты в межсезонье и соседние буферные локации.",
    "bis_over_p3"    = "Премиум-услуги ограниченной вместимости: приватные туры, эксклюзивные эко-лоджи.",
    "bis_over_s1"    = "Создание единой платформы цифрового бронирования с местными властями.",
    "bis_over_s2"    = "Разработка комплексных туров по вторичным направлениям для распределения потока.",
    "bis_over_s3"    = "Консалтинг по эко-сборам для местных туроператоров.",
    "bis_under_intro"= "Высокий потенциал культурного наследия при все еще низком турпотоке.",
    "bis_under_p1"   = "Аутентичные историко-культурные туры по нетронутым локациям.",
    "bis_under_p2"   = "Инвестиции в инфраструктуру гостеприимства: бутик-отели, авторские рестораны.",
    "bis_under_p3"   = "Брендинг новых дестинаций через цифровой контент и тревел-блогеров.",
    "bis_under_s1"   = "Создание сторителлинга на основе объектов ЮНЕСКО и локальной самобытности.",
    "bis_under_s2"   = "Партнерство с авиакомпаниями для открытия новых прямых рейсов.",
    "bis_under_s3"   = "Программы стимулирования туроператоров, открывающих новые маршруты.",
    "bis_bal_intro"  = "Сбалансированная нагрузка формирует пространство для устойчивого роста.",
    "bis_bal_p1"     = "Повышение доходности на туриста: премиум-пакеты и допродажи активностей.",
    "bis_bal_p2"     = "Диверсификация турпродуктов: гастрономия, велнес, мягкий авантюрный туризм.",
    "bis_bal_p3"     = "Программы лояльности для стимулирования повторных визитов.",
    "bis_bal_s1"     = "Внедрение систем мониторинга в реальном времени для прогноза пиковых нагрузок.",
    "bis_bal_s2"     = "Фокус на увеличении средней продолжительности пребывания и трат за поездку.",
    "bis_bal_s3"     = "Усиление экосистемы местного МСБ как драйвера туристической экономики."
  ),
  "nl" = list(
    "menu_ringkasan" = "Overzicht & Belasting",
    "menu_tren" = "Meerjarige Trends",
    "menu_kelompok" = "Groepen & Strategieën",
    "menu_regresi" = "Regressiemodel",
    "menu_data" = "Volledige Dataset",
    "menu_peluang" = "Kansen & Strategie",
    "sidebar_course" = "Programmeren & Data Science",
    "sidebar_group" = "Groep 6",
    "sidebar_panel" = "10 Panellanden (2010-2019)",
    "box_ring_param" = "Parameters & Verhoudingen",
    "box_ring_bar" = "Toerismedruk Ranking: Toeristen per Inwoner",
    "lbl_select_year" = "Selecteer Analysejaar:",
    "lbl_avg_ratio_year" = "GEMIDDELDE RATIO DIT JAAR",
    "unit_tourists_per_capita" = "toeristen/inw.",
    "desc_avg_ratio" = "Toeristen per inwoner in alle 10 landen",
    "subhead_composition" = "Samenstelling Toerisme-evenwicht",
    "donut_countries_label" = "Landen",
    "bar_xaxis_title" = "Toerismedruk Ratio (Aankomsten / Totale Inwonerspopulatie)",
    "tt_status" = "Status",
    "tt_ratio" = "Drukratio",
    "tt_total_tourists" = "Totaal Toeristen",
    "tt_population" = "Bevolking",
    "tt_people" = "personen",
    "kpi_total_countries" = "Totaal Landen",
    "kpi_panel_data" = "Paneldata",
    "kpi_total_countries_sub" = "10 Observatielanden",
    "kpi_over_tourism" = "Overtoerisme",
    "kpi_over_sub" = "Categorie hoge belasting",
    "kpi_under_tourism" = "Ondertoerisme",
    "kpi_under_sub" = "Onbenut potentieel",
    "kpi_top_burden" = "Hoogste Belasting",
    "kpi_top_sub" = "Toeristen per inwoner",
    "unit_countries" = "Landen",
    "box_tren_cfg" = "Trendconfiguratie",
    "box_tren_chart" = "Historische Toerismedynamiek (2010 - 2019)",
    "lbl_trend_ind" = "Hoofdindicator:",
    "ind_kedatangan" = "Toeristenaankomsten (personen)",
    "ind_rasio" = "Ratio toeristen per inwoner",
    "ind_kepadatan" = "Toeristendichtheid (per km²)",
    "ind_pertumbuhan" = "Toeristengroei (%)",
    "btn_select_all" = "Alles Selecteren",
    "btn_clear_all" = "Alles Wissen",
    "lbl_select_countries" = "Landenselectie:",
    "trend_xaxis_title" = "Jaar",
    "empty_trend_title" = "Geen Landen Geselecteerd",
    "empty_trend_desc" = "Selecteer minimaal één land in de lijst aan de linkerkant om historische trends te bekijken.",
    "box_kel_filter" = "Bestemmingsclassificatie",
    "box_kel_table" = "Bestemmingsbalansmatrix",
    "box_kel_recom" = "Beleidsaanbevelingen & Strategische Richtlijnen",
    "quadrant_title" = "Kwadrantdrempelwaarden:",
    "quadrant_over_desc" = "Toeristenratio & -dichtheid ≥ Q3 (75e percentiel).",
    "quadrant_under_desc" = "Toeristenratio ≤ Q1 (25e percentiel) en UNESCO-locaties ≥ Mediaan.",
    "quadrant_bal_desc" = "Bestemmingen buiten de extreme drempelwaarden.",
    "col_country" = "Land",
    "col_ratio" = "Ratio Toerist/Inw.",
    "col_density" = "Dichtheid/km²",
    "col_unesco" = "UNESCO-locaties",
    "col_wef" = "WEF-index",
    "col_category" = "Categorie",
    "cat_over" = "Overtoerisme",
    "cat_balanced" = "Evenwichtig",
    "cat_under" = "Ondertoerisme",
    "recom_over_desc" = "Toeristendruk overschrijdt de draagkracht van lokale infrastructuur en ecosystemen.",
    "recom_over_p1" = "Beheer bezoekersstromen met verplichte tijdslotreserveringen en dagelijkse quota.",
    "recom_over_p2" = "Voer gerichte ecologische toeristenbelastingen en duurzaamheidsheffingen in.",
    "recom_over_p3" = "Diversifieer reisroutes en leid bezoekers naar omliggende bufferbestemmingen.",
    "recom_under_desc" = "Hoge culturele en UNESCO-erfgoedwaarde maar suboptimale bezoekersopname.",
    "recom_under_p1" = "Versterk internationale marketing verankerd in uniek cultureel erfgoed.",
    "recom_under_p2" = "Breid directe vliegverbindingen en regionaal transportnetwerk uit.",
    "recom_under_p3" = "Verbeter toeristische voorzieningen en gastvrijheidsnormen.",
    "recom_bal_desc" = "Bezoekersaantallen bevinden zich binnen duurzame en harmonieuze capaciteitsgrenzen.",
    "recom_bal_p1" = "Behoud evenwicht door continue monitoring van bezoekerstrends.",
    "recom_bal_p2" = "Anticipeer op seizoensgebonden piekbelastingen om congestie te voorkomen.",
    "recom_bal_p3" = "Focus op het verlengen van de verblijfsduur en het verhogen van de besteding per gast.",
    "recom_identified" = "Geïdentificeerde Landen:",
    "empty_recom_cat" = "Geen landen in deze categorie voor het geselecteerde jaar.",
    "box_reg_spec" = "Modelspecificatie",
    "box_reg_chart" = "Relatie & Lineaire Regressielijn",
    "lbl_reg_x" = "Verklarende Variabele (X):",
    "reg_x_pdb" = "BBP per hoofd (USD)",
    "reg_x_penerbangan" = "Passagiersvolume luchtvaart",
    "reg_x_wef" = "Toerisme Concurrentiekracht Index (WEF)",
    "reg_x_unesco" = "UNESCO Werelderfgoedlocaties",
    "reg_x_co2" = "CO2-uitstoot (metrische tonnen)",
    "label_reg_log" = "Logaritmische Transformatie (Log-Log Model)",
    "reg_dep_title" = "Afhankelijke Variabele (Y):",
    "reg_dep_desc" = "Ratio toeristen per inwoner. Log-transformatie schat de percentage-elasticiteit.",
    "reg_r2_title" = "Determinatiecoëfficiënt (R²)",
    "reg_r2_strong" = "Sterk",
    "reg_r2_mod" = "Matig",
    "reg_r2_weak" = "Zwak",
    "reg_sig_title" = "Statistische Significantie",
    "reg_sig_yes" = "Significant (p < 0.05)",
    "reg_sig_no" = "Niet Significant (p ≥ 0.05)",
    "reg_slope_title" = "Richting van Effect (Helling)",
    "reg_slope_pos" = "Positief (+)",
    "reg_slope_neg" = "Negatief (-)",
    "reg_ci_label" = "95% Betrouwbaarheidsinterval",
    "reg_line_label" = "Lineaire Regressielijn",
    "reg_summary_toggle" = "Toon Volledige R Modelstatistieken (LM Output)",
    "box_data" = "Toerisme- en Ontwikkelingsindicatoren Dataset",
    "data_subtitle" = "Paneldataset van 10 landen over 10 jaar (2010 - 2019).",
    "btn_download_csv" = "Download CSV",
    "dt_search" = "Zoeken:",
    "dt_length" = "Toon _MENU_ rijen",
    "dt_info" = "_START_ tot _END_ van _TOTAL_ rijen weergegeven",
    "dt_prev" = "Vorige",
    "dt_next" = "Volgende",
    "dt_empty" = "Geen gegevens beschikbaar in tabel",
    "menu_bisnis"    = "Zakelijke Kansen & Strategie",
    "box_bis_filter" = "Analysefilter",
    "box_bis_content"= "Kansen- & Strategieanalyse per Categorie",
    "bis_dest_label" = "Gerelateerde Bestemmingen:",
    "bis_no_dest"    = "Geen bestemmingen in deze categorie.",
    "bis_title_peluang"= "Zakelijke Kansen",
    "bis_title_strategi"= "Uitvoeringsstrategie",
    "bis_over_intro" = "Hoge toeristische druk creëert kansen voor premium diensten en stroombeheer.",
    "bis_over_p1"    = "Bezoekersbeheerdiensten: digitale reserveringssystemen, quota en wachtrijbeheer.",
    "bis_over_p2"    = "Alternatieve toeristische producten: dalseizoenpakketten en nabijgelegen bufferzones.",
    "bis_over_p3"    = "Exclusieve diensten met beperkte capaciteit: privérondleidingen, luxe eco-lodges.",
    "bis_over_s1"    = "Bouw een geïntegreerd digitaal boekingsplatform met lokale overheden.",
    "bis_over_s2"    = "Ontwikkel combipakketten naar secundaire bestemmingen om stromen te spreiden.",
    "bis_over_s3"    = "Bied advies over ecotaksen en duurzaamheid aan lokale touroperators.",
    "bis_under_intro"= "Rijk cultureel erfgoed, maar opnamecapaciteit voor toerisme blijft nog onderbenut.",
    "bis_under_p1"   = "Authentieke erfgoed- en cultuurpakketten naar nog onontdekte bestemmingen.",
    "bis_under_p2"   = "Investeringen in gastvrijheidsinfrastructuur: boetiekhotels, hoogwaardige lokale gastronomie.",
    "bis_under_p3"   = "Nieuwe bestemmingsbranding via digitale content en reisinfluencers.",
    "bis_under_s1"   = "Creëer storytelling rondom UNESCO-locaties en lokale authenticiteit.",
    "bis_under_s2"   = "Werk samen met luchtvaartmaatschappijen voor nieuwe directe verbindingen.",
    "bis_under_s3"   = "Stel stimuleringsprogramma's op voor touroperators die nieuwe routes lanceren.",
    "bis_bal_intro"  = "Evenwichtige capaciteit vormt de basis voor duurzame economische groei.",
    "bis_bal_p1"     = "Rendementsverhoging per bezoeker: premiumpakketten en upselling van activiteiten.",
    "bis_bal_p2"     = "Diversificatie van het toeristisch aanbod: culinair, wellness en lichte avonturen.",
    "bis_bal_p3"     = "Loyaliteitsplatformen om herhaalbezoeken te stimuleren.",
    "bis_bal_s1"     = "Ontwikkel realtime monitoringsystemen om pieken tijdig op te vangen.",
    "bis_bal_s2"     = "Focus op verlenging van de verblijfsduur en hogere bestedingen per reis.",
    "bis_bal_s3"     = "Versterk lokale mkb-ecosystemen als pijlers van de toeristische economie."
  ),
  "tr" = list(
    "menu_ringkasan" = "Özet ve Turizm Yükü",
    "menu_tren" = "Çok Yıllı Eğilimler",
    "menu_kelompok" = "Gruplar ve Stratejiler",
    "menu_regresi" = "Regresyon Modeli",
    "menu_data" = "Tam Veri Seti",
    "menu_peluang" = "Fırsatlar ve Strateji",
    "sidebar_course" = "Programlama ve Veri Bilimi",
    "sidebar_group" = "Grup 6",
    "sidebar_panel" = "10 Panel Ülke (2010-2019)",
    "box_ring_param" = "Parametreler ve Oranlar",
    "box_ring_bar" = "Turizm Yükü Sıralaması: Yerleşik Başına Turist",
    "lbl_select_year" = "Analiz Yılını Seçin:",
    "lbl_avg_ratio_year" = "BU YILIN ORTALAMA ORANI",
    "unit_tourists_per_capita" = "turist/kişi",
    "desc_avg_ratio" = "10 ülkenin tamamında yerleşik başına turist oranı",
    "subhead_composition" = "Turizm Dengesi Bileşimi",
    "donut_countries_label" = "Ülke",
    "bar_xaxis_title" = "Turizm Yükü Oranı (Gelen Turistler / Toplam Yerleşik Nüfus)",
    "tt_status" = "Durum",
    "tt_ratio" = "Yük Oranı",
    "tt_total_tourists" = "Toplam Turist",
    "tt_population" = "Nüfus",
    "tt_people" = "kişi",
    "kpi_total_countries" = "Toplam Ülke",
    "kpi_panel_data" = "Panel Veri",
    "kpi_total_countries_sub" = "10 Gözlem Ülkesi",
    "kpi_over_tourism" = "Aşırı Turizm",
    "kpi_over_sub" = "Yüksek yük kategorisi",
    "kpi_under_tourism" = "Düşük Turizm",
    "kpi_under_sub" = "Gelişmeye açık potansiyel",
    "kpi_top_burden" = "En Yüksek Yük",
    "kpi_top_sub" = "Yerleşik başına turist",
    "unit_countries" = "Ülke",
    "box_tren_cfg" = "Eğilim Yapılandırması",
    "box_tren_chart" = "Tarihsel Turizm Dinamikleri (2010 - 2019)",
    "lbl_trend_ind" = "Temel Gösterge:",
    "ind_kedatangan" = "Gelen turist sayısı (kişi)",
    "ind_rasio" = "Yerleşik başına turist oranı",
    "ind_kepadatan" = "Turist yoğunluğu (km² başına)",
    "ind_pertumbuhan" = "Turist artış oranı (%)",
    "btn_select_all" = "Tümünü Seç",
    "btn_clear_all" = "Tümünü Temizle",
    "lbl_select_countries" = "Ülke Seçimi:",
    "trend_xaxis_title" = "Yıl",
    "empty_trend_title" = "Ülke Seçilmedi",
    "empty_trend_desc" = "Tarihsel eğilimleri görüntülemek için lütfen soldaki listeden en az bir ülke seçin.",
    "box_kel_filter" = "Destinasyon Sınıflandırması",
    "box_kel_table" = "Destinasyon Denge Matrisi",
    "box_kel_recom" = "Politika Önerileri ve Stratejik Yönergeler",
    "quadrant_title" = "Çeyreklik Eşik Değerleri:",
    "quadrant_over_desc" = "Turist oranı ve yoğunluğu ≥ Q3 (%75'lik dilim).",
    "quadrant_under_desc" = "Turist oranı ≤ Q1 (%25'lik dilim) ve UNESCO alanları ≥ Medyan.",
    "quadrant_bal_desc" = "Aşırı eşiklerin dışındaki dengeli destinasyonlar.",
    "col_country" = "Ülke",
    "col_ratio" = "Turist/Yerleşik Oranı",
    "col_density" = "Yoğunluk/km²",
    "col_unesco" = "UNESCO Alanları",
    "col_wef" = "WEF Endeksi",
    "col_category" = "Grup",
    "cat_over" = "Aşırı Turizm",
    "cat_balanced" = "Dengeli",
    "cat_under" = "Düşük Turizm",
    "recom_over_desc" = "Turist baskısı yerel altyapı ve ekosistemin taşıma kapasitesini aşmaktadır.",
    "recom_over_p1" = "Zorunlu randevulu rezervasyon sistemi ve günlük ziyaretçi kotası ile akışı kontrol edin.",
    "recom_over_p2" = "Ölçülü turizm eko-vergileri ve sürdürülebilirlik harçları uygulayın.",
    "recom_over_p3" = "Gezi güzergahlarını çeşitlendirerek ziyaretçileri çevre tampon destinasyonlara yönlendirin.",
    "recom_under_desc" = "Yüksek kültürel/UNESCO mirası varlığına rağmen turist çekme kapasitesi optimize edilmemiştir.",
    "recom_under_p1" = "Kültürel miras temelli uluslararası turizm diplomasisini ve tanıtımını güçlendirin.",
    "recom_under_p2" = "Doğrudan uçuş rotalarını ve bölgeler arası ulaşım bağlantılarını genişletin.",
    "recom_under_p3" = "Turizm tesislerini yenileyin ve konaklama hizmet kalitesi standartlarını yükseltin.",
    "recom_bal_desc" = "Ziyaretçi hacmi sürdürülebilir ve dengeli kapasite koridorunda yer almaktadır.",
    "recom_bal_p1" = "Ziyaretçi eğilimlerini düzenli takip ederek denge durumunu koruyun.",
    "recom_bal_p2" = "Bölgesel doygunluğu tetikleyebilecek mevsimsel yoğunluk risklerini önceden tahmin edin.",
    "recom_bal_p3" = "Ortalama kalış süresini uzatmaya ve ziyaretçi başına düşen harcamayı artırmaya odaklanın.",
    "recom_identified" = "Belirlenen Ülkeler:",
    "empty_recom_cat" = "Seçilen yıl için bu kategoride ülke bulunmamaktadır.",
    "box_reg_spec" = "Model Belirleme",
    "box_reg_chart" = "İlişki ve Doğrusal Regresyon Doğrusu",
    "lbl_reg_x" = "Açıklayıcı Değişken (X):",
    "reg_x_pdb" = "Kişi başına GSYİH (USD)",
    "reg_x_penerbangan" = "Hava yolu yolcu sayısı",
    "reg_x_wef" = "Turizm Rekabet Edebilirlik Endeksi (WEF)",
    "reg_x_unesco" = "UNESCO Dünya Mirası Alanları",
    "reg_x_co2" = "CO2 Emisyonları (metrik ton)",
    "label_reg_log" = "Logaritmik Ölçek Dönüşümü (Log-Log Modeli)",
    "reg_dep_title" = "Bağımlı Değişken (Y):",
    "reg_dep_desc" = "Yerleşik Başına Turist Oranı. Yüzdesel esnekliği tahmin etmek için log dönüşümü kullanılır.",
    "reg_r2_title" = "Belirlilik Katsayısı (R²)",
    "reg_r2_strong" = "Güçlü",
    "reg_r2_mod" = "Orta",
    "reg_r2_weak" = "Zayıf",
    "reg_sig_title" = "İstatistiksel Anlamlılık",
    "reg_sig_yes" = "Anlamlı (p < 0.05)",
    "reg_sig_no" = "Anlamsız (p ≥ 0.05)",
    "reg_slope_title" = "Etki Yönü (Eğim)",
    "reg_slope_pos" = "Pozitif (+)",
    "reg_slope_neg" = "Negatif (-)",
    "reg_ci_label" = "%95 Güven Aralığı",
    "reg_line_label" = "Doğrusal Regresyon Doğrusu",
    "reg_summary_toggle" = "Tüm R Model İstatistik Özetini Göster (LM Summary)",
    "box_data" = "Turizm ve Kalkınma Göstergeleri Veri Seti",
    "data_subtitle" = "10 ülkenin 10 yıllık (2010 - 2019) panel veri seti.",
    "btn_download_csv" = "CSV İndir",
    "dt_search" = "Ara:",
    "dt_length" = "_MENU_ kayıt göster",
    "dt_info" = "_TOTAL_ kayıttan _START_ - _END_ arası gösteriliyor",
    "dt_prev" = "Önceki",
    "dt_next" = "Sonraki",
    "dt_empty" = "Tabloda veri bulunmuyor",
    "menu_bisnis"    = "İş Fırsatları ve Strateji",
    "box_bis_filter" = "Analiz Filtresi",
    "box_bis_content"= "Kategoriye Göre Fırsat ve Strateji Analizi",
    "bis_dest_label" = "İlgili Destinasyonlar:",
    "bis_no_dest"    = "Bu kategoride destinasyon bulunmuyor.",
    "bis_title_peluang"= "İş Fırsatları",
    "bis_title_strategi"= "Uygulama Stratejisi",
    "bis_over_intro" = "Yüksek turizm baskısı, premium hizmetler ve akış yönetimi için yeni fırsatlar yaratır.",
    "bis_over_p1"    = "Ziyaretçi yönetim hizmetleri: dijital rezervasyon, kota ve sıra yönetimi.",
    "bis_over_p2"    = "Alternatif turizm ürünleri: sezon dışı paketler ve tampon destinasyonlar.",
    "bis_over_p3"    = "Sınırlı kapasiteli premium hizmetler: özel turlar, butik eko-konaklama.",
    "bis_over_s1"    = "Yerel yönetimlerle entegre dijital rezervasyon platformu oluşturun.",
    "bis_over_s2"    = "Ziyaretçi akışını yönlendirmek için ikincil destinasyon paketleri geliştirin.",
    "bis_over_s3"    = "Yerel tur operatörlerine eko-vergi ve sürdürülebilirlik danışmanlığı sunun.",
    "bis_under_intro"= "Yüksek kültürel miras potansiyeli bulunmakta ancak turizm çekimi henüz düşüktür.",
    "bis_under_p1"   = "Keşfedilmemiş rotalarda otantik miras ve kültür turizmi paketleri.",
    "bis_under_p2"   = "Konaklama altyapısı yatırımları: butik oteller, seçkin yerel restoranlar.",
    "bis_under_p3"   = "Dijital içerik ve seyahat fenomenleri ile yeni destinasyon markalaşması.",
    "bis_under_s1"   = "UNESCO ve yerel özgünlüğe dayalı hikaye anlatımı içerikleri üretin.",
    "bis_under_s2"   = "Yeni direkt uçuş hatları için havayolları ile ortaklık kurun.",
    "bis_under_s3"   = "Yeni rotalar açan acenteler için teşvik programları oluşturun.",
    "bis_bal_intro"  = "Dengeli kapasite, sürdürülebilir büyüme için ideal bir zemin sunar.",
    "bis_bal_p1"     = "Ziyaretçi başına verim artışı: premium paketler ve aktivite satışları.",
    "bis_bal_p2"     = "Turizm ürünlerini çeşitlendirme: gastronomi, sağlıklı yaşam, hafif macera.",
    "bis_bal_p3"     = "Tekrar ziyaretleri teşvik etmek için ziyaretçi sadakat platformları.",
    "bis_bal_s1"     = "Talep artışlarını öngörmek için gerçek zamanlı izleme sistemleri geliştirin.",
    "bis_bal_s2"     = "Ortalama kalış süresini ve seyahat başına harcamayı artırmaya odaklanın.",
    "bis_bal_s3"     = "Turizm ekonomisini destekleyen yerel KOBİ ekosistemini güçlendirin."
  )
)

bahasa_pilihan <- list(
  "🇮🇩 Bahasa Indonesia" = "id",
  "🇬🇧 English"          = "en",
  "🇪🇸 Español"          = "es",
  "🇫🇷 Français"         = "fr",
  "🇩🇪 Deutsch"          = "de",
  "🇵🇹 Português"        = "pt",
  "🇮🇹 Italiano"         = "it",
  "🇸🇦 العربية"          = "ar",
  "🇮🇳 हिन्दी"             = "hi",
  "🇯🇵 日本語"           = "ja",
  "🇰🇷 한국어"           = "ko",
  "🇨🇳 中文 (简体)"      = "zh_cn",
  "🇹🇼 中文 (繁體)"      = "zh_tw",
  "🇷🇺 Русский"          = "ru",
  "🇳🇱 Nederlands"       = "nl",
  "🇹🇷 Türkçe"           = "tr"
)

tr <- function(key, lang = "id") {
  if (is.null(lang) || !lang %in% names(i18n)) lang <- "id"
  val <- i18n[[lang]][[key]]
  if (is.null(val)) {
    val <- i18n[["en"]][[key]]
    if (is.null(val)) val <- i18n[["id"]][[key]]
  }
  if (is.null(val)) key else val
}

# Kamus nama negara (kunci = nama pada data) untuk keterangan "Destinasi Terkait"
# dan daftar negara pada rekomendasi. Nama yang tidak ada di kamus tampil apa adanya.
negara_i18n <- list(
  "id" = c("Brasil" = "Brasil", "India" = "India", "Indonesia" = "Indonesia", "Italia" = "Italia", "Jepang" = "Jepang", "Kroasia" = "Kroasia", "Mesir" = "Mesir", "Prancis" = "Prancis", "Spanyol" = "Spanyol", "Thailand" = "Thailand"),
  "en" = c("Brasil" = "Brazil", "India" = "India", "Indonesia" = "Indonesia", "Italia" = "Italy", "Jepang" = "Japan", "Kroasia" = "Croatia", "Mesir" = "Egypt", "Prancis" = "France", "Spanyol" = "Spain", "Thailand" = "Thailand"),
  "es" = c("Brasil" = "Brasil", "India" = "India", "Indonesia" = "Indonesia", "Italia" = "Italia", "Jepang" = "Japón", "Kroasia" = "Croacia", "Mesir" = "Egipto", "Prancis" = "Francia", "Spanyol" = "España", "Thailand" = "Tailandia"),
  "fr" = c("Brasil" = "Brésil", "India" = "Inde", "Indonesia" = "Indonésie", "Italia" = "Italie", "Jepang" = "Japon", "Kroasia" = "Croatie", "Mesir" = "Égypte", "Prancis" = "France", "Spanyol" = "Espagne", "Thailand" = "Thaïlande"),
  "de" = c("Brasil" = "Brasilien", "India" = "Indien", "Indonesia" = "Indonesien", "Italia" = "Italien", "Jepang" = "Japan", "Kroasia" = "Kroatien", "Mesir" = "Ägypten", "Prancis" = "Frankreich", "Spanyol" = "Spanien", "Thailand" = "Thailand"),
  "pt" = c("Brasil" = "Brasil", "India" = "Índia", "Indonesia" = "Indonésia", "Italia" = "Itália", "Jepang" = "Japão", "Kroasia" = "Croácia", "Mesir" = "Egito", "Prancis" = "França", "Spanyol" = "Espanha", "Thailand" = "Tailândia"),
  "it" = c("Brasil" = "Brasile", "India" = "India", "Indonesia" = "Indonesia", "Italia" = "Italia", "Jepang" = "Giappone", "Kroasia" = "Croazia", "Mesir" = "Egitto", "Prancis" = "Francia", "Spanyol" = "Spagna", "Thailand" = "Thailandia"),
  "ar" = c("Brasil" = "البرازيل", "India" = "الهند", "Indonesia" = "إندونيسيا", "Italia" = "إيطاليا", "Jepang" = "اليابان", "Kroasia" = "كرواتيا", "Mesir" = "مصر", "Prancis" = "فرنسا", "Spanyol" = "إسبانيا", "Thailand" = "تايلاند"),
  "hi" = c("Brasil" = "ब्राज़ील", "India" = "भारत", "Indonesia" = "इंडोनेशिया", "Italia" = "इटली", "Jepang" = "जापान", "Kroasia" = "क्रोएशिया", "Mesir" = "मिस्र", "Prancis" = "फ़्रांस", "Spanyol" = "स्पेन", "Thailand" = "थाईलैंड"),
  "ja" = c("Brasil" = "ブラジル", "India" = "インド", "Indonesia" = "インドネシア", "Italia" = "イタリア", "Jepang" = "日本", "Kroasia" = "クロアチア", "Mesir" = "エジプト", "Prancis" = "フランス", "Spanyol" = "スペイン", "Thailand" = "タイ"),
  "ko" = c("Brasil" = "브라질", "India" = "인도", "Indonesia" = "인도네시아", "Italia" = "이탈리아", "Jepang" = "일본", "Kroasia" = "크로아티아", "Mesir" = "이집트", "Prancis" = "프랑스", "Spanyol" = "스페인", "Thailand" = "태국"),
  "zh_cn" = c("Brasil" = "巴西", "India" = "印度", "Indonesia" = "印度尼西亚", "Italia" = "意大利", "Jepang" = "日本", "Kroasia" = "克罗地亚", "Mesir" = "埃及", "Prancis" = "法国", "Spanyol" = "西班牙", "Thailand" = "泰国"),
  "zh_tw" = c("Brasil" = "巴西", "India" = "印度", "Indonesia" = "印尼", "Italia" = "義大利", "Jepang" = "日本", "Kroasia" = "克羅埃西亞", "Mesir" = "埃及", "Prancis" = "法國", "Spanyol" = "西班牙", "Thailand" = "泰國"),
  "ru" = c("Brasil" = "Бразилия", "India" = "Индия", "Indonesia" = "Индонезия", "Italia" = "Италия", "Jepang" = "Япония", "Kroasia" = "Хорватия", "Mesir" = "Египет", "Prancis" = "Франция", "Spanyol" = "Испания", "Thailand" = "Таиланд"),
  "nl" = c("Brasil" = "Brazilië", "India" = "India", "Indonesia" = "Indonesië", "Italia" = "Italië", "Jepang" = "Japan", "Kroasia" = "Kroatië", "Mesir" = "Egypte", "Prancis" = "Frankrijk", "Spanyol" = "Spanje", "Thailand" = "Thailand"),
  "tr" = c("Brasil" = "Brezilya", "India" = "Hindistan", "Indonesia" = "Endonezya", "Italia" = "İtalya", "Jepang" = "Japonya", "Kroasia" = "Hırvatistan", "Mesir" = "Mısır", "Prancis" = "Fransa", "Spanyol" = "İspanya", "Thailand" = "Tayland")
)

# Pemisah daftar sesuai tipografi tiap bahasa (Arab: koma Arab; CJK: koma enumerasi)
pemisah_daftar <- c("ar" = "\u060C ", "ja" = "\u3001", "zh_cn" = "\u3001", "zh_tw" = "\u3001")

tr_negara <- function(x, lang = "id") {
  x <- as.character(x)
  if (is.null(lang) || !lang %in% names(negara_i18n)) lang <- "id"
  hasil <- unname(negara_i18n[[lang]][x])
  ifelse(is.na(hasil), x, hasil)
}

gabung_negara <- function(x, lang = "id") {
  sep <- if (!is.null(lang) && lang %in% names(pemisah_daftar)) pemisah_daftar[[lang]] else ", "
  paste(tr_negara(x, lang), collapse = sep)
}


kode_iso <- c(Brasil = "br", India = "in", Indonesia = "id", Italia = "it",
              Jepang = "jp", Kroasia = "hr", Mesir = "eg", Prancis = "fr",
              Spanyol = "es", Thailand = "th")

url_bendera <- function(negara) {
  k <- unname(kode_iso[as.character(negara)])
  if (is.na(k)) return(NULL)
  paste0("https://flagcdn.com/w160/", k, ".png")
}

chip_negara <- function(negara, l) {
  u <- url_bendera(negara)
  tags$span(
    class = "nc-chip",
    if (!is.null(u)) tags$img(src = u, alt = ""),
    tr_negara(negara, l)
  )
}

kartu_negara <- function(r, kat, l, maks) {
  warna  <- warna_kategori[[kat]]
  persen <- if (is.finite(maks) && maks > 0) min(100, round(r$rasio_turis_penduduk / maks * 100)) else 0
  u <- url_bendera(r$negara)

  stat <- function(ikon, nilai, label) {
    tags$div(
      class = "nc-stat",
      tags$div(class = "nc-stat-ico", icon(ikon)),
      tags$div(
        tags$div(class = "nc-stat-val", nilai),
        tags$div(class = "nc-stat-lbl", label)
      )
    )
  }

  tags$div(
    class = "nc-card",
    style = paste0("--nc:", warna, ";"),
    tags$div(
      class = "nc-banner",
      if (!is.null(u)) tags$img(class = "nc-flag-bg", src = u, alt = ""),
      tags$div(
        class = "nc-banner-in",
        if (!is.null(u)) tags$img(class = "nc-flag", src = u, alt = r$negara),
        tags$div(
          tags$div(class = "nc-name", tr_negara(r$negara, l)),
          tags$div(class = "nc-ratio", paste0(fmt(r$rasio_turis_penduduk), "x ", tr("unit_tourists_per_capita", l)))
        )
      )
    ),
    tags$div(
      class = "nc-body",
      tags$div(
        class = "nc-stats",
        stat("map-marked-alt", fmt(r$kepadatan_turis_km2), tr("col_density", l)),
        stat("landmark", ifelse(is.na(r$jumlah_situs_unesco), "-", round(r$jumlah_situs_unesco)), tr("col_unesco", l)),
        stat("award", ifelse(is.na(r$indeks_daya_saing_wisata), "-", fmt(r$indeks_daya_saing_wisata)), tr("col_wef", l))
      ),
      tags$div(
        class = "nc-bar-wrap",
        tags$div(class = "nc-bar", tags$div(class = "nc-bar-fill", style = paste0("width:", persen, "%;")))
      )
    )
  )
}

# Arah teks per bahasa (hanya Arab yang RTL)
arah_teks <- function(lang) if (identical(lang, "ar")) "rtl" else "ltr"

# ---------------------------------------------------------------------
# 3. TAMPILAN ANTARMUKA (UI) POLISHED & MODERN
# ---------------------------------------------------------------------
tab_intro <- function(tanya, kesimpulan_id = NULL) {
  tags$div(
    class = "tab-intro",
    tags$div(class = "tab-q", icon("question-circle"), tags$span(tanya)),
    if (!is.null(kesimpulan_id)) uiOutput(kesimpulan_id)
  )
}

langkah <- function(no, judul, desc, id) {
  tags$div(
    class = "mulai-step",
    tags$span(class = "mulai-no", no),
    tags$div(class = "mulai-step-body",
             tags$div(class = "mulai-step-t", judul),
             tags$div(class = "mulai-step-d", desc)),
    actionButton(id, "Buka", class = "btn-modern btn-modern-default", icon = icon("arrow-right"))
  )
}

ubin <- function(id, ikon, judul, desc, warna) {
  actionLink(
    id, class = "home-tile", style = paste0("--tc:", warna, ";"),
    label = tagList(
      tags$span(class = "tile-ico", icon(ikon)),
      tags$span(class = "tile-t", judul),
      tags$span(class = "tile-d", desc),
      tags$span(class = "tile-go", "Open ", icon("arrow-right"))
    )
  )
}

ui <- dashboardPage(
  title = "TourismBalance | Global Tourism Balance Dashboard",
  skin = "black",
  
  dashboardHeader(
    title = HTML('<div class="brand-header">
                    <div class="brand-icon-wrapper"><i class="fa fa-compass brand-icon"></i></div>
                    <span class="brand-text">Tourism<span class="brand-highlight">Balance</span></span>
                  </div>'),
    titleWidth = 280,
    tags$li(
      class = "dropdown lang-nav-item",
      tags$div(
        class = "lang-selector-container notranslate",
        tags$i(class = "fa fa-globe lang-globe-icon"),
        selectInput(
          "lang",
          label = NULL,
          choices = bahasa_pilihan,
          selected = "en",
          width = "185px",
          selectize = TRUE
        )
      )
    )
  ),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      tags$li(class = "header", "START"),
      menuItem("Home", tabName = "mulai", icon = icon("home"), selected = TRUE),
      tags$li(class = "header", "PROBLEM"),
      menuItem(tr("menu_ringkasan", "en"), tabName = "ringkasan", icon = icon("chart-pie")),
      menuItem(tr("menu_tren", "en"),      tabName = "tren",      icon = icon("chart-line")),
      menuItem(tr("menu_kelompok", "en"),  tabName = "kelompok",  icon = icon("shield-alt")),
      tags$li(class = "header", "SOLUTION"),
      menuItem(tr("menu_peluang", "en"),   tabName = "bisnis",    icon = icon("briefcase")),
      menuItem("BalancePass Product", tabName = "produk", icon = icon("ticket-alt")),
      menuItem("Mobile App", tabName = "mobile", icon = icon("mobile-alt")),
      menuItem("Business Simulation", tabName = "prototipe", icon = icon("rocket")),
      tags$li(class = "header", "SUPPORT"),
      menuItem(tr("menu_regresi", "en"),   tabName = "regresi",   icon = icon("calculator")),
      menuItem(tr("menu_data", "en"),      tabName = "data",      icon = icon("table"))
    ),
    uiOutput("sidebar_info_widget")
  ),
  
  dashboardBody(
    tags$head(
      # Web font link dengan cakupan skrip global: Latin, Arab, CJK, Sirilik, Devanagari
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Cairo:wght@400;600;700;800&family=Noto+Sans+Devanagari:wght@400;600;700&family=Noto+Sans+JP:wght@400;500;700&family=Noto+Sans+KR:wght@400;500;700&family=Noto+Sans+SC:wght@400;500;700&family=Noto+Sans+TC:wght@400;500;700&family=Plus+Jakarta+Sans:wght@300;400;500;600;700;800&display=swap"
      ),
      tags$style(HTML("
        /* ============================================================
           TOURISMBALANCE — Professional Design System
           Navy sidebar · White topbar · Indigo accent
        ============================================================ */

        body, .content-wrapper, .right-side, .main-header, .main-sidebar, .sidebar,
        h1, h2, h3, h4, h5, h6, .box, .form-control, .selectize-input, .selectize-dropdown,
        .btn, table.dataTable {
          font-family: 'Plus Jakarta Sans', 'Cairo', 'Noto Sans SC', 'Noto Sans TC',
                       'Noto Sans JP', 'Noto Sans KR', 'Noto Sans Devanagari',
                       -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif !important;
          -webkit-font-smoothing: antialiased;
          -moz-osx-font-smoothing: grayscale;
        }

        :root {
          --brand:       #0284c7;
          --brand-dark:  #0369a1;
          --brand-soft:  #e0f2fe;
          --navy:        #0f172a;
          --navy-2:      #1e293b;
          --ink:         #0f172a;
          --body:        #334155;
          --muted:       #64748b;
          --line:        #e2e8f0;
          --bg:          #f1f5f9;
          --card:        #ffffff;
          --radius:      14px;
          --shadow:      0 1px 2px rgba(15,23,42,0.04), 0 4px 16px rgba(15,23,42,0.05);
          --shadow-lg:   0 4px 6px rgba(15,23,42,0.04), 0 12px 28px rgba(15,23,42,0.09);
        }

        /* ── Layout dasar & sticky header ─────────────────────────── */
        body { background: var(--bg) !important; color: var(--body); }
        html, body {
          height: auto !important; min-height: 100%;
          overflow-x: clip !important; overflow-y: visible !important;
        }
        .wrapper {
          height: auto !important; min-height: 100vh;
          overflow-x: clip !important; overflow-y: visible !important;
        }
        .content-wrapper, .right-side {
          background: var(--bg) !important;
          padding: 28px 32px !important;
          min-height: calc(100vh - 50px) !important;
        }

        /* ── Header ───────────────────────────────────────────────── */
        .main-header {
          position: sticky !important; top: 0; z-index: 1030;
          box-shadow: 0 1px 0 var(--line) !important;
        }
        .skin-black .main-header .navbar,
        .main-header .navbar {
          background: #ffffff !important;
          border-bottom: 1px solid var(--line) !important;
          margin-left: 280px;
          box-shadow: none !important;
        }
        .skin-black .main-header .logo,
        .main-header .logo {
          background: var(--navy) !important;
          border-bottom: 1px solid rgba(255,255,255,0.06) !important;
          border-right: none !important;
          padding: 0 20px; text-align: left;
        }
        .skin-black .main-header .logo:hover { background: var(--navy) !important; }
        .skin-black .main-header .navbar .sidebar-toggle {
          color: var(--muted) !important; padding: 15px 18px;
          border-right: 1px solid var(--line) !important;
        }
        .skin-black .main-header .navbar .sidebar-toggle:hover {
          background: #f8fafc !important; color: var(--brand) !important;
        }

        /* Brand */
        .brand-header {
          display: flex; align-items: center; justify-content: flex-start;
          gap: 11px; height: 50px;
        }
        .brand-icon-wrapper {
          width: 32px; height: 32px; border-radius: 9px;
          background: linear-gradient(135deg, #0ea5e9 0%, #0284c7 100%);
          display: flex; align-items: center; justify-content: center;
          box-shadow: 0 2px 8px rgba(2,132,199,0.45);
        }
        .brand-icon { color: #ffffff; font-size: 15px; }
        .brand-text {
          font-size: 17px; font-weight: 800;
          letter-spacing: -0.02em; color: #ffffff;
        }
        .brand-highlight { color: #7dd3fc; }

        /* ── Language selector (header putih) ─────────────────────── */
        .lang-nav-item {
          display: flex !important; align-items: center;
          height: 50px; padding: 0 20px;
        }
        .lang-selector-container {
          display: flex; align-items: center; gap: 8px;
          background: #f8fafc;
          border: 1px solid var(--line);
          border-radius: 10px;
          padding: 2px 10px 2px 12px;
          transition: all 0.15s ease;
        }
        .lang-selector-container:hover,
        .lang-selector-container:focus-within {
          border-color: #bae6fd; background: #ffffff;
          box-shadow: 0 0 0 3px rgba(2,132,199,0.10);
        }
        .lang-globe-icon { color: var(--brand); font-size: 14px; }
        .lang-selector-container .form-group { margin-bottom: 0 !important; }
        .lang-selector-container .selectize-input {
          border: none !important; background: transparent !important;
          box-shadow: none !important; padding: 4px 6px !important;
          font-size: 12.5px !important; font-weight: 600 !important;
          color: var(--ink) !important; line-height: 22px !important;
          min-height: 28px !important;
        }
        .lang-selector-container .selectize-input .item { color: var(--ink) !important; }
        .lang-selector-container .selectize-dropdown {
          border-radius: 12px !important; border: 1px solid var(--line) !important;
          box-shadow: var(--shadow-lg) !important;
          padding: 6px !important; font-size: 12.5px !important;
          font-weight: 500 !important; z-index: 1050 !important;
          background: #ffffff !important; color: var(--ink) !important;
        }
        .lang-selector-container .selectize-dropdown-content .option {
          padding: 8px 12px !important; border-radius: 8px !important;
          margin-bottom: 2px !important; color: var(--body) !important;
        }
        .lang-selector-container .selectize-dropdown-content .option.active {
          background: var(--brand-soft) !important; color: var(--brand) !important;
          font-weight: 700 !important;
        }

        /* ── Sidebar navy ─────────────────────────────────────────── */
        .skin-black .main-sidebar, .main-sidebar {
          background: var(--navy) !important;
          border-right: none !important;
          box-shadow: none !important;
          position: fixed; top: 0; bottom: 0; padding-top: 50px;
        }
        .sidebar { padding: 18px 14px; height: 100%; position: relative; }
        .sidebar-menu { white-space: normal !important; }
        .skin-black .sidebar-menu > li > a {
          border-radius: 10px !important;
          color: #94a3b8 !important;
          font-weight: 600; font-size: 13.5px;
          padding: 11px 14px !important; margin-bottom: 3px;
          border-left: none !important;
          background: transparent !important;
          transition: all 0.15s ease;
          display: flex; align-items: center; gap: 12px;
        }
        .skin-black .sidebar-menu > li:hover > a {
          color: #ffffff !important;
          background: rgba(255,255,255,0.06) !important;
        }
        .skin-black .sidebar-menu > li.active > a {
          color: #ffffff !important;
          background: rgba(14,165,233,0.20) !important;
          font-weight: 700;
          box-shadow: inset 3px 0 0 #38bdf8;
        }
        .sidebar-menu > li > a > .fa { width: 20px; font-size: 15px; text-align: center; }
        .sidebar-menu > li.active > a > .fa { color: #7dd3fc !important; }

        /* Kartu info bawah sidebar */
        .sidebar-info-card {
          position: absolute !important;
          bottom: 20px !important; left: 14px !important; right: 14px !important;
          padding: 14px 16px !important;
          background: #f8fafc !important;
          border-radius: 12px !important;
          border: 1px solid #e2e8f0 !important;
        }

        /* ── Box / Card ───────────────────────────────────────────── */
        .box {
          background: var(--card) !important;
          border: 1px solid var(--line) !important;
          border-top: 1px solid var(--line) !important;
          border-radius: var(--radius) !important;
          box-shadow: var(--shadow) !important;
          margin-bottom: 24px;
          padding: 22px 24px !important;
        }
        .box-header {
          padding: 0 0 14px 0 !important;
          border-bottom: 1px solid var(--line);
          margin-bottom: 18px;
        }
        .box-header .box-title {
          font-size: 14.5px !important; font-weight: 700 !important;
          color: var(--ink) !important; letter-spacing: -0.01em;
          display: flex; align-items: center; gap: 10px;
        }
        .box-header .box-title .fa { color: var(--brand); font-size: 14px; }

        /* ── KPI cards: putih, aksen tipis, tinggi seragam ────────── */
        .modern-kpi {
          position: relative; overflow: hidden;
          background: var(--card);
          border: 1px solid var(--line) !important;
          border-radius: var(--radius);
          box-shadow: var(--shadow);
          padding: 20px 22px;
          height: 156px; margin-bottom: 24px;
          display: flex; flex-direction: column; justify-content: space-between;
          transition: box-shadow 0.2s ease, transform 0.2s ease;
        }
        .modern-kpi::before {
          content: ''; position: absolute; top: 0; left: 0; right: 0; height: 3px;
          background: var(--kpi-accent, var(--brand));
        }
        .modern-kpi:hover { box-shadow: var(--shadow-lg); transform: translateY(-2px); }

        .modern-kpi.kpi-blue   { --kpi-accent: #0ea5e9; --kpi-soft: #e0f2fe; --kpi-ink: #0369a1; }
        .modern-kpi.kpi-red    { --kpi-accent: #f43f5e; --kpi-soft: #ffe4e6; --kpi-ink: #be123c; }
        .modern-kpi.kpi-green  { --kpi-accent: #0d9488; --kpi-soft: #ccfbf1; --kpi-ink: #0f766e; }
        .modern-kpi.kpi-yellow { --kpi-accent: #f59e0b; --kpi-soft: #fef3c7; --kpi-ink: #b45309; }

        .kpi-top { display: flex; justify-content: space-between; align-items: center; }
        .modern-kpi .kpi-label {
          font-size: 11.5px; font-weight: 700; text-transform: uppercase;
          letter-spacing: 0.06em; color: var(--muted) !important;
          white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
        }
        .kpi-icon-pill {
          width: 38px; height: 38px; border-radius: 10px;
          display: flex; align-items: center; justify-content: center;
          font-size: 16px; flex-shrink: 0;
          background: var(--kpi-soft); color: var(--kpi-ink);
        }
        .modern-kpi .kpi-val {
          font-size: 30px; font-weight: 800; color: var(--ink) !important;
          letter-spacing: -0.03em; line-height: 1.1;
          font-variant-numeric: tabular-nums;
          white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
        }
        .modern-kpi .kpi-unit {
          font-size: 13px; font-weight: 600;
          color: var(--muted) !important; margin-left: 6px; letter-spacing: 0;
        }
        .modern-kpi .kpi-bottom {
          display: flex; align-items: center; gap: 8px; flex-wrap: nowrap;
          font-size: 12px; color: var(--muted) !important; min-width: 0;
        }
        .modern-kpi .kpi-bottom > span:not(.kpi-pill) {
          min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;
        }
        .modern-kpi .kpi-pill {
          font-size: 11px; font-weight: 700; padding: 3px 9px;
          border-radius: 9999px; white-space: nowrap; flex-shrink: 0;
          background: var(--kpi-soft) !important; color: var(--kpi-ink) !important;
          border: none !important;
        }

        /* ── Form controls ────────────────────────────────────────── */
        .form-control, .selectize-input {
          border-radius: 10px !important;
          border: 1px solid #cbd5e1 !important;
          font-size: 13px !important; font-weight: 500;
          color: var(--ink); min-height: 40px !important;
          box-shadow: none !important;
          transition: border-color 0.15s ease, box-shadow 0.15s ease;
        }
        .form-control:focus, .selectize-input.focus {
          border-color: var(--brand) !important;
          box-shadow: 0 0 0 3px rgba(2,132,199,0.14) !important;
        }
        .selectize-dropdown {
          border-radius: 10px !important; border: 1px solid var(--line) !important;
          box-shadow: var(--shadow-lg) !important;
        }
        .selectize-dropdown .active { background: var(--brand-soft) !important; color: var(--brand) !important; }
        label {
          font-weight: 600 !important; font-size: 12.5px !important;
          color: var(--body) !important; margin-bottom: 6px;
        }
        .checkbox label, .radio label { font-weight: 500 !important; font-size: 13px !important; }
        input[type=checkbox], input[type=radio] { accent-color: var(--brand); }

        /* ── Buttons ──────────────────────────────────────────────── */
        .btn-modern {
          border-radius: 10px !important; font-weight: 600 !important;
          font-size: 12.5px !important; padding: 9px 15px !important;
          border: 1px solid transparent !important;
          transition: all 0.15s ease;
          display: inline-flex; align-items: center; gap: 6px; cursor: pointer;
        }
        .btn-modern-primary {
          background: var(--brand); color: #ffffff !important;
          box-shadow: 0 1px 2px rgba(2,132,199,0.30);
        }
        .btn-modern-primary:hover {
          background: var(--brand-dark);
          box-shadow: 0 4px 12px rgba(2,132,199,0.30);
        }
        .btn-modern-default {
          background: #ffffff; color: var(--body) !important;
          border-color: #cbd5e1 !important;
        }
        .btn-modern-default:hover { background: #f8fafc; border-color: #94a3b8 !important; }

        .tren-btn-row {
          display: flex; flex-wrap: wrap; gap: 8px;
          width: 100%; max-width: 100%; margin: 10px 0 12px 0;
        }
        .tren-btn-row .btn-modern {
          display: block; text-align: center; flex: 1 1 auto; min-width: 0;
          max-width: 100%; margin: 0; padding: 9px 10px !important;
          white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
        }
        .tren-btn-row .btn-modern .fa { margin-inline-end: 6px; }

        /* ── DataTable ────────────────────────────────────────────── */
        table.dataTable {
          border-collapse: separate !important; border-spacing: 0;
          width: 100% !important; border-radius: 12px; overflow: hidden;
          border: 1px solid var(--line) !important; margin-top: 10px !important;
        }
        table.dataTable thead th {
          background: #f8fafc !important; color: var(--muted) !important;
          font-weight: 700 !important; font-size: 11px !important;
          text-transform: uppercase; letter-spacing: 0.06em;
          border-bottom: 1px solid var(--line) !important;
          padding: 13px 16px !important;
        }
        table.dataTable tbody td {
          padding: 12px 16px !important; font-size: 13px !important;
          color: var(--ink); border-bottom: 1px solid #f1f5f9 !important;
          font-variant-numeric: tabular-nums;
        }
        table.dataTable tbody tr:last-child td { border-bottom: none !important; }
        table.dataTable tbody tr:hover { background: #f8fafc !important; }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current {
          background: var(--brand) !important; color: #ffffff !important;
          border-radius: 8px !important; border: none !important; font-weight: 600 !important;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button:hover {
          background: var(--brand-soft) !important; color: var(--brand) !important;
          border-radius: 8px !important; border: none !important;
        }
        .dataTables_wrapper .dataTables_filter input {
          border-radius: 8px !important; border: 1px solid #cbd5e1 !important;
          padding: 6px 12px !important; font-size: 12.5px !important; outline: none;
        }
        .dataTables_wrapper .dataTables_filter input:focus {
          border-color: var(--brand) !important;
          box-shadow: 0 0 0 3px rgba(2,132,199,0.14) !important;
        }
        .dataTables_wrapper .dataTables_info,
        .dataTables_wrapper .dataTables_length { font-size: 12.5px; color: var(--muted); }

        /* ── Scrollbar halus ──────────────────────────────────────── */
        ::-webkit-scrollbar { width: 8px; height: 8px; }
        ::-webkit-scrollbar-thumb { background: #cbd5e1; border-radius: 9999px; }
        ::-webkit-scrollbar-thumb:hover { background: #94a3b8; }

        /* ── RTL (Arab) ───────────────────────────────────────────── */
        body.rtl-mode { direction: rtl; text-align: right; }
        body.rtl-mode .main-header .navbar { margin-left: 0; margin-right: 280px; }
        body.rtl-mode .main-header .logo { text-align: right; }
        body.rtl-mode .main-sidebar { right: 0; left: auto; }
        body.rtl-mode .content-wrapper { margin-right: 280px; margin-left: 0; }
        body.rtl-mode .kpi-top, body.rtl-mode .kpi-bottom { flex-direction: row-reverse; }
        body.rtl-mode .sidebar-menu > li > a { flex-direction: row-reverse; text-align: right; }
        body.rtl-mode .sidebar-menu > li.active > a { box-shadow: inset -3px 0 0 #38bdf8; }
        body.rtl-mode .brand-header { flex-direction: row-reverse; }
        body.rtl-mode .box-header .box-title { flex-direction: row-reverse; text-align: right; }
        body.rtl-mode .lang-selector-container { flex-direction: row-reverse; }
        body.rtl-mode .modern-kpi::before { left: 0; right: 0; }
        body.rtl-mode ul, body.rtl-mode ol { padding-left: 0; padding-inline-start: 20px; }
        body.rtl-mode li, body.rtl-mode p { text-align: start; unicode-bidi: plaintext; }

        /* ── Mobile ───────────────────────────────────────────────── */
        /* ── Kartu negara ─────────────────────────────────────────── */
        .rk-section {
          background: linear-gradient(180deg, var(--nc-bg) 0%, #ffffff 70%);
          border: 1px solid var(--line);
          border-top: 4px solid var(--nc);
          border-radius: 16px; padding: 20px 22px; margin-bottom: 20px;
        }
        .rk-head { display: flex; justify-content: space-between; align-items: center; gap: 10px; }
        .rk-title { display: flex; align-items: center; gap: 10px; font-size: 16px; font-weight: 800; }
        .rk-ico {
          width: 34px; height: 34px; border-radius: 10px; display: inline-flex;
          align-items: center; justify-content: center; color: #fff; background: var(--nc);
          box-shadow: 0 4px 10px rgba(0,0,0,0.12);
        }
        .rk-desc { font-size: 12.5px; color: var(--muted); margin: 8px 0 16px; line-height: 1.55; }
        .rk-points {
          margin: 16px 0 0; padding-left: 0; padding-inline-start: 20px;
          font-size: 12.5px; line-height: 1.7; color: var(--body);
        }
        .rk-points li::marker { color: var(--nc); }

        .nc-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(230px, 1fr)); gap: 14px; }
        .nc-card {
          background: #fff; border: 1px solid var(--line); border-radius: 14px;
          overflow: hidden; box-shadow: var(--shadow);
          transition: transform .2s ease, box-shadow .2s ease;
        }
        .nc-card:hover { transform: translateY(-3px); box-shadow: var(--shadow-lg); }
        .nc-banner {
          position: relative; overflow: hidden; padding: 16px;
          background: linear-gradient(135deg, var(--nc) 0%, #1e1b4b 160%);
        }
        .nc-flag-bg {
          position: absolute; right: -20px; top: -10px; height: 140%;
          opacity: .22; transform: rotate(-8deg);
          -webkit-mask-image: linear-gradient(90deg, transparent, #000 60%);
                  mask-image: linear-gradient(90deg, transparent, #000 60%);
        }
        .nc-banner-in { position: relative; display: flex; align-items: center; gap: 12px; }
        .nc-flag {
          width: 46px; height: 32px; object-fit: cover; border-radius: 6px;
          border: 2px solid rgba(255,255,255,.85); box-shadow: 0 3px 8px rgba(0,0,0,.25);
        }
        .nc-name { color: #fff; font-size: 16px; font-weight: 800; letter-spacing: -.01em; }
        .nc-ratio { color: rgba(255,255,255,.85); font-size: 12px; font-weight: 600; margin-top: 2px; }
        .nc-body { padding: 14px 16px 16px; }
        .nc-stats { display: grid; gap: 10px; }
        .nc-stat { display: flex; align-items: center; gap: 10px; }
        .nc-stat-ico {
          width: 30px; height: 30px; border-radius: 8px; flex-shrink: 0;
          display: flex; align-items: center; justify-content: center; font-size: 13px;
          color: var(--nc); background: color-mix(in srgb, var(--nc) 12%, #fff);
        }
        .nc-stat-val { font-size: 14px; font-weight: 800; color: var(--ink); line-height: 1.2; font-variant-numeric: tabular-nums; }
        .nc-stat-lbl { font-size: 11px; color: var(--muted); font-weight: 600; }
        .nc-bar-wrap { margin-top: 14px; }
        .nc-bar { height: 6px; background: #eef2f7; border-radius: 9999px; overflow: hidden; }
        .nc-bar-fill { height: 100%; background: var(--nc); border-radius: 9999px; }
        .nc-empty {
          display: flex; align-items: center; gap: 10px; padding: 18px;
          border: 1.5px dashed #cbd5e1; border-radius: 12px; color: var(--muted);
          font-size: 12.5px; font-weight: 600; background: rgba(255,255,255,.6);
        }
        .nc-chips { display: flex; flex-wrap: wrap; gap: 8px; margin-top: 10px; }
        .nc-chip {
          display: inline-flex; align-items: center; gap: 8px; padding: 5px 12px 5px 6px;
          background: #fff; border: 1px solid var(--line); border-radius: 9999px;
          font-size: 12.5px; font-weight: 700; color: var(--ink); box-shadow: 0 1px 2px rgba(15,23,42,.05);
        }
        .nc-chip img { width: 24px; height: 17px; object-fit: cover; border-radius: 4px; }

        /* ── Prototipe bisnis ─────────────────────────────────────── */
        .pro-intro {
          background: linear-gradient(135deg, #e0f2fe 0%, #fff1f2 100%);
          border: 1px solid var(--line); border-radius: 14px;
          padding: 16px 20px; margin-bottom: 22px;
          font-size: 13px; line-height: 1.6; color: var(--body);
        }
        .pro-intro b { color: var(--ink); }
        .pro-kpis { display: grid; grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); gap: 14px; margin-bottom: 18px; }
        .pro-kpis .modern-kpi { margin-bottom: 0; height: auto; min-height: 140px; }
        .pro-note {
          margin-top: 14px; padding: 12px 16px; background: #f8fafc;
          border: 1px solid var(--line); border-radius: 12px;
          font-size: 12px; line-height: 1.6; color: var(--muted);
        }
        .pro-note b { color: var(--ink); }
        .bmc { display: grid; grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); gap: 14px; }
        .bmc-cell {
          background: #fff; border: 1px solid var(--line);
          border-top: 3px solid var(--bmc, var(--brand));
          border-radius: 12px; padding: 14px 16px;
        }
        .bmc-h {
          display: flex; align-items: center; gap: 8px; margin-bottom: 8px;
          font-size: 11.5px; font-weight: 800; text-transform: uppercase;
          letter-spacing: .05em; color: var(--bmc, var(--brand));
        }
        .bmc-cell p { margin: 0; font-size: 12.5px; line-height: 1.6; color: var(--body); }
        .irs--shiny .irs-bar, .irs-bar, .irs-bar-edge { background: var(--brand) !important; border-color: var(--brand) !important; }
        .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background: var(--brand) !important; }

        /* Produk BalancePass */
        .prod-hero { display: flex; flex-wrap: wrap; gap: 26px; align-items: flex-start; }
        .prod-text { flex: 1 1 280px; min-width: 0; font-size: 14px; line-height: 1.75; color: var(--ink); }
        .prod-list { margin: 10px 0 18px; padding-inline-start: 20px; font-size: 13.5px; color: var(--body); }
        .prod-list li { margin-bottom: 6px; }
        .prod-btns { display: flex; flex-wrap: wrap; gap: 10px; }
        .prod-btns a.btn-modern { text-decoration: none; }
        .prod-frame { flex: 1 1 460px; min-width: 0; }
        .prod-frame iframe { width: 100%; height: 580px; border: 1px solid var(--line); border-radius: 14px; background: #fff; }

        /* Patch6: banner, kartu negara, ponsel */
        .hero {
          display: flex; align-items: center; gap: 16px; flex-wrap: wrap;
          padding: 18px 22px; margin-bottom: 18px; border-radius: 16px;
          background: linear-gradient(135deg, #e0f2fe 0%, #fff1f2 100%);
          border: 1px solid var(--line); box-shadow: var(--shadow);
        }
        .hero-ico {
          width: 46px; height: 46px; border-radius: 13px; color: #fff; font-size: 20px;
          display: flex; align-items: center; justify-content: center;
          background: linear-gradient(135deg, #0ea5e9, #0284c7);
          box-shadow: 0 4px 12px rgba(2,132,199,.35);
        }
        .hero-txt { flex: 1 1 280px; min-width: 0; }
        .hero-t { font-size: 20px; font-weight: 800; color: var(--ink); letter-spacing: -.02em; }
        .hero-s { font-size: 12.5px; color: var(--muted); margin-top: 2px; }
        .hero-badges { display: flex; flex-wrap: wrap; gap: 8px; }
        .hero-b {
          font-size: 11.5px; font-weight: 700; padding: 5px 12px; border-radius: 9999px;
          background: #fff; border: 1px solid #bae6fd; color: var(--brand-dark);
        }
        .hero-b-dark { background: var(--navy); border-color: var(--navy); color: #fff; }

        .strip { display: grid; grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); gap: 14px; margin-bottom: 20px; }
        .strip-card {
          display: flex; align-items: center; gap: 12px; padding: 12px 16px;
          background: #fff; border: 1px solid var(--line); border-inline-start: 4px solid var(--sc);
          border-radius: 14px; box-shadow: var(--shadow);
        }
        .strip-card img { width: 46px; height: 32px; object-fit: cover; border-radius: 6px; box-shadow: 0 2px 6px rgba(0,0,0,.2); }
        .strip-n { font-size: 14.5px; font-weight: 800; color: var(--ink); }
        .strip-k { font-size: 11px; font-weight: 800; color: var(--sc); text-transform: uppercase; letter-spacing: .05em; }
        .strip-v { font-size: 11.5px; color: var(--muted); font-weight: 600; }

        .chip-row { display: flex; align-items: center; justify-content: space-between; gap: 10px; margin: -6px 0 18px; flex-wrap: wrap; }
        .chip-active {
          display: inline-flex; align-items: center; gap: 8px; padding: 6px 14px;
          background: #e0f2fe; color: var(--brand-dark); border-radius: 9999px;
          font-size: 12.5px; font-weight: 700;
        }

        .sidebar-menu a[data-value='ringkasan'] > .fa, .sidebar-menu a[data-value='tren'] > .fa,
        .sidebar-menu a[data-value='kelompok'] > .fa { color: #38bdf8 !important; }
        .sidebar-menu a[data-value='bisnis'] > .fa, .sidebar-menu a[data-value='produk'] > .fa,
        .sidebar-menu a[data-value='mobile'] > .fa, .sidebar-menu a[data-value='prototipe'] > .fa { color: #fb7185 !important; }

        .phones { display: flex; flex-wrap: wrap; justify-content: center; gap: 34px; }
        .phone-col { display: flex; flex-direction: column; align-items: center; gap: 12px; }
        .phone-cap { font-size: 12.5px; font-weight: 800; color: var(--muted); text-transform: uppercase; letter-spacing: .05em; }
        .phone {
          position: relative; width: 290px; height: 590px; padding: 10px; border-radius: 42px;
          background: #0f172a; box-shadow: 0 18px 40px rgba(15,23,42,.28);
        }
        .phone-notch {
          position: absolute; top: 10px; left: 50%; transform: translateX(-50%);
          width: 96px; height: 20px; background: #0f172a; border-radius: 0 0 14px 14px; z-index: 3;
        }
        .phone-screen {
          height: 100%; border-radius: 32px; overflow: hidden; padding: 34px 14px 14px;
          background: linear-gradient(180deg, #e0f2fe 0%, #ffffff 55%);
          display: flex; flex-direction: column; gap: 12px;
        }
        .ph-top { display: flex; justify-content: space-between; align-items: center; }
        .ph-brand { font-size: 14px; font-weight: 800; color: var(--ink); display: inline-flex; gap: 6px; align-items: center; }
        .ph-brand .fa { color: var(--brand); }
        .ph-pill { font-size: 10px; font-weight: 800; padding: 3px 9px; border-radius: 9999px; }
        .ph-pink { background: #ffe4e6; color: #be123c; }
        .ph-purple { background: #ccfbf1; color: #0f766e; }
        .ph-card {
          background: #fff; border: 1px solid var(--line); border-radius: 18px; padding: 12px;
          text-align: center; box-shadow: var(--shadow);
        }
        .ph-dest { display: flex; align-items: center; gap: 10px; text-align: left; margin-bottom: 10px; }
        .ph-dest img { width: 38px; height: 26px; object-fit: cover; border-radius: 5px; }
        .ph-dest-n { font-size: 14px; font-weight: 800; color: var(--ink); }
        .ph-dest-s { font-size: 11px; color: var(--muted); font-weight: 600; }
        .ph-qr {
          display: grid; grid-template-columns: repeat(13, 1fr); width: 150px; height: 150px;
          margin: 0 auto 10px; padding: 6px; background: #fff; border: 1px solid var(--line); border-radius: 10px;
        }
        .ph-qr span { display: block; }
        .ph-qr .q1 { background: #0f172a; }
        .ph-slot { font-size: 12px; font-weight: 700; color: var(--body); display: inline-flex; gap: 6px; align-items: center; }
        .ph-code { margin-top: 4px; font-size: 11px; font-weight: 800; letter-spacing: .12em; color: var(--muted); }
        .ph-quota { background: #fff; border: 1px solid var(--line); border-radius: 16px; padding: 12px 14px; }
        .ph-q-h { display: flex; justify-content: space-between; font-size: 12px; font-weight: 700; color: var(--body); margin-bottom: 8px; }
        .ph-q-h b { color: var(--ink); }
        .ph-bar { height: 8px; background: #eef2f7; border-radius: 9999px; overflow: hidden; }
        .ph-bar-f { height: 100%; background: #0d9488; border-radius: 9999px; }
        .ph-bar-f.hot { background: #f43f5e; }
        .ph-q-s { margin-top: 6px; font-size: 11px; color: var(--muted); font-weight: 600; }
        .ph-btn {
          margin-top: auto; width: 100%; border: none !important; border-radius: 14px !important;
          padding: 12px 10px !important; font-size: 12.5px !important; font-weight: 800 !important;
          color: #fff !important; background: linear-gradient(135deg, #f43f5e, #be123c) !important;
          box-shadow: 0 6px 14px rgba(233,30,140,.3);
        }
        .ph-btn-purple { background: linear-gradient(135deg, #0d9488, #0f766e) !important; box-shadow: 0 6px 14px rgba(124,58,237,.3); }
        .ph-stamps { display: grid; grid-template-columns: repeat(4, 1fr); gap: 8px; }
        .stamp {
          aspect-ratio: 1 / 1; border-radius: 50%; display: flex; align-items: center; justify-content: center;
          font-size: 16px; border: 2px dashed #cbd5e1; color: #cbd5e1; background: #f8fafc;
        }
        .stamp.on { border: 2px solid #0d9488; color: #fff; background: #0d9488; transform: rotate(-8deg); }
        .ph-reward {
          padding: 10px 12px; border-radius: 14px; background: #ccfbf1; color: #0f766e;
          font-size: 12px; font-weight: 800; display: flex; align-items: center; gap: 8px;
        }

        /* Penataan ulang */
        .skin-black .sidebar-menu > li.header {
          background: transparent !important; color: #64748b !important; font-size: 10.5px;
          font-weight: 800; letter-spacing: .08em; padding: 16px 14px 6px;
        }
        .tab-intro { margin-bottom: 20px; }
        .tab-q {
          display: flex; align-items: center; gap: 10px; padding: 12px 16px;
          background: #e0f2fe; border: 1px solid #bae6fd; border-radius: 12px;
          font-size: 13.5px; font-weight: 600; color: var(--ink);
        }
        .tab-q .fa { color: var(--brand); }
        .tab-kes {
          margin-top: 8px; padding: 12px 16px; background: #fff; border: 1px solid var(--line);
          border-inline-start: 4px solid var(--brand); border-radius: 12px;
          font-size: 13px; line-height: 1.6; color: var(--body);
        }
        .tab-kes b { color: var(--ink); }
        .mulai-lead { font-size: 14.5px; line-height: 1.75; color: var(--ink); margin-bottom: 16px; }
        .mulai-gloss { display: grid; grid-template-columns: repeat(auto-fit, minmax(230px, 1fr)); gap: 12px; }
        .mulai-gloss > div { background: #f8fafc; border: 1px solid var(--line); border-radius: 12px; padding: 12px 14px; font-size: 12.5px; line-height: 1.6; color: var(--body); }
        .mulai-gloss b { display: block; color: var(--ink); font-size: 13px; margin-bottom: 2px; }
        .mulai-thn { font-size: 12px; font-weight: 700; color: var(--muted); margin-bottom: 10px; }
        .mulai-kartu-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: 14px; }
        .mulai-kartu { background: #fff; border: 1px solid var(--line); border-top: 3px solid var(--mk); border-radius: 14px; padding: 16px 18px; }
        .mulai-angka { font-size: 30px; font-weight: 800; color: var(--ink); line-height: 1.1; }
        .mulai-judul { font-size: 12.5px; font-weight: 700; color: var(--mk); margin: 4px 0 6px; }
        .mulai-ket { font-size: 12.5px; color: var(--muted); line-height: 1.5; }
        .mulai-steps { display: grid; gap: 10px; }
        .mulai-step { display: flex; align-items: center; gap: 14px; padding: 12px 16px; background: #fff; border: 1px solid var(--line); border-radius: 12px; }
        .mulai-no { flex-shrink: 0; width: 30px; height: 30px; border-radius: 50%; background: var(--brand); color: #fff; font-weight: 800; font-size: 13px; display: inline-flex; align-items: center; justify-content: center; }
        .mulai-step-body { flex: 1 1 auto; min-width: 0; }
        .mulai-step-t { font-size: 14px; font-weight: 800; color: var(--ink); }
        .mulai-step-d { font-size: 12.5px; color: var(--muted); line-height: 1.5; }

        /* Patch7 tema terang */
        body, .content-wrapper, .right-side {
          background: linear-gradient(180deg, #e6f2fd 0%, #f3f8fe 45%, #eef5fc 100%) !important;
        }
        .skin-black .main-sidebar, .main-sidebar {
          background: linear-gradient(180deg, #f5faff 0%, #e2effc 100%) !important;
          border-right: 1px solid #d3e4f5 !important;
        }
        .skin-black .main-header .logo, .main-header .logo {
          background: #ffffff !important;
          border-bottom: 1px solid #e2ecf6 !important;
          border-right: 1px solid #d3e4f5 !important;
        }
        .skin-black .main-header .logo:hover { background: #ffffff !important; }
        .brand-text { color: #0f2a4a !important; }
        .brand-highlight { color: #0284c7 !important; }
        .brand-icon-wrapper { background: linear-gradient(135deg, #38bdf8, #0284c7) !important; box-shadow: 0 3px 10px rgba(2,132,199,.35) !important; }

        .skin-black .sidebar-menu > li > a {
          color: #4a6384 !important; font-weight: 600;
        }
        .skin-black .sidebar-menu > li:hover > a {
          color: #0369a1 !important; background: rgba(2,132,199,.08) !important;
        }
        .skin-black .sidebar-menu > li.active > a {
          color: #ffffff !important;
          background: linear-gradient(135deg, #0284c7, #0ea5e9) !important;
          box-shadow: 0 6px 14px rgba(2,132,199,.28) !important;
        }
        .skin-black .sidebar-menu > li.active > a > .fa { color: #ffffff !important; }
        .skin-black .sidebar-menu > li.header {
          color: #7b93b0 !important; background: transparent !important;
        }
        .sidebar-menu a[data-value='ringkasan'] > .fa, .sidebar-menu a[data-value='tren'] > .fa,
        .sidebar-menu a[data-value='kelompok'] > .fa { color: #0284c7 !important; }
        .sidebar-menu a[data-value='bisnis'] > .fa, .sidebar-menu a[data-value='produk'] > .fa,
        .sidebar-menu a[data-value='mobile'] > .fa, .sidebar-menu a[data-value='prototipe'] > .fa { color: #0d9488 !important; }
        .sidebar-menu a[data-value='mulai'] > .fa, .sidebar-menu a[data-value='regresi'] > .fa,
        .sidebar-menu a[data-value='data'] > .fa { color: #64748b !important; }
        .skin-black .sidebar-menu > li.active > a > .fa,
        .skin-black .sidebar-menu > li.active > a[data-value] > .fa { color: #ffffff !important; }
        .sidebar-info-card {
          background: #ffffff !important; border: 1px solid #d3e4f5 !important;
          box-shadow: 0 2px 8px rgba(2,132,199,.08);
        }

        .box {
          border: 1px solid #dbe8f5 !important;
          box-shadow: 0 2px 10px rgba(2,132,199,.07) !important;
        }
        .hero, .pro-intro {
          background: linear-gradient(135deg, #e0f2fe 0%, #f0f9ff 100%) !important;
          border: 1px solid #cfe5f8 !important;
        }
        .hero-b { border-color: #bae6fd !important; color: #0369a1 !important; }
        .hero-b-dark { background: #0f2a4a !important; border-color: #0f2a4a !important; color: #fff !important; }
        .tab-q { background: #e0f2fe !important; border-color: #bae6fd !important; }
        .skin-black .main-header .navbar { border-bottom: 1px solid #e2ecf6 !important; }

        /* Patch9 desain ulang */
        body, .content-wrapper, .right-side {
          background:
            radial-gradient(900px 420px at 8% -5%, rgba(14,165,233,.16), transparent 60%),
            radial-gradient(800px 480px at 100% 100%, rgba(13,148,136,.12), transparent 60%),
            #f2f7fc !important;
        }
        .content-wrapper, .right-side { padding: 22px 30px 40px !important; }

        /* Header */
        .main-header .navbar {
          background: rgba(255,255,255,.88) !important;
          backdrop-filter: blur(10px); -webkit-backdrop-filter: blur(10px);
        }
        .lang-selector-container { border-radius: 9999px !important; background: #fff !important; box-shadow: 0 2px 8px rgba(2,132,199,.08); }

        /* Sidebar */
        .skin-black .main-sidebar, .main-sidebar {
          background: #ffffff !important;
          border-right: 1px solid #e3edf7 !important;
          box-shadow: 6px 0 28px rgba(2,132,199,.06) !important;
        }
        .sidebar { padding: 14px 12px !important; }
        .skin-black .sidebar-menu > li > a {
          border-radius: 14px !important; padding: 7px 10px !important; margin-bottom: 4px;
          color: #3d5573 !important; font-size: 13.5px; gap: 12px;
        }
        .sidebar-menu > li > a > i {
          width: 34px !important; height: 34px; line-height: 34px; flex-shrink: 0;
          border-radius: 11px; text-align: center; font-size: 14px !important;
          background: rgba(2,132,199,.10); transition: all .15s ease;
        }
        .sidebar-menu a[data-value='ringkasan'] > i, .sidebar-menu a[data-value='tren'] > i,
        .sidebar-menu a[data-value='kelompok'] > i, .sidebar-menu a[data-value='mulai'] > i {
          background: rgba(2,132,199,.12) !important; color: #0284c7 !important;
        }
        .sidebar-menu a[data-value='bisnis'] > i, .sidebar-menu a[data-value='produk'] > i,
        .sidebar-menu a[data-value='mobile'] > i, .sidebar-menu a[data-value='prototipe'] > i {
          background: rgba(13,148,136,.12) !important; color: #0d9488 !important;
        }
        .sidebar-menu a[data-value='regresi'] > i, .sidebar-menu a[data-value='data'] > i {
          background: rgba(100,116,139,.12) !important; color: #64748b !important;
        }
        .skin-black .sidebar-menu > li:hover > a { background: #f0f7ff !important; }
        .skin-black .sidebar-menu > li.active > a {
          background: linear-gradient(135deg, #0284c7, #14b8a6) !important;
          color: #ffffff !important; box-shadow: 0 8px 18px rgba(2,132,199,.30) !important;
        }
        .skin-black .sidebar-menu > li.active > a > i,
        .skin-black .sidebar-menu > li.active > a[data-value] > i {
          background: rgba(255,255,255,.22) !important; color: #ffffff !important;
        }
        .skin-black .sidebar-menu > li.header {
          font-size: 10px !important; letter-spacing: .14em !important; color: #8aa0ba !important;
          padding: 18px 12px 6px !important;
        }
        .sidebar-info-card.side-legend {
          bottom: 18px !important; background: linear-gradient(145deg, #f0f9ff, #ffffff) !important;
          border: 1px solid #d6e6f7 !important; border-radius: 16px !important; padding: 14px 16px !important;
        }
        .sl-t { font-size: 10px; font-weight: 800; letter-spacing: .14em; text-transform: uppercase; color: #8aa0ba; margin-bottom: 8px; }
        .sl-row { display: flex; align-items: center; gap: 8px; font-size: 12px; font-weight: 700; color: #334155; margin-bottom: 5px; }
        .sl-dot { width: 10px; height: 10px; border-radius: 50%; flex-shrink: 0; }
        .sl-foot { margin-top: 10px; padding-top: 8px; border-top: 1px dashed #d6e6f7; font-size: 10.5px; color: #64748b; font-weight: 600; line-height: 1.4; }

        /* Judul halaman */
        .pg-head { display: flex; align-items: center; gap: 16px; flex-wrap: wrap; margin-bottom: 18px; }
        .pg-ico {
          width: 54px; height: 54px; border-radius: 17px; color: #fff; font-size: 22px;
          display: flex; align-items: center; justify-content: center;
          background: var(--pg, #0284c7); box-shadow: 0 10px 22px rgba(2,132,199,.25);
        }
        .pg-txt { flex: 1 1 260px; min-width: 0; }
        .pg-crumb { font-size: 11px; font-weight: 800; letter-spacing: .12em; text-transform: uppercase; color: var(--pg, #0284c7); }
        .pg-title { font-size: 26px; font-weight: 800; letter-spacing: -.02em; color: #0f2a4a; line-height: 1.15; }
        .pg-sub { font-size: 13px; color: #64748b; }
        .pg-badges { display: flex; gap: 8px; flex-wrap: wrap; }
        .pg-b { font-size: 11.5px; font-weight: 700; padding: 5px 12px; border-radius: 9999px; background: #fff; border: 1px solid #d6e6f7; color: #3d5573; }

        /* Kotak dan KPI */
        .box {
          border: none !important; border-radius: 20px !important;
          background: rgba(255,255,255,.93) !important;
          box-shadow: 0 1px 2px rgba(15,42,74,.04), 0 12px 32px rgba(2,132,199,.08) !important;
          padding: 20px 22px !important;
        }
        .box-header { border-bottom: none !important; padding: 0 0 10px 0 !important; margin-bottom: 6px !important; }
        .box-header .box-title { font-size: 15px !important; font-weight: 800 !important; }
        .box-header .box-title > i {
          width: 30px; height: 30px; line-height: 30px; text-align: center; border-radius: 10px;
          background: linear-gradient(135deg, #e0f2fe, #ccfbf1); color: #0284c7 !important; font-size: 13px !important;
        }
        .modern-kpi {
          border: none !important; border-radius: 20px !important;
          background: linear-gradient(145deg, var(--kpi-soft) 0%, #ffffff 78%) !important;
          box-shadow: 0 10px 28px rgba(2,132,199,.10) !important;
        }
        .modern-kpi::before { display: none !important; }
        .kpi-icon-pill {
          width: 44px !important; height: 44px !important; border-radius: 14px !important;
          background: var(--kpi-accent) !important; color: #ffffff !important; font-size: 18px !important;
          box-shadow: 0 6px 14px rgba(0,0,0,.12);
        }
        .tab-q {
          display: inline-flex !important; background: #ffffff !important; border: 1px solid #d6e6f7 !important;
          border-radius: 9999px !important; padding: 8px 16px !important; font-size: 12.5px !important;
          box-shadow: 0 2px 8px rgba(2,132,199,.06);
        }
        .tab-kes {
          background: linear-gradient(90deg, #e0f2fe, #ffffff) !important; border: none !important;
          border-inline-start: 4px solid #0284c7 !important; border-radius: 14px !important; margin-top: 10px !important;
        }
        .nav-pills > li > a {
          border-radius: 9999px; padding: 6px 14px; font-weight: 700; font-size: 12.5px; color: #4a6384; margin-inline-end: 4px;
        }
        .nav-pills > li.active > a, .nav-pills > li.active > a:hover, .nav-pills > li.active > a:focus {
          background: #0284c7 !important; color: #ffffff !important;
        }
        details.cara, details.home-gloss {
          background: #ffffff; border: 1px solid #d6e6f7; border-radius: 14px; padding: 10px 16px; margin-bottom: 16px;
          font-size: 12.5px; color: #475569; line-height: 1.6;
        }
        details.cara summary, details.home-gloss summary { cursor: pointer; font-weight: 800; color: #0369a1; outline: none; }

        /* Beranda */
        .home-hero {
          position: relative; overflow: hidden; border-radius: 26px; padding: 34px 36px; margin-bottom: 24px; color: #ffffff;
          background: linear-gradient(120deg, #0369a1 0%, #0284c7 45%, #0d9488 100%);
          box-shadow: 0 22px 50px rgba(2,132,199,.30);
          display: grid; grid-template-columns: minmax(0, 1.05fr) minmax(0, 1fr); gap: 26px; align-items: center;
        }
        .home-hero::before {
          content: ''; position: absolute; width: 420px; height: 420px; border-radius: 50%;
          right: -120px; top: -170px; background: rgba(255,255,255,.08); pointer-events: none;
        }
        .home-kick { font-size: 11.5px; font-weight: 800; letter-spacing: .14em; text-transform: uppercase; opacity: .85; }
        .home-h1 { font-size: 34px; font-weight: 800; line-height: 1.12; letter-spacing: -.03em; margin: 8px 0 10px; color: #ffffff; }
        .home-p { font-size: 14px; line-height: 1.6; opacity: .92; max-width: 520px; }
        .home-stats { display: flex; gap: 12px; flex-wrap: wrap; margin-top: 22px; }
        .home-stat {
          background: rgba(255,255,255,.14); border: 1px solid rgba(255,255,255,.25); border-radius: 18px;
          padding: 12px 18px; min-width: 112px; backdrop-filter: blur(6px);
        }
        .home-stat-n { font-size: 30px; font-weight: 800; line-height: 1; }
        .home-stat-l { font-size: 11.5px; font-weight: 700; opacity: .9; margin-top: 4px; }
        .home-map { position: relative; background: rgba(255,255,255,.97); border-radius: 20px; padding: 10px 10px 6px; }
        .home-legend { display: flex; gap: 16px; flex-wrap: wrap; justify-content: center; font-size: 11.5px; font-weight: 700; color: #334155; padding: 2px 0 6px; }
        .home-legend i { display: inline-block; width: 10px; height: 10px; border-radius: 50%; margin-inline-end: 6px; }
        .home-sec { font-size: 12px; font-weight: 800; letter-spacing: .14em; text-transform: uppercase; color: #64748b; margin: 6px 2px 12px; }
        .home-flow { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 16px; margin-bottom: 24px; }
        .flow-card {
          display: flex; align-items: center; gap: 14px; padding: 16px 18px; background: #ffffff; border-radius: 20px;
          border: 1px solid #e3edf7; box-shadow: 0 8px 22px rgba(2,132,199,.07); position: relative;
        }
        .flow-no {
          position: absolute; top: -10px; left: 16px; width: 24px; height: 24px; border-radius: 50%;
          background: var(--tc); color: #fff; font-size: 12px; font-weight: 800;
          display: flex; align-items: center; justify-content: center;
        }
        .flow-ico {
          width: 46px; height: 46px; border-radius: 14px; flex-shrink: 0; font-size: 19px;
          display: flex; align-items: center; justify-content: center;
          background: color-mix(in srgb, var(--tc) 14%, #fff); color: var(--tc);
        }
        .home-tiles { display: grid; grid-template-columns: repeat(auto-fill, minmax(210px, 1fr)); gap: 14px; margin-bottom: 22px; }
        a.home-tile {
          display: flex; flex-direction: column; gap: 6px; padding: 18px; background: #ffffff; border-radius: 20px;
          text-decoration: none !important; color: #0f2a4a !important; border: 1px solid #e3edf7; border-top: 4px solid var(--tc);
          box-shadow: 0 8px 22px rgba(2,132,199,.07); transition: transform .18s ease, box-shadow .18s ease;
        }
        a.home-tile:hover { transform: translateY(-4px); box-shadow: 0 16px 34px rgba(2,132,199,.16); }
        .tile-ico {
          width: 42px; height: 42px; border-radius: 13px; display: flex; align-items: center; justify-content: center;
          background: color-mix(in srgb, var(--tc) 14%, #fff); color: var(--tc); font-size: 18px;
        }
        .tile-t { font-size: 15px; font-weight: 800; color: #0f2a4a; }
        .tile-d { font-size: 12px; color: #64748b; line-height: 1.45; }
        .tile-go { margin-top: auto; padding-top: 6px; font-size: 11.5px; font-weight: 800; color: var(--tc); }

        /* Papan kelompok */
        .kb-grid { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 16px; align-items: start; }
        .kb-col {
          background: linear-gradient(180deg, var(--nc-bg), #ffffff 60%); border: 1px solid #e3edf7;
          border-top: 5px solid var(--nc); border-radius: 20px; padding: 16px;
        }
        .kb-head { display: flex; gap: 12px; align-items: flex-start; margin-bottom: 14px; }
        .kb-ico {
          width: 38px; height: 38px; border-radius: 12px; flex-shrink: 0; color: #fff; background: var(--nc);
          display: flex; align-items: center; justify-content: center; box-shadow: 0 6px 14px rgba(0,0,0,.12);
        }
        .kb-title { font-weight: 800; font-size: 15px; color: var(--nc); }
        .kb-sub { font-size: 11.5px; color: #64748b; line-height: 1.45; margin-top: 2px; }
        .kb-count { margin-inline-start: auto; font-size: 24px; font-weight: 800; color: var(--nc); line-height: 1; }
        .kb-cards { display: grid; gap: 12px; }
        .kb-pol { margin-top: 14px; border-top: 1px dashed #cbd5e1; padding-top: 10px; font-size: 12.5px; }
        .kb-pol summary { cursor: pointer; font-weight: 800; color: var(--nc); outline: none; }
        .kb-pol ul { margin: 8px 0 0; padding-inline-start: 18px; line-height: 1.65; color: #334155; }

        /* Peluang bisnis */
        .bz-card { border-radius: 22px; overflow: hidden; background: #ffffff; border: 1px solid #e3edf7; box-shadow: 0 12px 30px rgba(2,132,199,.10); margin-bottom: 20px; }
        .bz-head { padding: 18px 22px; color: #fff; background: linear-gradient(120deg, var(--bz), var(--bz2)); display: flex; gap: 14px; align-items: center; }
        .bz-ico { width: 46px; height: 46px; border-radius: 14px; background: rgba(255,255,255,.2); display: flex; align-items: center; justify-content: center; font-size: 20px; flex-shrink: 0; }
        .bz-t { font-size: 18px; font-weight: 800; line-height: 1.2; }
        .bz-s { font-size: 12px; opacity: .92; }
        .bz-tag { margin-inline-start: auto; font-size: 10.5px; font-weight: 800; padding: 4px 10px; border-radius: 9999px; background: rgba(255,255,255,.22); white-space: nowrap; }
        .bz-body { padding: 4px 22px 18px; }
        .bz-lbl { font-size: 11px; font-weight: 800; letter-spacing: .12em; text-transform: uppercase; color: #64748b; margin: 16px 0 8px; }
        .bz-trio, .bz-ev { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 10px; }
        .bz-tile { background: color-mix(in srgb, var(--bz) 8%, #fff); border-radius: 16px; padding: 12px 10px; text-align: center; }
        .bz-tile > i { font-size: 20px; color: var(--bz); }
        .bz-tile b { display: block; font-size: 10.5px; text-transform: uppercase; letter-spacing: .08em; color: #64748b; margin-top: 6px; }
        .bz-tile span { display: block; font-size: 12.5px; font-weight: 700; color: #0f2a4a; line-height: 1.4; margin-top: 2px; }
        .bz-stat { border: 1px dashed color-mix(in srgb, var(--bz) 55%, #fff); border-radius: 14px; padding: 10px 8px; text-align: center; }
        .bz-stat-n { font-size: 18px; font-weight: 800; color: var(--bz); line-height: 1.2; }
        .bz-stat-l { font-size: 11px; color: #64748b; font-weight: 600; line-height: 1.35; margin-top: 2px; }
        .bz-note { font-size: 12px; color: #64748b; margin-top: 10px; line-height: 1.5; }
        .rs-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(230px, 1fr)); gap: 12px; margin-bottom: 20px; }
        .rs-card { background: #ffffff; border: 1px solid #e3edf7; border-radius: 16px; padding: 14px 16px; display: flex; gap: 12px; box-shadow: 0 6px 16px rgba(2,132,199,.05); }
        .rs-ico { width: 38px; height: 38px; border-radius: 12px; flex-shrink: 0; display: flex; align-items: center; justify-content: center; background: #fef3c7; color: #b45309; }
        .rs-t { font-weight: 800; font-size: 13px; color: #0f2a4a; }
        .rs-d { font-size: 12px; color: #64748b; line-height: 1.5; margin-top: 2px; }

        @media (max-width: 991px) {
          .home-hero { grid-template-columns: 1fr; padding: 26px 22px; }
          .home-flow, .bz-trio, .bz-ev { grid-template-columns: 1fr; }
        }
        @media (max-width: 1199px) { .kb-grid { grid-template-columns: 1fr; } }

        @media (max-width: 767px) {
          .main-header .navbar { margin-left: 0 !important; }
          body.rtl-mode .main-header .navbar { margin-right: 0 !important; }
          .lang-nav-item { padding: 0 8px; }
          .lang-selector-container { width: 140px; }
          .lang-selector-container .selectize-control { width: 110px !important; }
          .content-wrapper, .right-side { padding: 16px 14px !important; }
          .modern-kpi { height: auto; min-height: 140px; padding: 18px; }
          .modern-kpi .kpi-val { font-size: 24px; }
        }
")),

      tags$script(HTML('
      
        // Sinkronisasi teks menu sidebar dengan bahasa aktif.
        // Teks terakhir disimpan lalu diterapkan ulang bila DOM sidebar berubah,
        // sehingga tidak tertimpa teks awal (Indonesia) dari render statis.
        (function() {
          var terakhir = null;
          var terdaftar = false;
          var tabs = ["ringkasan", "tren", "kelompok", "bisnis", "regresi", "data"];

          function terapkan() {
            if (!terakhir) return;
            tabs.forEach(function(tab) {
              var el = document.querySelector(".sidebar-menu a[data-value=" + tab + "] span");
              var teks = terakhir[tab];
              if (el && teks && el.textContent !== teks) el.textContent = teks;
            });
            document.documentElement.lang = String(terakhir.lang).replace("_", "-");
            if (document.body) document.body.classList.toggle("rtl-mode", terakhir.lang === "ar");
          }

          function daftar() {
            if (terdaftar || !window.Shiny || !Shiny.addCustomMessageHandler) return;
            terdaftar = true;
            Shiny.addCustomMessageHandler("updateSidebarText", function(data) {
              terakhir = data;
              terapkan();
            });
          }

          function pasangPengamat() {
            var menu = document.querySelector(".sidebar-menu");
            if (menu && window.MutationObserver) {
              new MutationObserver(terapkan).observe(menu, { childList: true, subtree: true, characterData: true });
            }
          }

          daftar();
          if (window.jQuery) {
            jQuery(document).on("shiny:connected", daftar);
            jQuery(function() { daftar(); pasangPengamat(); });
          } else {
            document.addEventListener("DOMContentLoaded", function() { daftar(); pasangPengamat(); });
          }
        })();
      '))
    ),
    
    tags$head(tags$link(rel = "stylesheet", href = "gtranslate.css"), tags$script(src = "gtranslate.js")),
    tags$div(id = "google_translate_element"),
    uiOutput("hero_banner"),
    conditionalPanel("input.tabs == 'mulai'", uiOutput("country_strip")),
    tabItems(
      # TAB 1: RINGKASAN & BEBAN
      tabItem("ringkasan", tab_intro("Which countries are most burdened by tourists, and which are still quiet?", "kes_ringkasan"),
        uiOutput("chip_ring"),
        fluidRow(
          column(3, uiOutput("kpi_negara")),
          column(3, uiOutput("kpi_over")),
          column(3, uiOutput("kpi_under")),
          column(3, uiOutput("kpi_top"))
        ),
        fluidRow(
          box(
            width = 4,
            title = uiOutput("title_ring_param", inline = TRUE),
            selectInput("th_ring", "Pilih Tahun Analisis:", choices = NULL, width = "100%"),
            uiOutput("ui_avg_rasio_banner"),
            uiOutput("ui_donut_subhead"),
            plotlyOutput("p_donut", height = 250)
          ),
          box(
            width = 8,
            title = uiOutput("title_ring_bar", inline = TRUE),
            plotlyOutput("p_rasio", height = 440)
          )
        )
      ),
      
      # TAB 2: TREN MULTITAHUN
      tabItem("tren", tab_intro("How has tourist density in each country changed over the years?", "kes_tren"),
        fluidRow(
          box(
            width = 3,
            title = uiOutput("title_tren_cfg", inline = TRUE),
            selectInput(
              "var_tren", "Indikator Utama:",
              c("Kedatangan turis (jiwa)" = "kedatangan_turis",
                "Rasio turis per penduduk" = "rasio_turis_penduduk",
                "Kepadatan turis (per km²)" = "kepadatan_turis_km2",
                "Pertumbuhan turis (%)" = "pertumbuhan_turis")
            ),
            uiOutput("tren_action_buttons"),
            tags$div(
              style = "max-height: 290px; overflow-y: auto; padding: 10px 14px; border: 1.5px solid #99f6e4; border-radius: 12px; background: #f0fdfa;",
              checkboxGroupInput("neg_tren", "Pilihan Negara:", choices = NULL)
            )
          ),
          box(
            width = 9,
            title = uiOutput("title_tren_chart", inline = TRUE),
            plotlyOutput("p_tren", height = 470)
          )
        )
      ),
      
      # TAB 3: KELOMPOK & STRATEGI
      tabItem("kelompok", tab_intro("Which countries fall into Over tourism, Balanced, or Undertourism, and which policies fit?", "kes_kelompok"),
        fluidRow(
          box(
            width = 4,
            title = uiOutput("title_kel_filter", inline = TRUE),
            selectInput("th_kel", "Pilih Tahun Analisis:", choices = NULL, width = "100%"),
            uiOutput("ui_quadrant_info")
          ),
          box(
            width = 8,
            title = uiOutput("title_kel_table", inline = TRUE),
            DTOutput("t_kel")
          )
        ),
        fluidRow(
          box(
            width = 12,
            title = uiOutput("title_kel_recom", inline = TRUE),
            uiOutput("rekom")
          )
        )
      ),
      
      # TAB 4: PELUANG & STRATEGI BISNIS
      tabItem("bisnis", tab_intro("Which business can actually solve this problem, and who pays?"),
        fluidRow(
          column(6, uiOutput("bis2_over")),
          column(6, uiOutput("bis2_under"))
        ),
        tags$div(class = "home-sec", style = "margin-top:10px;", "Risks to address"),
        uiOutput("bis2_risiko")
      ),

      # TAB: PRODUK BALANCEPASS
      tabItem("produk", tab_intro("What does the product that could become the business look like?"),
        fluidRow(
          box(
            width = 12,
            title = tagList(icon("ticket-alt"), tags$span(style = "margin-inline-start:6px;", "BalancePass Product")),
            tags$div(
              class = "prod-hero",
              tags$div(
                class = "prod-text",
                tags$p("BalancePass adalah aplikasi pengelola kepadatan wisata. ",
                       "Di negara over tourism ia membatasi kunjungan lewat slot dan kuota, lalu mengalihkan turis ke destinasi penyangga. ",
                       "Di negara undertourism ia mengajak turis menjelajah situs warisan yang masih sepi lewat paspor stempel."),
                tags$ul(
                  class = "prod-list",
                  tags$li("Tiket QR dengan slot masuk dan sisa kuota harian."),
                  tags$li("Paspor warisan dengan stempel situs UNESCO dan hadiah diskon."),
                  tags$li("Simulasi dampak ke rasio turis per penduduk.")
                ),
                tags$div(
                  class = "prod-btns",
                  tags$a(href = "balancepass.html", target = "_blank", rel = "noopener",
                         class = "btn-modern btn-modern-primary",
                         icon("external-link-alt"), "Buka prototipe layar penuh"),
                  actionButton("pass_ke_proto", "Coba simulasi bisnisnya",
                               class = "btn-modern btn-modern-default", icon = icon("rocket"))
                )
              ),
              tags$div(
                class = "prod-frame",
                tags$iframe(src = "balancepass.html", title = "Pratinjau prototipe BalancePass", loading = "lazy")
              )
            )
          )
        )
      ),

      # TAB: APLIKASI MOBILE
      tabItem("mobile", tab_intro("What does the BalancePass app look like on a tourist phone?"),
        fluidRow(
          box(
            width = 4,
            title = tagList(icon("sliders-h"), tags$span(style = "margin-inline-start:6px;", "Screen Settings")),
            selectInput("mob_over", "Screen 1: over tourism country", choices = NULL, width = "100%"),
            sliderInput("mob_pakai", "Quota used today (%)", 0, 100, 72, step = 1, width = "100%"),
            tags$hr(style = "margin: 14px 0; border-color: #f1f5f9;"),
            selectInput("mob_under", "Screen 2: undertourism country", choices = NULL, width = "100%"),
            sliderInput("mob_stamp", "Stamps collected", 0, 8, 5, step = 1, width = "100%"),
            tags$div(
              class = "pro-note",
              tags$b("How to read: "),
              "One app, two sides. Screen 1 controls visits in a country with too many tourists. ",
              "Screen 2 encourages tourists to explore heritage sites in a country that is still quiet. ",
              "Country name, year, and number of UNESCO sites come from the dashboard data. ",
              "The daily quota (85% of average arrivals per day), slot times, and discounts are simulation assumptions."
            )
          ),
          box(
            width = 8,
            title = tagList(icon("mobile-alt"), tags$span(style = "margin-inline-start:6px;", "BalancePass App Mockup")),
            tags$div(
              class = "phones",
              tags$div(class = "phone-col",
                       tags$div(class = "phone-cap", "Screen 1 - Quota ticket"),
                       uiOutput("mob_phone_over")),
              tags$div(class = "phone-col",
                       tags$div(class = "phone-cap", "Screen 2 - Heritage passport"),
                       uiOutput("mob_phone_under"))
            )
          )
        )
      ),

      # TAB: MULAI DI SINI
      tabItem(
        "mulai",
        tags$div(
          class = "home-hero",
          tags$div(
            tags$div(class = "home-kick", "Tourism Balance Dashboard"),
            tags$h1(class = "home-h1", "Balanced tourism, not just crowded tourism"),
            tags$p(class = "home-p",
                   "Some countries are flooded with tourists, others stay quiet despite rich cultural heritage. ",
                   "This dashboard maps both, then tests businesses that can balance them."),
            uiOutput("home_stats")
          ),
          tags$div(
            class = "home-map",
            plotlyOutput("home_map", height = 300),
            tags$div(
              class = "home-legend",
              tags$span(tags$i(style = "background:#f43f5e;"), "Over tourism"),
              tags$span(tags$i(style = "background:#f59e0b;"), "Balanced"),
              tags$span(tags$i(style = "background:#0d9488;"), "Undertourism")
            )
          )
        ),
        tags$div(class = "home-sec", "Dashboard flow"),
        tags$div(
          class = "home-flow",
          tags$div(class = "flow-card", style = "--tc:#0284c7;",
                   tags$span(class = "flow-no", "1"), tags$span(class = "flow-ico", icon("search-location")),
                   tags$div(tags$div(class = "tile-t", "Find the problem"), tags$div(class = "tile-d", "Map, trends, and country grouping"))),
          tags$div(class = "flow-card", style = "--tc:#0d9488;",
                   tags$span(class = "flow-no", "2"), tags$span(class = "flow-ico", icon("lightbulb")),
                   tags$div(tags$div(class = "tile-t", "Design the solution"), tags$div(class = "tile-d", "Two business models with clear payers"))),
          tags$div(class = "flow-card", style = "--tc:#f59e0b;",
                   tags$span(class = "flow-no", "3"), tags$span(class = "flow-ico", icon("flask")),
                   tags$div(tags$div(class = "tile-t", "Test with numbers"), tags$div(class = "tile-d", "Profit and impact simulation")))
        ),
        tags$div(class = "home-sec", "Country spotlight"),
        uiOutput("home_strip"),
        tags$div(class = "home-sec", "Explore"),
        tags$div(
          class = "home-tiles",
          ubin("nav_ringkasan", "chart-pie", "Problem Map", "Tourist burden ranking by country", "#0284c7"),
          ubin("nav_tren", "chart-line", "Multi-Year Trends", "Density change each year", "#0284c7"),
          ubin("nav_kelompok", "shield-alt", "Groups", "Board of three country groups", "#0284c7"),
          ubin("nav_bisnis", "briefcase", "Business Opportunities", "Two models and their evidence", "#0d9488"),
          ubin("nav_produk", "ticket-alt", "Product", "The BalancePass product", "#0d9488"),
          ubin("nav_mobile", "mobile-alt", "Mobile App", "Mockup on a phone screen", "#0d9488"),
          ubin("nav_simulasi", "rocket", "Business Simulation", "Is it profitable and does it make an impact?", "#0d9488"),
          ubin("nav_regresi", "calculator", "Statistical Analysis", "Economic factors vs tourists", "#64748b")
        ),
        tags$details(
          class = "home-gloss",
          tags$summary(icon("question-circle"), " What do the terms in this dashboard mean?"),
          tags$div(
            class = "mulai-gloss",
            tags$div(tags$b("Tourist-to-resident ratio"), "Number of tourists divided by population. The higher, the more crowded with tourists."),
            tags$div(tags$b("Over tourism"), "Ratio and tourist density are in the top 25%. Thresholds are computed from all the data (10 countries x 10 years), not per year."),
            tags$div(tags$b("Undertourism"), "Ratio is in the bottom 25% (threshold from all the data), but UNESCO sites are above the median."),
            tags$div(tags$b("Balanced"), "Not extreme on the measures above. This is not proof that tourism is already balanced.")
          )
        )
      ),

      # TAB: PROTOTIPE BISNIS
      tabItem("prototipe", tab_intro("If this business ran, would it be profitable, and would the tourism problem shrink?"),
        tags$details(
          class = "cara",
          tags$summary(icon("info-circle"), " How to read this simulation"),
          tags$p("Dashboard data (tourist arrivals and tourism receipts) is used as country context. ",
                 "The business runs at site or city level, not for the whole country. ",
                 "Other numbers are assumptions you can change. In the report, write a reason or benchmark for each assumption.")
        ),
        fluidRow(
          box(
            width = 4,
            title = tagList(icon("sliders-h"), tags$span(style = "margin-inline-start:6px;", "Parameter")),
            selectInput("pro_model", "Business model:",
                        c("Smart Visit Manager (Over tourism)" = "A",
                          "Heritage Discovery Pass (Undertourism)" = "B"),
                        width = "100%"),
            selectInput("th_pro", "Data year:", choices = NULL, width = "100%"),
            selectInput("pro_negara", "Country context:", choices = NULL, width = "100%"),
            conditionalPanel(
              "input.pro_model == 'A'",
              tabsetPanel(
                id = "tabs_param_a", type = "pills",
                tabPanel("Sites",
                  tags$div(style = "height:10px;"),
                  sliderInput("s_n", "Number of sites using the platform", 1, 30, 5, step = 1, width = "100%"),
                  sliderInput("s_vis", "Visits per site per year (million)", 0.2, 6, 1.5, step = 0.1, width = "100%"),
                  sliderInput("s_pf", "Peak-day surge (x normal day)", 1.2, 3.5, 2, step = 0.1, width = "100%"),
                  sliderInput("s_dp", "Number of peak days per year", 30, 180, 90, step = 5, width = "100%"),
                  sliderInput("s_cap", "Site carrying capacity (people per day)", 1000, 20000, 6000, step = 500, width = "100%")
                ),
                tabPanel("Policy",
                  tags$div(style = "height:10px;"),
                  sliderInput("s_geser", "Excess shifted to quiet days or hours (%)", 0, 100, 50, step = 5, width = "100%"),
                  sliderInput("s_alih", "Excess redirected to buffer destinations (%)", 0, 100, 30, step = 5, width = "100%"),
                  sliderInput("s_levy", "Peak-day levy per visitor (USD)", 0, 15, 5, step = 1, width = "100%"),
                  sliderInput("s_porsi", "Spending lost if cancelled (% of spend per tourist)", 1, 30, 10, step = 1, width = "100%")
                ),
                tabPanel("Business",
                  tags$div(style = "height:10px;"),
                  sliderInput("s_fee", "Platform fee per ticket (USD)", 0.2, 3, 0.8, step = 0.1, width = "100%"),
                  sliderInput("s_vc", "Variable cost per ticket (USD)", 0, 1, 0.2, step = 0.05, width = "100%"),
                  sliderInput("s_lis", "Annual license per site (thousand USD)", 0, 100, 25, step = 5, width = "100%"),
                  sliderInput("s_adopsi", "Tickets booked via platform (%)", 50, 100, 90, step = 5, width = "100%"),
                  sliderInput("s_fix", "Annual fixed cost (million USD)", 0.2, 10, 2, step = 0.1, width = "100%")
                )
              )
            ),
            conditionalPanel(
              "input.pro_model == 'B'",
              tabsetPanel(
                id = "tabs_param_b", type = "pills",
                tabPanel("Market",
                  tags$div(style = "height:10px;"),
                  sliderInput("b_bud", "Culture-interested tourists (% of arrivals)", 10, 70, 40, step = 5, width = "100%"),
                  sliderInput("b_peng", "Pass buyers among culture tourists (%)", 0.2, 10, 1.5, step = 0.1, width = "100%"),
                  sliderInput("b_hrg", "Pass price (USD)", 10, 150, 40, step = 5, width = "100%")
                ),
                tabPanel("Impact",
                  tags$div(style = "height:10px;"),
                  sliderInput("b_nsit", "Number of partner quiet sites", 3, 100, 20, step = 1, width = "100%"),
                  sliderInput("b_kun", "Sites visited per Pass holder", 1, 6, 3, step = 1, width = "100%"),
                  sliderInput("b_add", "Visits that are truly additional (%)", 10, 100, 50, step = 5, width = "100%"),
                  sliderInput("b_base", "Quiet-site visits before the program (per year)", 5000, 200000, 30000, step = 5000, width = "100%")
                ),
                tabPanel("Business",
                  tags$div(style = "height:10px;"),
                  sliderInput("b_bag", "Revenue share to sites and SMEs (%)", 20, 90, 60, step = 5, width = "100%"),
                  sliderInput("b_vc", "Variable cost per Pass (USD)", 0, 10, 2, step = 0.5, width = "100%"),
                  sliderInput("b_fix", "Annual fixed cost (million USD)", 0.2, 10, 1, step = 0.1, width = "100%")
                )
              )
            )
          ),
          box(
            width = 8,
            title = tagList(icon("rocket"), tags$span(style = "margin-inline-start:6px;", "Simulation Results")),
            uiOutput("pro_kpis"),
            plotlyOutput("pro_chart", height = 300),
            uiOutput("pro_note")
          )
        ),
        fluidRow(
          box(
            width = 12,
            title = tagList(icon("th-large"), tags$span(style = "margin-inline-start:6px;", "Business Model Canvas")),
            uiOutput("pro_canvas")
          )
        )
      ),

      # # TAB 5: MODEL REGRESI
      tabItem("regresi", tab_intro("Are factors such as GDP, flights, and UNESCO sites related to tourists per resident? (statistical association, not causation)"),
        uiOutput("cek_data"),
        fluidRow(
          box(
            width = 4,
            title = uiOutput("title_reg_spec", inline = TRUE),
            selectInput(
              "x_reg", "Variabel Penjelas (X):",
              c("PDB per kapita (USD)" = "pdb_per_kapita",
                "Jumlah penumpang penerbangan" = "jumlah_penerbangan",
                "Indeks daya saing wisata (WEF)" = "indeks_daya_saing_wisata",
                "Jumlah situs UNESCO" = "jumlah_situs_unesco",
                "Emisi CO2 (metrik ton)" = "emisi_co2")
            ),
            checkboxInput("log_reg", "Transformasi Skala Logaritmik (Log-Log Model)", value = TRUE),
            uiOutput("ui_reg_dep_desc"),
            tags$hr(style = "margin: 18px 0; border-color: #f1f5f9;"),
            uiOutput("reg_kpi_cards")
          ),
          box(
            width = 8,
            title = uiOutput("title_reg_chart", inline = TRUE),
            plotlyOutput("p_reg", height = 380),
            tags$div(
              style = "margin-top: 14px;",
              tags$details(
                uiOutput("ui_reg_summary_toggle"),
                tags$div(
                  style = "margin-top: 10px;",
                  verbatimTextOutput("sum_reg")
                )
              )
            )
          )
        )
      ),
      
      # TAB 5: DATASET LENGKAP
      tabItem("data", tab_intro("What data does this dashboard use?"),
        fluidRow(
          box(
            width = 12,
            title = uiOutput("title_data_box", inline = TRUE),
            uiOutput("ui_data_header"),
            DTOutput("t_data")
          )
        )
      )
    )
  )
)

# ---------------------------------------------------------------------
# 4. LOGIKA SERVER REAKTIF
# ---------------------------------------------------------------------
server <- function(input, output, session) {
  
  dat <- reactive(hitung_kelompok(muat_data()))
  
  get_lang <- reactive({
    l <- input$lang
    if (is.null(l) || !l %in% names(i18n)) "en" else l
  })
  
  # Sinkronisasi pilihan tahun dan negara
  observe({
    d <- dat()
    th <- sort(unique(d$tahun), decreasing = TRUE)
    ng <- sort(unique(d$negara))
    updateSelectInput(session, "th_ring", choices = th, selected = th[1])
    updateSelectInput(session, "th_kel",  choices = th, selected = th[1])
    updateSelectInput(session, "th_bis",  choices = th, selected = th[1])
    updateCheckboxGroupInput(session, "neg_tren", choices = ng, selected = ng)
  })
  
  # Penanganan pergantian bahasa secara menyeluruh
  observeEvent(input$lang, {
    l <- get_lang()
    
    # 1. Update teks sidebar menu via Javascript
    session$sendCustomMessage("updateSidebarText", list(
      ringkasan = tr("menu_ringkasan", l),
      tren      = tr("menu_tren", l),
      kelompok  = tr("menu_kelompok", l),
      bisnis    = tr("menu_peluang", l),
      regresi   = tr("menu_regresi", l),
      data      = tr("menu_data", l),
      lang      = l
    ))
    
    # 2. Update label input kontrol
    updateSelectInput(session, "th_ring", label = tr("lbl_select_year", l))
    updateSelectInput(session, "th_kel",  label = tr("lbl_select_year", l))
    updateSelectInput(session, "th_bis",  label = tr("lbl_select_year", l))
    
    # Update pilihan indikator tren
    ind_choices <- setNames(
      c("kedatangan_turis", "rasio_turis_penduduk", "kepadatan_turis_km2", "pertumbuhan_turis"),
      c(tr("ind_kedatangan", l), tr("ind_rasio", l), tr("ind_kepadatan", l), tr("ind_pertumbuhan", l))
    )
    sel_var <- if (!is.null(input$var_tren)) input$var_tren else "kedatangan_turis"
    updateSelectInput(session, "var_tren", label = tr("lbl_trend_ind", l), choices = ind_choices, selected = sel_var)
    
    updateCheckboxGroupInput(session, "neg_tren", label = tr("lbl_select_countries", l))
    
    # Update variabel regresi
    reg_choices <- setNames(
      c("pdb_per_kapita", "jumlah_penerbangan", "indeks_daya_saing_wisata", "jumlah_situs_unesco", "emisi_co2"),
      c(tr("reg_x_pdb", l), tr("reg_x_penerbangan", l), tr("reg_x_wef", l), tr("reg_x_unesco", l), tr("reg_x_co2", l))
    )
    sel_x <- if (!is.null(input$x_reg)) input$x_reg else "pdb_per_kapita"
    updateSelectInput(session, "x_reg", label = tr("lbl_reg_x", l), choices = reg_choices, selected = sel_x)
    
    updateCheckboxInput(session, "log_reg", label = tr("label_reg_log", l))
    session$sendCustomMessage("gtranslate", list(lang = l))
  }, ignoreInit = FALSE)
  
  observeEvent(input$btn_select_all, {
    ng <- sort(unique(dat()$negara))
    updateCheckboxGroupInput(session, "neg_tren", selected = ng)
  })
  
  observeEvent(input$btn_clear_all, {
    updateCheckboxGroupInput(session, "neg_tren", selected = character(0))
  })
  
  d_ring <- reactive({ 
    req(input$th_ring)
    filter(dat(), tahun == as.integer(input$th_ring)) 
  })
  
  d_kel <- reactive({ 
    req(input$th_kel)
    filter(dat(), tahun == as.integer(input$th_kel)) 
  })
  
  d_bis <- reactive({ 
    req(input$th_bis)
    filter(dat(), tahun == as.integer(input$th_bis)) 
  })
  
  # Sinkronisasi tahun dua arah antara Kelompok dan Bisnis
  observeEvent(input$th_kel, {
    if (!is.null(input$th_bis) && input$th_bis != input$th_kel) {
      updateSelectInput(session, "th_bis", selected = input$th_kel)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$th_bis, {
    if (!is.null(input$th_kel) && input$th_kel != input$th_bis) {
      updateSelectInput(session, "th_kel", selected = input$th_bis)
    }
  }, ignoreInit = TRUE)
  
  # Sidebar Bottom Info Widget
  output$sidebar_info_widget <- renderUI({
    l <- get_lang()
    tags$div(
      class = "sidebar-info-card",
      tags$div(style = "color: #64748b; font-size: 10.5px; font-weight: 800; text-transform: uppercase; letter-spacing: 0.05em;", tr("sidebar_course", l)),
      tags$div(style = "color: #0f172a; font-size: 14px; font-weight: 800; margin-top: 3px;", tr("sidebar_group", l)),
      tags$div(style = "color: #0d9488; font-size: 11.5px; font-weight: 700; margin-top: 6px; display: inline-flex; align-items: center; gap: 6px; background: #ccfbf1; padding: 3px 8px; border-radius: 6px;", 
               tags$i(class = "fa fa-globe"), tr("sidebar_panel", l))
    )
  })
  
  # Judul Box Reaktif
  output$title_ring_param <- renderUI({ l <- get_lang(); tagList(icon("sliders-h"), tags$span(style="margin-inline-start:6px;", tr("box_ring_param", l))) })
  output$title_ring_bar   <- renderUI({ l <- get_lang(); tagList(icon("chart-bar"), tags$span(style="margin-inline-start:6px;", tr("box_ring_bar", l))) })
  output$title_tren_cfg   <- renderUI({ l <- get_lang(); tagList(icon("sliders-h"), tags$span(style="margin-inline-start:6px;", tr("box_tren_cfg", l))) })
  output$title_tren_chart <- renderUI({ l <- get_lang(); tagList(icon("chart-line"), tags$span(style="margin-inline-start:6px;", tr("box_tren_chart", l))) })
  output$title_kel_filter <- renderUI({ l <- get_lang(); tagList(icon("filter"), tags$span(style="margin-inline-start:6px;", tr("box_kel_filter", l))) })
  output$title_kel_table  <- renderUI({ l <- get_lang(); tagList(icon("table"), tags$span(style="margin-inline-start:6px;", tr("box_kel_table", l))) })
  output$title_kel_recom  <- renderUI({ l <- get_lang(); tagList(icon("lightbulb"), tags$span(style="margin-inline-start:6px;", tr("box_kel_recom", l))) })
  output$title_bis_filter <- renderUI({ l <- get_lang(); tagList(icon("sliders-h"), tags$span(style="margin-inline-start:6px;", tr("box_bis_filter", l))) })
  output$title_bis_content<- renderUI({ l <- get_lang(); tagList(icon("briefcase"), tags$span(style="margin-inline-start:6px;", tr("box_bis_content", l))) })
  output$title_reg_spec   <- renderUI({ l <- get_lang(); tagList(icon("calculator"), tags$span(style="margin-inline-start:6px;", tr("box_reg_spec", l))) })
  output$title_reg_chart  <- renderUI({ l <- get_lang(); tagList(icon("project-diagram"), tags$span(style="margin-inline-start:6px;", tr("box_reg_chart", l))) })
  output$title_data_box   <- renderUI({ l <- get_lang(); tagList(icon("database"), tags$span(style="margin-inline-start:6px;", tr("box_data", l))) })
  
  # Komponen Tab 1: Ringkasan
  output$ui_avg_rasio_banner <- renderUI({
    l <- get_lang()
    val <- mean(d_ring()$rasio_turis_penduduk, na.rm = TRUE)
    tags$div(
      style = "margin: 8px 0 16px 0; padding: 15px 18px; background: linear-gradient(135deg, #f0fdfa 0%, #ccfbf1 100%); border-radius: 14px; border: 1.5px solid #99f6e4; border-inline-start: 4px solid #0d9488;",
      tags$div(style = "font-size: 11px; color: #0f766e; font-weight: 800; text-transform: uppercase; letter-spacing: 0.05em;", tr("lbl_avg_ratio_year", l)),
      tags$div(style = "font-size: 24px; font-weight: 800; color: #0f172a; margin-top: 3px; letter-spacing: -0.02em;", 
               paste0(fmt(val), " ", tr("unit_tourists_per_capita", l))),
      tags$div(style = "font-size: 11.5px; color: #64748b; margin-top: 3px;", tr("desc_avg_ratio", l))
    )
  })
  
  output$ui_donut_subhead <- renderUI({
    l <- get_lang()
    tags$div(
      style = "font-size: 13px; font-weight: 700; color: #334155; margin-bottom: 6px; display: flex; align-items: center; gap: 6px;",
      icon("pie-chart"), tags$span(tr("subhead_composition", l))
    )
  })
  
  # KPI Renderers
  output$kpi_negara <- renderUI({
    l <- get_lang()
    tags$div(
      class = "modern-kpi kpi-blue",
      tags$div(
        class = "kpi-top",
        tags$span(class = "kpi-label", tr("kpi_total_countries", l)),
        tags$div(class = "kpi-icon-pill icon-blue", icon("globe"))
      ),
      tags$div(
        class = "kpi-val",
        n_distinct(dat()$negara),
        tags$span(class = "kpi-unit", style = "color: #0284c7;", tr("unit_countries", l))
      ),
      tags$div(
        class = "kpi-bottom",
        tags$span(class = "kpi-pill pill-blue", tr("kpi_panel_data", l)),
        tags$span(tr("kpi_total_countries_sub", l))
      )
    )
  })
  
  output$kpi_over <- renderUI({
    l <- get_lang()
    n_over <- sum(d_ring()$kelompok == "Over tourism", na.rm = TRUE)
    persen <- round((n_over / nrow(d_ring())) * 100)
    tags$div(
      class = "modern-kpi kpi-red",
      tags$div(
        class = "kpi-top",
        tags$span(class = "kpi-label", tr("kpi_over_tourism", l)),
        tags$div(class = "kpi-icon-pill icon-red", icon("fire"))
      ),
      tags$div(
        class = "kpi-val",
        n_over,
        tags$span(class = "kpi-unit", style = "color: #e11d48;", tr("unit_countries", l))
      ),
      tags$div(
        class = "kpi-bottom",
        tags$span(class = "kpi-pill pill-red", paste0(persen, "% Total")),
        tags$span(tr("kpi_over_sub", l))
      )
    )
  })
  
  output$kpi_under <- renderUI({
    l <- get_lang()
    n_under <- sum(d_ring()$kelompok == "Undertourism", na.rm = TRUE)
    persen <- round((n_under / nrow(d_ring())) * 100)
    tags$div(
      class = "modern-kpi kpi-green",
      tags$div(
        class = "kpi-top",
        tags$span(class = "kpi-label", tr("kpi_under_tourism", l)),
        tags$div(class = "kpi-icon-pill icon-green", icon("seedling"))
      ),
      tags$div(
        class = "kpi-val",
        n_under,
        tags$span(class = "kpi-unit", style = "color: #059669;", tr("unit_countries", l))
      ),
      tags$div(
        class = "kpi-bottom",
        tags$span(class = "kpi-pill pill-green", paste0(persen, "% Total")),
        tags$span(tr("kpi_under_sub", l))
      )
    )
  })
  
  output$kpi_top <- renderUI({
    l <- get_lang()
    d <- d_ring() %>% arrange(desc(rasio_turis_penduduk))
    top_country <- if (nrow(d) > 0) d$negara[1] else "-"
    top_ratio <- if (nrow(d) > 0) fmt(d$rasio_turis_penduduk[1]) else "0"
    tags$div(
      class = "modern-kpi kpi-yellow",
      tags$div(
        class = "kpi-top",
        tags$span(class = "kpi-label", tr("kpi_top_burden", l)),
        tags$div(class = "kpi-icon-pill icon-yellow", icon("crown"))
      ),
      tags$div(class = "kpi-val", top_country),
      tags$div(
        class = "kpi-bottom",
        tags$span(class = "kpi-pill pill-yellow", paste0(top_ratio, "x")),
        tags$span(tr("kpi_top_sub", l))
      )
    )
  })
  
  # Donut Chart Bersih & Terjemahan Reaktif
  output$p_donut <- renderPlotly({
    l <- get_lang()
    cat_names <- c(
      "Over tourism" = tr("cat_over", l),
      "Seimbang"     = tr("cat_balanced", l),
      "Undertourism" = tr("cat_under", l)
    )
    
    df_pie <- d_ring() %>%
      count(kelompok) %>%
      mutate(
        kategori_label = cat_names[kelompok],
        warna = warna_kategori[kelompok]
      )
    
    total_negara <- nrow(d_ring())
    
    plot_ly(df_pie, labels = ~kategori_label, values = ~n, type = "pie", hole = 0.62,
            marker = list(colors = ~warna, line = list(color = "#ffffff", width = 2)),
            textinfo = "percent",
            textposition = "inside",
            insidetextfont = list(color = "#ffffff", size = 11.5),
            insidetextorientation = "horizontal",
            hoverinfo = "label+value+percent",
            showlegend = TRUE) %>%
      layout(
        margin = list(t = 10, b = 25, l = 10, r = 10),
        legend = list(orientation = "h", x = 0, y = -0.15, font = list(size = 11, color = "#475569")),
        annotations = list(
          list(
            text = paste0("<b style='font-size:22px; color:#0f172a;'>", total_negara, "</b><br><span style='font-size:11px; color:#64748b; font-weight:700;'>", tr("donut_countries_label", l), "</span>"),
            showarrow = FALSE,
            x = 0.5, y = 0.5,
            xref = "paper", yref = "paper"
          )
        )
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Horizontal Bar Chart Beban Wisata
  output$p_rasio <- renderPlotly({
    l <- get_lang()
    d <- d_ring() %>% arrange(rasio_turis_penduduk)
    d$negara <- factor(d$negara, levels = d$negara)
    
    max_val <- if (nrow(d) > 0) max(d$rasio_turis_penduduk, na.rm = TRUE) else 1
    
    cat_names <- c(
      "Over tourism" = tr("cat_over", l),
      "Seimbang"     = tr("cat_balanced", l),
      "Undertourism" = tr("cat_under", l)
    )
    d$kelompok_disp <- cat_names[d$kelompok]
    
    status_lbl <- tr("tt_status", l)
    ratio_lbl  <- tr("tt_ratio", l)
    tourist_lbl <- tr("tt_total_tourists", l)
    pop_lbl    <- tr("tt_population", l)
    ppl_lbl    <- tr("tt_people", l)
    
    plot_ly(d, x = ~rasio_turis_penduduk, y = ~negara, type = "bar", orientation = "h",
            color = ~kelompok, colors = warna_kategori,
            text = ~paste0(fmt(rasio_turis_penduduk), "x"),
            textposition = "outside",
            textfont = list(size = 12, color = "#0f172a"),
            cliponaxis = FALSE,
            hovertemplate = ~paste0(
              "<b>", negara, " (", tahun, ")</b><br>",
              status_lbl, ": <b>", kelompok_disp, "</b><br>",
              ratio_lbl, ": <b>", fmt(rasio_turis_penduduk), "</b><br>",
              tourist_lbl, ": <b>", format(kedatangan_turis, big.mark = ".", decimal.mark = ","), " ", ppl_lbl, "</b><br>",
              pop_lbl, ": <b>", format(populasi, big.mark = ".", decimal.mark = ","), " ", ppl_lbl, "</b><extra></extra>"
            )) %>%
      layout(
        barmode = "overlay",
        margin = list(l = 95, r = 60, t = 20, b = 45),
        bargap = 0.25,
        xaxis = list(
          title = tr("bar_xaxis_title", l),
          range = c(0, max_val * 1.15),
          gridcolor = "#f1f5f9",
          zerolinecolor = "#cbd5e1"
        ),
        yaxis = list(title = "", tickfont = list(size = 12.5, color = "#0f172a", face = "bold")),
        legend = list(orientation = "h", x = 0.05, y = 1.12, font = list(size = 11.5, color = "#475569"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Tab 2: Tombol Aksi Tren
  output$tren_action_buttons <- renderUI({
    l <- get_lang()
    tags$div(
      class = "tren-btn-row",
      actionButton("btn_select_all", tr("btn_select_all", l), class = "btn-modern btn-modern-primary", icon = icon("check-double")),
      actionButton("btn_clear_all",  tr("btn_clear_all", l),  class = "btn-modern btn-modern-default", icon = icon("times"))
    )
  })
  
  # Tab 2: Line Chart Tren dengan Empty State Bersih
  output$p_tren <- renderPlotly({
    l <- get_lang()
    
    # Empty state jika tidak ada negara yang dipilih
    if (is.null(input$neg_tren) || length(input$neg_tren) == 0) {
      return(
        plot_ly() %>%
          layout(
            annotations = list(
              list(
                text = paste0(
                  "<i class='fa fa-globe' style='font-size:36px; color:#cbd5e1;'></i><br><br>",
                  "<b style='font-size:15px; color:#334155;'>", tr("empty_trend_title", l), "</b><br>",
                  "<span style='font-size:12.5px; color:#64748b;'>", tr("empty_trend_desc", l), "</span>"
                ),
                showarrow = FALSE,
                x = 0.5, y = 0.5,
                xref = "paper", yref = "paper"
              )
            ),
            xaxis = list(visible = FALSE, showgrid = FALSE),
            yaxis = list(visible = FALSE, showgrid = FALSE),
            plot_bgcolor = "#f8fafc",
            paper_bgcolor = "#f8fafc",
            margin = list(t = 20, b = 20, l = 20, r = 20)
          ) %>%
          config(displayModeBar = FALSE)
      )
    }
    
    d <- filter(dat(), negara %in% input$neg_tren)
    req(nrow(d) > 0)
    req(input$var_tren)
    
    var_labels <- c(
      "kedatangan_turis" = tr("ind_kedatangan", l),
      "rasio_turis_penduduk" = tr("ind_rasio", l),
      "kepadatan_turis_km2" = tr("ind_kepadatan", l),
      "pertumbuhan_turis" = tr("ind_pertumbuhan", l)
    )
    current_label <- var_labels[[input$var_tren]]
    if (is.null(current_label)) current_label <- input$var_tren
    
    plot_ly(d, x = ~tahun, y = d[[input$var_tren]], color = ~negara,
            type = "scatter", mode = "lines+markers",
            line = list(width = 2.5, shape = "spline"),
            marker = list(size = 7),
            hovertemplate = ~paste0("<b>", negara, "</b> (", tahun, ")<br>",
                                    current_label, ": <b>", fmt(d[[input$var_tren]]), "</b><extra></extra>")) %>%
      layout(
        xaxis = list(title = tr("trend_xaxis_title", l), dtick = 1, gridcolor = "#f1f5f9"),
        yaxis = list(title = current_label, gridcolor = "#f1f5f9"),
        legend = list(orientation = "h", y = -0.22, font = list(size = 11.5)),
        margin = list(t = 20, b = 65, l = 65, r = 20)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Tab 3: Ambang Batas Kuadran Info Card
  output$ui_quadrant_info <- renderUI({
    l <- get_lang()
    tags$div(
      dir = arah_teks(l),
      style = "padding: 18px 20px; background: #f8fafc; border-radius: 14px; border: 1px solid #e2e8f0; font-size: 12.5px; line-height: 1.6; color: #334155;",
      tags$div(
        style = "display: flex; align-items: center; gap: 8px; margin-bottom: 10px;",
        tags$i(class = "fa fa-info-circle", style = "color: #0284c7; font-size: 15px;"),
        tags$b(style = "color: #0f172a; font-size: 13.5px; font-weight: 800;", tr("quadrant_title", l))
      ),
      tags$ul(
        style = "padding-left: 0; padding-inline-start: 20px; margin: 0;",
        tags$li(tags$span(style = "color: #f43f5e; font-weight: 800;", tr("cat_over", l), ": "), tr("quadrant_over_desc", l)),
        tags$li(tags$span(style = "color: #0d9488; font-weight: 800;", tr("cat_under", l), ": "), tr("quadrant_under_desc", l)),
        tags$li(tags$span(style = "color: #f59e0b; font-weight: 800;", tr("cat_balanced", l), ": "), tr("quadrant_bal_desc", l))
      )
    )
  })
  
  # Tab 3: DT Table Kelompok dengan Terjemahan Lengkap
  output$t_kel <- renderDT({
    l <- get_lang()
    
    cat_names <- c(
      "Over tourism" = tr("cat_over", l),
      "Seimbang"     = tr("cat_balanced", l),
      "Undertourism" = tr("cat_under", l)
    )
    
    d <- d_kel() %>%
      arrange(desc(rasio_turis_penduduk)) %>%
      mutate(Kelompok_Disp = cat_names[kelompok]) %>%
      select(
        Negara = negara,
        `Rasio Turis/Jiwa` = rasio_turis_penduduk,
        `Kepadatan/km²` = kepadatan_turis_km2,
        `Situs UNESCO` = jumlah_situs_unesco,
        `Indeks WEF` = indeks_daya_saing_wisata,
        Kelompok = Kelompok_Disp
      )
    
    # Ganti header tabel sesuai bahasa aktif
    colnames(d) <- c(
      tr("col_country", l),
      tr("col_ratio", l),
      tr("col_density", l),
      tr("col_unesco", l),
      tr("col_wef", l),
      tr("col_category", l)
    )
    
    col_cat_name <- tr("col_category", l)
    col_ratio_name <- tr("col_ratio", l)
    col_density_name <- tr("col_density", l)
    
    datatable(
      d,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        dom = "t",
        scrollX = TRUE,
        language = list(
          emptyTable = tr("dt_empty", l),
          zeroRecords = tr("dt_empty", l)
        )
      )
    ) %>%
      formatRound(c(col_ratio_name, col_density_name), 2) %>%
      formatStyle(
        col_cat_name,
        target = "cell",
        backgroundColor = styleEqual(
          c(tr("cat_over", l), tr("cat_balanced", l), tr("cat_under", l)),
          c("#ffe4e6", "#fef3c7", "#ccfbf1")
        ),
        color = styleEqual(
          c(tr("cat_over", l), tr("cat_balanced", l), tr("cat_under", l)),
          c("#be123c", "#92400e", "#0f766e")
        ),
        fontWeight = "bold",
        borderRadius = "8px"
      )
  })
  
  # Tab 3: Rekomendasi Kebijakan dengan kartu negara
  output$rekom <- renderUI({
    l <- get_lang()
    d <- d_kel() %>% filter(!is.na(kelompok))
    maks <- suppressWarnings(max(d$rasio_turis_penduduk, na.rm = TRUE))
    kategori_list <- c("Over tourism", "Undertourism", "Seimbang")

    cards <- lapply(kategori_list, function(kat) {
      d_kat <- d %>% filter(kelompok == kat) %>% arrange(desc(rasio_turis_penduduk))
      style_info <- rekomendasi_styling[[kat]]

      kat_title <- if (kat == "Over tourism") tr("cat_over", l) else if (kat == "Undertourism") tr("cat_under", l) else tr("cat_balanced", l)
      pre <- if (kat == "Over tourism") "recom_over" else if (kat == "Undertourism") "recom_under" else "recom_bal"

      grid_negara <- if (nrow(d_kat) > 0) {
        tags$div(
          class = "nc-grid",
          lapply(seq_len(nrow(d_kat)), function(i) kartu_negara(d_kat[i, ], kat, l, maks))
        )
      } else {
        tags$div(class = "nc-empty", icon("globe-asia"), tr("empty_recom_cat", l))
      }

      tags$div(
        dir = arah_teks(l),
        class = "rk-section",
        style = paste0("--nc:", style_info$warna_border, "; --nc-bg:", style_info$warna_bg, ";"),
        tags$div(
          class = "rk-head",
          tags$div(
            class = "rk-title", style = paste0("color:", style_info$warna_teks, ";"),
            tags$span(class = "rk-ico", icon(style_info$icon)), kat_title
          ),
          tags$span(
            style = paste0("font-size:11px; font-weight:800; background:", style_info$badge_bg, "; padding:4px 10px; border-radius:9999px; color:", style_info$badge_color, ";"),
            paste0(nrow(d_kat), " ", tr("unit_countries", l))
          )
        ),
        tags$p(class = "rk-desc", tr(paste0(pre, "_desc"), l)),
        grid_negara,
        tags$ul(
          class = "rk-points",
          tags$li(tr(paste0(pre, "_p1"), l)),
          tags$li(tr(paste0(pre, "_p2"), l)),
          tags$li(tr(paste0(pre, "_p3"), l))
        )
      )
    })
    tagList(cards)
  })

  # Tab 4: Peluang & Strategi Bisnis (terhubung ke filter tahun aktif)
  bis_prefix <- c("Over tourism" = "over", "Undertourism" = "under", "Seimbang" = "bal")
  
  bis_nama_kat <- function(kat, l) {
    if (kat == "Over tourism") {
      tr("cat_over", l)
    } else if (kat == "Undertourism") {
      tr("cat_under", l)
    } else {
      tr("cat_balanced", l)
    }
  }
  
  # Kartu satu kategori: intro, poin Peluang Bisnis, poin Strategi Bisnis, daftar negara
  bis_card <- function(kat, l, negara_sub, kompak = FALSE) {
    p <- bis_prefix[[kat]]
    gaya <- rekomendasi_styling[[kat]]
    basis_kolom <- if (kompak) "100%" else "240px"
    
    kolom <- function(judul, kunci) {
      tags$div(
        style = paste0("flex: 1 1 ", basis_kolom, "; min-width: 0; background: rgba(255, 255, 255, 0.65); border: 1px solid rgba(15, 23, 42, 0.06); border-radius: 12px; padding: 12px 14px;"),
        tags$div(style = paste0("font-size: 13px; font-weight: 800; margin-bottom: 6px; color: ", gaya$warna_teks, ";"), judul),
        tags$ul(
          style = "margin: 0; padding-left: 0; padding-inline-start: 20px; color: #334155; font-size: 12.5px; line-height: 1.6;",
          lapply(1:3, function(i) tags$li(tr(paste0("bis_", p, "_", kunci, i), l)))
        )
      )
    }
    
    daftar_ui <- NULL
    if (!kompak) {
      daftar_ui <- tags$div(
        style = "font-size: 13px; font-weight: 700; color: #1e293b; margin-top: 14px; padding-top: 12px; border-top: 1px dashed rgba(15, 23, 42, 0.12);",
        tr("bis_dest_label", l), " ",
        tags$div(class = "nc-chips", if (length(negara_sub) > 0) lapply(negara_sub, chip_negara, l = l) else tr("bis_no_dest", l))
      )
    }
    
    tags$div(
      dir = arah_teks(l),
      style = paste0(
        "border-inline-start: 5px solid ", gaya$warna_border, "; ",
        "background: ", gaya$warna_bg, "; ",
        "padding: 18px 22px; border-radius: 16px; ", if (kompak) "height: 100%; " else "margin-bottom: 4px; ",
        "border-top: 1px solid rgba(0,0,0,0.02); border-right: 1px solid rgba(0,0,0,0.02); border-bottom: 1px solid rgba(0,0,0,0.02); ",
        "box-shadow: 0 1px 3px rgba(15, 23, 42, 0.03);"
      ),
      tags$div(
        style = "display: flex; justify-content: space-between; align-items: center; gap: 8px;",
        tags$div(
          style = paste0("font-size: 15.5px; font-weight: 800; color: ", gaya$warna_teks, "; display: flex; align-items: center; gap: 8px;"),
          icon(gaya$icon), " ", bis_nama_kat(kat, l)
        ),
        tags$span(
          style = paste0("font-size: 11px; font-weight: 800; background: ", gaya$badge_bg, "; padding: 4px 10px; border-radius: 9999px; color: ", gaya$badge_color, "; white-space: nowrap;"),
          paste0(length(negara_sub), " ", tr("unit_countries", l))
        )
      ),
      tags$p(
        style = "font-size: 12.5px; color: #475569; margin: 8px 0 12px 0; line-height: 1.5;",
        tr(paste0("bis_", p, "_intro"), l)
      ),
      tags$div(
        style = "display: flex; flex-wrap: wrap; gap: 12px;",
        kolom(tr("bis_title_peluang", l), "p"),
        kolom(tr("bis_title_strategi", l), "s")
      ),
      daftar_ui
    )
  }
  
  # Tab 4: Pemilih kategori (tetap terpilih saat bahasa berganti)
  output$ui_bis_cat_selector <- renderUI({
    l <- get_lang()
    terpilih <- isolate(input$bis_kat)
    if (is.null(terpilih) || !terpilih %in% names(bis_prefix)) terpilih <- "Over tourism"
    radioButtons(
      "bis_kat",
      label = NULL,
      choiceNames = lapply(names(bis_prefix), function(kat) {
        tags$span(
          style = "display: inline-flex; align-items: center; gap: 8px; font-weight: 700; color: #334155;",
          tags$span(style = paste0("width: 10px; height: 10px; border-radius: 50%; display: inline-block; background: ", warna_kategori[[kat]], ";")),
          bis_nama_kat(kat, l)
        )
      }),
      choiceValues = names(bis_prefix),
      selected = terpilih,
      width = "100%"
    )
  })
  
  # Tab 4: Ringkasan jumlah negara per kategori pada tahun aktif
  output$ui_bis_summary_widget <- renderUI({
    l <- get_lang()
    d <- d_bis() %>% filter(!is.na(kelompok))
    total <- nrow(d)
    
    baris <- lapply(names(bis_prefix), function(kat) {
      n <- sum(d$kelompok == kat)
      persen <- if (total > 0) round(n / total * 100) else 0
      warna <- warna_kategori[[kat]]
      tags$div(
        style = "margin-bottom: 10px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center; font-size: 12.5px; font-weight: 700; color: #334155; margin-bottom: 4px;",
          tags$span(style = paste0("color: ", warna, ";"), bis_nama_kat(kat, l)),
          tags$span(paste0(n, " ", tr("unit_countries", l), " (", persen, "%)"))
        ),
        tags$div(
          style = "height: 7px; background: #e2e8f0; border-radius: 9999px; overflow: hidden;",
          tags$div(style = paste0("height: 100%; width: ", persen, "%; background: ", warna, "; border-radius: 9999px;"))
        )
      )
    })
    
    tags$div(
      dir = arah_teks(l),
      style = "padding: 15px 18px; background: #f8fafc; border-radius: 14px; border: 1px solid #e2e8f0; border-inline-start: 4px solid #0284c7;",
      tags$div(
        style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 12px;",
        tags$span(style = "font-size: 11px; color: #0f766e; font-weight: 800; text-transform: uppercase; letter-spacing: 0.05em;", tr("kpi_total_countries", l)),
        tags$span(style = "font-size: 11px; font-weight: 800; background: #ccfbf1; color: #0d9488; padding: 3px 9px; border-radius: 9999px;", input$th_bis)
      ),
      tags$div(
        style = "font-size: 22px; font-weight: 800; color: #0f172a; margin-bottom: 14px; letter-spacing: -0.02em;",
        paste0(total, " "), tags$span(style = "font-size: 12px; color: #0284c7; font-weight: 700;", tr("unit_countries", l))
      ),
      baris
    )
  })
  
  # Tab 4: Kartu Peluang & Strategi untuk kategori terpilih
  output$ui_bisnis_cards <- renderUI({
    l <- get_lang()
    d <- d_bis() %>% filter(!is.na(kelompok))
    kat <- input$bis_kat
    if (is.null(kat) || !kat %in% names(bis_prefix)) kat <- "Over tourism"
    bis_card(kat, l, sort(unique(d$negara[d$kelompok == kat])))
  })
  
  # Tab 4: Penjelasan Variabel Dependen
  output$ui_reg_dep_desc <- renderUI({
    l <- get_lang()
    tags$div(
      style = "margin-top: 14px; padding: 14px 16px; background: #f0fdfa; border-inline-start: 4px solid #0d9488; border-radius: 12px; font-size: 12.5px; color: #0f766e; line-height: 1.5;",
      tags$b(tr("reg_dep_title", l)),
      tags$p(style = "margin: 4px 0 0 0;", tr("reg_dep_desc", l))
    )
  })
  
  # Tab 4: Summary LM Toggle Title
  output$ui_reg_summary_toggle <- renderUI({
    l <- get_lang()
    tags$summary(
      style = "cursor: pointer; font-weight: 700; color: #0d9488; outline: none; font-size: 13px;",
      tr("reg_summary_toggle", l)
    )
  })
  
  # Regresi Data & Model
  reg_data <- reactive({
    req(input$x_reg)
    d <- dat() %>% filter(!is.na(rasio_turis_penduduk), !is.na(.data[[input$x_reg]]))
    d$X <- d[[input$x_reg]]
    d$Y <- d$rasio_turis_penduduk
    if (isTRUE(input$log_reg)) {
      d <- filter(d, X > 0, Y > 0)
      d$X <- log(d$X)
      d$Y <- log(d$Y)
    }
    d
  })
  
  fit_model <- reactive({
    d <- reg_data()
    req(nrow(d) > 2)
    lm(Y ~ X, data = d)
  })
  
  # KPI Model Regresi
  output$reg_kpi_cards <- renderUI({
    l <- get_lang()
    d <- reg_data()
    if (nrow(d) <= 2) {
      return(tags$div(style = "color: #94a3b8; font-size: 12px;", tr("dt_empty", l)))
    }
    
    m <- fit_model()
    s <- summary(m)
    r2 <- s$r.squared
    p_val <- s$coefficients[2, 4]
    slope <- s$coefficients[2, 1]
    
    r2_status <- if (r2 > 0.6) tr("reg_r2_strong", l) else if (r2 > 0.3) tr("reg_r2_mod", l) else tr("reg_r2_weak", l)
    p_status  <- if (p_val < 0.05) tr("reg_sig_yes", l) else tr("reg_sig_no", l)
    arah      <- if (slope > 0) tr("reg_slope_pos", l) else tr("reg_slope_neg", l)
    
    tags$div(
      tags$div(
        style = "margin-bottom: 10px; padding: 12px 14px; background: #f8fafc; border-radius: 12px; border: 1px solid #e2e8f0; display: flex; justify-content: space-between; align-items: center;",
        tags$span(style = "font-size: 12px; font-weight: 700; color: #475569;", tr("reg_r2_title", l)),
        tags$span(style = "font-size: 14px; font-weight: 800; color: #0f172a;", fmt(r2), tags$span(style = "font-size: 11px; color: #0d9488; margin-left: 5px; font-weight: 700;", paste0("(", r2_status, ")")))
      ),
      tags$div(
        style = "margin-bottom: 10px; padding: 12px 14px; background: #f8fafc; border-radius: 12px; border: 1px solid #e2e8f0; display: flex; justify-content: space-between; align-items: center;",
        tags$span(style = "font-size: 12px; font-weight: 700; color: #475569;", tr("reg_sig_title", l)),
        tags$span(style = "font-size: 12px; font-weight: 800; color: #059669;", p_status)
      ),
      tags$div(
        style = "padding: 12px 14px; background: #f8fafc; border-radius: 12px; border: 1px solid #e2e8f0; display: flex; justify-content: space-between; align-items: center;",
        tags$span(style = "font-size: 12px; font-weight: 700; color: #475569;", tr("reg_slope_title", l)),
        tags$span(style = "font-size: 13px; font-weight: 800; color: #0f172a;", arah)
      )
    )
  })
  
  # Chart Scatter & Garis Regresi
  output$p_reg <- renderPlotly({
    l <- get_lang()
    d <- reg_data()
    req(nrow(d) > 2)
    m <- fit_model()
    
    xs <- seq(min(d$X), max(d$X), length.out = 80)
    preds <- predict(m, newdata = data.frame(X = xs), interval = "confidence")
    pred_df <- data.frame(X = xs, Fit = preds[, 1], Lwr = preds[, 2], Upr = preds[, 3])
    
    reg_labels <- c(
      "pdb_per_kapita" = tr("reg_x_pdb", l),
      "jumlah_penerbangan" = tr("reg_x_penerbangan", l),
      "indeks_daya_saing_wisata" = tr("reg_x_wef", l),
      "jumlah_situs_unesco" = tr("reg_x_unesco", l),
      "emisi_co2" = tr("reg_x_co2", l)
    )
    current_x_name <- reg_labels[[input$x_reg]]
    if (is.null(current_x_name)) current_x_name <- input$x_reg
    
    x_label <- paste0(if (isTRUE(input$log_reg)) "Log(" else "", current_x_name, if (isTRUE(input$log_reg)) ")" else "")
    y_label <- paste0(if (isTRUE(input$log_reg)) "Log(" else "", tr("ind_rasio", l), if (isTRUE(input$log_reg)) ")" else "")
    
    plot_ly() %>%
      add_ribbons(data = pred_df, x = ~X, ymin = ~Lwr, ymax = ~Upr,
                  fillcolor = "rgba(124, 58, 237, 0.12)", line = list(color = "transparent"),
                  name = tr("reg_ci_label", l)) %>%
      add_lines(data = pred_df, x = ~X, y = ~Fit,
                line = list(color = "#0d9488", width = 2.5),
                name = tr("reg_line_label", l)) %>%
      add_markers(data = d, x = ~X, y = ~Y, color = ~negara,
                  marker = list(size = 8, opacity = 0.8),
                  text = ~paste0("<b>", negara, "</b> (", tahun, ")<br>X: ", fmt(X), "<br>Y: ", fmt(Y)),
                  hoverinfo = "text",
                  name = ~negara) %>%
      layout(
        xaxis = list(title = x_label, gridcolor = "#f1f5f9"),
        yaxis = list(title = y_label, gridcolor = "#f1f5f9"),
        margin = list(t = 20, b = 50, l = 60, r = 20)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$sum_reg <- renderPrint({
    summary(fit_model())
  })
  
  # Tab 5: Dataset Header & Unduh CSV
  output$ui_data_header <- renderUI({
    l <- get_lang()
    tags$div(
      style = "margin-bottom: 14px; display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
      tags$span(style = "color: #64748b; font-size: 13px;", tr("data_subtitle", l)),
      downloadButton("dl_csv", tr("btn_download_csv", l), class = "btn-modern btn-modern-primary")
    )
  })
  
  # Tab 5: DT Table Data Lengkap dengan Terjemahan Kontrol
  output$t_data <- renderDT({
    l <- get_lang()
    datatable(
      dat(),
      options = list(
        scrollX = TRUE,
        pageLength = 10,
        dom = "frtip",
        language = list(
          search = tr("dt_search", l),
          lengthMenu = tr("dt_length", l),
          info = tr("dt_info", l),
          paginate = list(
            previous = tr("dt_prev", l),
            `next` = tr("dt_next", l)
          ),
          emptyTable = tr("dt_empty", l),
          zeroRecords = tr("dt_empty", l)
        )
      )
    ) %>%
      formatRound(c("rasio_turis_penduduk", "kepadatan_turis_km2", "pdb_per_kapita"), 2)
  })
  
  # ---- Produk BalancePass ----
  observeEvent(input$pass_ke_proto, {
    updateTabItems(session, "tabs", "prototipe")
  })

  # ---- Penataan ulang: Mulai di Sini & kesimpulan ----
  ringkas_kelompok <- function(d) {
    req(nrow(d) > 0)
    thn <- max(d$tahun, na.rm = TRUE)
    over <- d$negara[d$kelompok %in% "Over tourism"]
    under <- d$negara[d$kelompok %in% "Undertourism"]
    top <- d[which.max(d$rasio_turis_penduduk), ]
    nm <- function(x) if (length(x) == 0) "none" else paste(tr_negara(x, "en"), collapse = ", ")
    tags$div(
      class = "tab-kes",
      tags$b(paste0("Conclusion for year ", thn, ": ")),
      paste0(length(over), " countries Over tourism (", nm(over), "), ",
             length(under), " countries Undertourism (", nm(under), "). ",
             "Highest burden is in ", tr_negara(top$negara, "en"), " with ",
             fmt(top$rasio_turis_penduduk), " tourists per resident.")
    )
  }
  output$kes_ringkasan <- renderUI(ringkas_kelompok(d_ring()))
  output$kes_kelompok  <- renderUI(ringkas_kelompok(d_kel()))

  output$kes_tren <- renderUI({
    d <- dat() %>%
      arrange(negara, tahun) %>%
      group_by(negara) %>%
      summarise(a = dplyr::first(rasio_turis_penduduk), b = dplyr::last(rasio_turis_penduduk),
                t0 = min(tahun), t1 = max(tahun), .groups = "drop") %>%
      mutate(naik = b - a)
    req(nrow(d) > 0)
    top <- d[which.max(d$naik), ]
    tags$div(
      class = "tab-kes",
      tags$b("Conclusion: "),
      paste0("The tourist-to-resident ratio rose the most in ", tr_negara(top$negara, "en"),
             ", from ", fmt(top$a), " (", top$t0, ") to ", fmt(top$b), " (", top$t1, ").")
    )
  })

  output$mulai_temuan <- renderUI({
    d <- dat()
    d <- d[d$tahun == max(d$tahun, na.rm = TRUE), ]
    req(nrow(d) > 0)
    over <- d$negara[d$kelompok %in% "Over tourism"]
    under <- d$negara[d$kelompok %in% "Undertourism"]
    top <- d[which.max(d$rasio_turis_penduduk), ]
    nm <- function(x) if (length(x) == 0) "none" else paste(tr_negara(x, "en"), collapse = ", ")
    kartu <- function(angka, judul, ket, warna) {
      tags$div(
        class = "mulai-kartu", style = paste0("--mk:", warna, ";"),
        tags$div(class = "mulai-angka", angka),
        tags$div(class = "mulai-judul", judul),
        tags$div(class = "mulai-ket", ket)
      )
    }
    tags$div(
      tags$div(class = "mulai-thn", paste0("Data tahun ", max(d$tahun, na.rm = TRUE))),
      tags$div(
        class = "mulai-kartu-grid",
        kartu(length(over), "negara Over tourism", nm(over), "#f43f5e"),
        kartu(length(under), "negara Undertourism", nm(under), "#0d9488"),
        kartu(paste0(fmt(top$rasio_turis_penduduk), "x"), "turis per penduduk di negara terpadat",
              tr_negara(top$negara, "en"), "#f59e0b")
      )
    )
  })

  nav_tab <- c(nav_ringkasan = "ringkasan", nav_tren = "tren", nav_kelompok = "kelompok",
               nav_bisnis = "bisnis", nav_produk = "produk", nav_mobile = "mobile", nav_simulasi = "prototipe",
               nav_regresi = "regresi")
  lapply(names(nav_tab), function(id) {
    observeEvent(input[[id]], updateTabItems(session, "tabs", nav_tab[[id]]), ignoreInit = TRUE)
  })

  # ---- Patch6: banner, kartu negara, filter aktif, aplikasi mobile ----
  d_terbaru <- reactive({
    d <- dat()
    d[d$tahun == max(d$tahun, na.rm = TRUE), ]
  })

  output$hero_banner <- renderUI({
    d <- dat()
    tags$div(
      class = "hero",
      tags$div(class = "hero-ico", icon("compass")),
      tags$div(
        class = "hero-txt",
        tags$div(class = "hero-t", "Tourism Balance Dashboard"),
        tags$div(class = "hero-s", "Panel analysis of over tourism and undertourism to design business solutions")
      ),
      tags$div(
        class = "hero-badges",
        tags$span(class = "hero-b", paste0(n_distinct(d$negara), " countries")),
        tags$span(class = "hero-b", paste0(min(d$tahun, na.rm = TRUE), " - ", max(d$tahun, na.rm = TRUE))),
        tags$span(class = "hero-b", paste0("N = ", nrow(d), " observations")),
        tags$span(class = "hero-b hero-b-dark", "Kelompok 6")
      )
    )
  })

  output$country_strip <- renderUI({
    d <- d_terbaru()
    d <- d[!is.na(d$rasio_turis_penduduk), ]
    d <- d[order(-d$rasio_turis_penduduk), ]
    req(nrow(d) >= 4)
    pilih <- rbind(d[1:2, ], d[(nrow(d) - 1):nrow(d), ])
    tags$div(
      class = "strip",
      lapply(seq_len(4), function(i) {
        r <- pilih[i, ]
        kat <- if (is.na(r$kelompok)) "Seimbang" else r$kelompok
        u <- url_bendera(r$negara)
        tags$div(
          class = "strip-card", style = paste0("--sc:", warna_kategori[[kat]], ";"),
          if (!is.null(u)) tags$img(src = u, alt = ""),
          tags$div(
            tags$div(class = "strip-n", tr_negara(r$negara, "en")),
            tags$div(class = "strip-k", if (kat == "Seimbang") "Balanced" else kat),
            tags$div(class = "strip-v", paste0(fmt(r$rasio_turis_penduduk), "x tourists per resident"))
          )
        )
      })
    )
  })

  output$chip_ring <- renderUI({
    req(input$th_ring)
    tags$div(
      class = "chip-row",
      tags$span(class = "chip-active", icon("filter"), paste0("Active filter: year ", input$th_ring)),
      actionButton("reset_ring", "Reset", icon = icon("undo"), class = "btn-modern btn-modern-default")
    )
  })
  observeEvent(input$reset_ring, {
    th <- sort(unique(dat()$tahun), decreasing = TRUE)
    updateSelectInput(session, "th_ring", selected = th[1])
  })

  # Aplikasi mobile
  observe({
    d <- d_terbaru()
    d <- d[!is.na(d$rasio_turis_penduduk), ]
    hi <- d[order(-d$rasio_turis_penduduk), ]
    lo <- d[order(d$rasio_turis_penduduk), ]
    updateSelectInput(session, "mob_over",
                      choices = setNames(hi$negara, paste0(tr_negara(hi$negara, "en"), " (", fmt(hi$rasio_turis_penduduk), "x)")),
                      selected = hi$negara[1])
    updateSelectInput(session, "mob_under",
                      choices = setNames(lo$negara, paste0(tr_negara(lo$negara, "en"), " (", fmt(lo$rasio_turis_penduduk), "x)")),
                      selected = lo$negara[1])
  })

  fmt_int <- function(x) format(round(x), big.mark = ".", decimal.mark = ",")

  telepon <- function(...) {
    tags$div(class = "phone",
             tags$div(class = "phone-notch"),
             tags$div(class = "phone-screen", ...))
  }

  # Pola kotak mirip kode QR (dekoratif, bukan QR sungguhan)
  qr_kotak <- function(teks, n = 13) {
    set.seed(sum(utf8ToInt(teks)))
    m <- matrix(runif(n * n) > 0.5, n, n)
    pos <- outer(1:5, 1:5, function(i, j) i %in% c(1, 5) | j %in% c(1, 5) | (i == 3 & j == 3))
    m[1:5, 1:5] <- pos
    m[1:5, (n - 4):n] <- pos
    m[(n - 4):n, 1:5] <- pos
    lapply(as.vector(t(m)), function(v) tags$span(class = if (v) "q1" else "q0"))
  }

  output$mob_phone_over <- renderUI({
    req(input$mob_over, input$mob_pakai)
    d <- d_terbaru()
    r <- d[which(d$negara == input$mob_over)[1], ]
    req(nrow(r) == 1, is.finite(r$kedatangan_turis))
    kode <- if ("kode_negara" %in% names(r) && !is.na(r$kode_negara)) r$kode_negara else toupper(substr(r$negara, 1, 3))
    kuota <- r$kedatangan_turis / 365 * 0.85
    sisa <- kuota * (1 - input$mob_pakai / 100)
    penuh <- input$mob_pakai >= 90
    u <- url_bendera(r$negara)
    telepon(
      tags$div(class = "ph-top",
               tags$span(class = "ph-brand", icon("ticket-alt"), "BalancePass"),
               tags$span(class = "ph-pill ph-pink", if (penuh) "Quota almost full" else "Over tourism")),
      tags$div(
        class = "ph-card",
        tags$div(class = "ph-dest",
                 if (!is.null(u)) tags$img(src = u, alt = ""),
                 tags$div(tags$div(class = "ph-dest-n", tr_negara(r$negara, "en")),
                          tags$div(class = "ph-dest-s", "Entry ticket for today"))),
        tags$div(class = "ph-qr", qr_kotak(paste0(r$negara, kode))),
        tags$div(class = "ph-slot", icon("clock"), "Slot 10:30 - 11:30"),
        tags$div(class = "ph-code", paste0("BP-", kode, "-", r$tahun))
      ),
      tags$div(
        class = "ph-quota",
        tags$div(class = "ph-q-h", tags$span("Remaining quota today"), tags$b(paste0(fmt_int(sisa), " slot"))),
        tags$div(class = "ph-bar",
                 tags$div(class = paste("ph-bar-f", if (penuh) "hot" else ""), style = paste0("width:", input$mob_pakai, "%;"))),
        tags$div(class = "ph-q-s", paste0(input$mob_pakai, "% of ", fmt_int(kuota), " slots used"))
      ),
      actionButton("mob_alih", "Redirect to a buffer destination", icon = icon("random"), class = "ph-btn")
    )
  })

  observeEvent(input$mob_alih, {
    showNotification("Visitors are being redirected to the nearest buffer destination (simulation).", type = "message")
  })

  output$mob_phone_under <- renderUI({
    req(input$mob_under, !is.null(input$mob_stamp))
    d <- d_terbaru()
    r <- d[which(d$negara == input$mob_under)[1], ]
    req(nrow(r) == 1)
    n_unesco <- if ("jumlah_situs_unesco" %in% names(r)) r$jumlah_situs_unesco else NA_real_
    n_st <- if (is.finite(n_unesco)) min(8, max(4, round(n_unesco))) else 6
    dapat <- min(input$mob_stamp, n_st)
    diskon <- round(dapat / n_st * 20)
    u <- url_bendera(r$negara)
    telepon(
      tags$div(class = "ph-top",
               tags$span(class = "ph-brand", icon("passport"), "Heritage Passport"),
               tags$span(class = "ph-pill ph-purple", "Undertourism")),
      tags$div(
        class = "ph-card",
        tags$div(class = "ph-dest",
                 if (!is.null(u)) tags$img(src = u, alt = ""),
                 tags$div(tags$div(class = "ph-dest-n", tr_negara(r$negara, "en")),
                          tags$div(class = "ph-dest-s",
                                   paste0(if (is.finite(n_unesco)) round(n_unesco) else "-", " UNESCO sites")))),
        tags$div(class = "ph-stamps",
                 lapply(seq_len(n_st), function(i) {
                   tags$div(class = paste("stamp", if (i <= dapat) "on" else ""),
                            icon(if (i <= dapat) "check" else "landmark"))
                 }))
      ),
      tags$div(
        class = "ph-quota",
        tags$div(class = "ph-q-h", tags$span("Stamps collected"), tags$b(paste0(dapat, " / ", n_st))),
        tags$div(class = "ph-bar", tags$div(class = "ph-bar-f", style = paste0("width:", round(dapat / n_st * 100), "%;"))),
        tags$div(class = "ph-q-s", "Collect all stamps for the full reward")
      ),
      tags$div(class = "ph-reward", icon("gift"), paste0("Discount ", diskon, "% at local partners")),
      actionButton("mob_jelajah", "Explore the nearest quiet sites", icon = icon("compass"), class = "ph-btn ph-btn-purple")
    )
  })

  observeEvent(input$mob_jelajah, {
    showNotification("Route to quiet heritage sites shown (simulation).", type = "message")
  })

  # ---- Prototipe Bisnis ----
  hitung_A <- function(arr, kuota, alih, adopsi, fee, harga, komisi, biaya) {
    arr_after <- arr * (1 - kuota / 100)
    dialih <- arr * kuota / 100 * alih / 100
    pend <- arr_after * adopsi / 100 * fee + dialih * adopsi / 100 * harga * komisi / 100
    list(arr_after = arr_after, dialih = dialih, pend = pend, laba = pend - biaya * 1e6)
  }

  hitung_B <- function(arr, growth, harga, porsi, margin, biaya) {
    tambah <- arr * growth / 100
    pend <- tambah * porsi / 100 * harga
    list(tambah = tambah, pend = pend, laba = pend * margin / 100 - biaya * 1e6)
  }

  fmt_juta <- function(x) paste0(ifelse(x < 0, "-", ""), "$", fmt(abs(x) / 1e6), " M")
  fmt_jiwa <- function(x) format(round(x), big.mark = ".", decimal.mark = ",")

  kpi_pro <- function(label, nilai, sub, kelas, ikon) {
    tags$div(
      class = paste("modern-kpi", kelas),
      tags$div(class = "kpi-top",
               tags$span(class = "kpi-label", label),
               tags$div(class = "kpi-icon-pill", icon(ikon))),
      tags$div(class = "kpi-val", nilai),
      tags$div(class = "kpi-bottom", tags$span(sub))
    )
  }

  observe({
    th <- sort(unique(dat()$tahun), decreasing = TRUE)
    updateSelectInput(session, "th_pro", choices = th, selected = th[1])
  })

  d_pro <- reactive({
    req(input$th_pro)
    filter(dat(), tahun == as.integer(input$th_pro))
  })

  observe({
    d <- d_pro()
    req(nrow(d) > 0)
    target <- if (identical(input$pro_model, "B")) "Undertourism" else "Over tourism"
    d <- d %>% arrange(desc(coalesce(kelompok == target, FALSE)), desc(rasio_turis_penduduk))
    lab <- paste0(d$negara, " — ", ifelse(is.na(d$kelompok), "-", d$kelompok))
    updateSelectInput(session, "pro_negara", choices = setNames(d$negara, lab), selected = d$negara[1])
  })

  pro_calc <- reactive({
    d <- d_pro()
    req(input$pro_negara)
    r <- d[d$negara == input$pro_negara, ]
    req(nrow(r) > 0)
    r <- r[1, ]
    arr <- r$kedatangan_turis
    pop <- r$populasi
    req(is.finite(arr), is.finite(pop), pop > 0)
    r75 <- quantile(d$rasio_turis_penduduk, 0.75, na.rm = TRUE)

    if (!identical(input$pro_model, "B")) {
      req(input$a_kuota, input$a_adopsi, input$a_fee, input$a_harga, input$a_komisi, input$a_biaya)
      h <- hitung_A(arr, input$a_kuota, input$a_alih, input$a_adopsi, input$a_fee,
                    input$a_harga, input$a_komisi, input$a_biaya)
      pend1 <- hitung_A(arr, input$a_kuota, input$a_alih, 1, input$a_fee,
                        input$a_harga, input$a_komisi, input$a_biaya)$pend
      be <- if (pend1 > 0) input$a_biaya * 1e6 / pend1 else Inf
      fx <- function(x) hitung_A(arr, input$a_kuota, input$a_alih, x, input$a_fee,
                                 input$a_harga, input$a_komisi, input$a_biaya)$laba / 1e6
      list(model = "A", r = r, arr = arr, pop = pop, r75 = r75, h = h, be = be,
           ratio0 = arr / pop, ratio1 = h$arr_after / pop,
           ecotax = h$arr_after * input$a_ecotax,
           fx = fx, x_now = input$a_adopsi, x_lab = "Pangsa reservasi lewat platform (%)")
    } else {
      req(input$b_growth, input$b_harga, input$b_porsi, input$b_margin, input$b_biaya)
      h <- hitung_B(arr, input$b_growth, input$b_harga, input$b_porsi, input$b_margin, input$b_biaya)
      k1 <- hitung_B(arr, 1, input$b_harga, input$b_porsi, input$b_margin, input$b_biaya)
      be <- if (k1$pend > 0) input$b_biaya * 1e6 / (k1$pend * input$b_margin / 100) else Inf
      fx <- function(x) hitung_B(arr, x, input$b_harga, input$b_porsi, input$b_margin, input$b_biaya)$laba / 1e6
      list(model = "B", r = r, arr = arr, pop = pop, r75 = r75, h = h, be = be,
           ratio0 = arr / pop, ratio1 = (arr + h$tambah) / pop,
           fx = fx, x_now = input$b_growth, x_lab = "Kenaikan kunjungan (%)")
    }
  })

  output$pro_kpis <- renderUI({
    p <- pro_calc()
    h <- p$h
    ambang <- paste0("Q3 rasio: ", fmt(p$r75))

    if (p$model == "A") {
      sub1 <- if (p$ratio1 >= p$r75) paste0("Masih di atas ambang Over tourism (", ambang, ")")
              else paste0("Sudah di bawah ambang Over tourism (", ambang, ")")
      be_txt <- if (is.finite(p$be) && p$be <= 100) paste0("Balik modal di pangsa platform ≥ ", fmt(p$be), "%")
                else "Belum balik modal walau pangsa 100%"
      kpis <- list(
        kpi_pro("Rasio turis/jiwa", paste0(fmt(p$ratio0), " → ", fmt(p$ratio1)), sub1, "kpi-red", "users"),
        kpi_pro("Pengunjung dialihkan", fmt_jiwa(h$dialih), "ke destinasi penyangga per tahun", "kpi-blue", "route"),
        kpi_pro("Pendapatan platform", fmt_juta(h$pend), paste0("Pangsa reservasi ", input$a_adopsi, "%"), "kpi-green", "coins"),
        kpi_pro("Laba bersih / tahun", fmt_juta(h$laba), be_txt, "kpi-yellow", "chart-line")
      )
    } else {
      sub1 <- if (p$ratio1 >= p$r75) paste0("Hati-hati: melewati ambang Over tourism (", ambang, ")")
              else paste0("Aman: di bawah ambang Over tourism (", ambang, ")")
      be_txt <- if (is.finite(p$be) && p$be <= 100) paste0("Balik modal di kenaikan kunjungan ≥ ", fmt(p$be), "%")
                else "Belum balik modal walau kunjungan naik 100%"
      kpis <- list(
        kpi_pro("Rasio turis/jiwa", paste0(fmt(p$ratio0), " → ", fmt(p$ratio1)), sub1, "kpi-green", "users"),
        kpi_pro("Turis tambahan", paste0("+", fmt_jiwa(h$tambah)), paste0("Up ", input$b_growth, "% of ", fmt_jiwa(p$arr)), "kpi-blue", "plane-arrival"),
        kpi_pro("Pendapatan Pass", fmt_juta(h$pend), paste0(input$b_porsi, "% turis baru membeli paket"), "kpi-red", "coins"),
        kpi_pro("Laba bersih / tahun", fmt_juta(h$laba), be_txt, "kpi-yellow", "chart-line")
      )
    }
    tags$div(class = "pro-kpis", kpis)
  })

  output$pro_chart <- renderPlotly({
    p <- pro_calc()
    xs <- seq(0, 100, by = 2)
    ys <- vapply(xs, p$fx, numeric(1))
    y_now <- p$fx(p$x_now)
    plot_ly() %>%
      add_lines(x = xs, y = ys, line = list(color = "#0284c7", width = 3),
                hovertemplate = paste0(p$x_lab, ": %{x}<br>Laba bersih: $%{y:.2f} M<extra></extra>")) %>%
      add_markers(x = p$x_now, y = y_now, marker = list(size = 13, color = "#f43f5e",
                  line = list(color = "#ffffff", width = 2)),
                  hovertemplate = paste0("Your scenario<br>Laba bersih: $%{y:.2f} M<extra></extra>")) %>%
      layout(
        showlegend = FALSE,
        shapes = list(list(type = "line", x0 = 0, x1 = 100, y0 = 0, y1 = 0,
                           line = list(color = "#94a3b8", dash = "dash", width = 1.5))),
        xaxis = list(title = p$x_lab, gridcolor = "#f1f5f9"),
        yaxis = list(title = "Laba bersih (juta USD)", gridcolor = "#f1f5f9"),
        margin = list(t = 10, b = 50, l = 65, r = 20)
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$pro_note <- renderUI({
    p <- pro_calc()
    ekstra <- if (p$model == "A") {
      tags$div(tags$b("Dana keberlanjutan (eco-tax): "), fmt_juta(p$ecotax),
               " per tahun. Dana ini dikelola pemda dan tidak dihitung sebagai pendapatan platform.")
    } else NULL
    tags$div(
      class = "pro-note",
      tags$div(tags$b("Dasar data: "), p$r$negara, " year ", p$r$tahun, ", kedatangan turis ",
               fmt_jiwa(p$arr), " dan populasi ", fmt_jiwa(p$pop), "."),
      ekstra,
      tags$div("Titik pink di grafik adalah skenariomu. Di atas garis putus-putus berarti untung. ",
               "Parameter harga, komisi, dan biaya adalah asumsi, jadi cantumkan sumber atau alasannya di laporan.")
    )
  })

  output$pro_canvas <- renderUI({
    m <- if (identical(input$pro_model, "B")) "B" else "A"
    blok <- function(b) {
      tags$div(class = "bmc-cell",
               tags$div(class = "bmc-h", icon(b[[1]]), b[[2]]),
               tags$p(b[[3]]))
    }
    isi <- if (m == "A") list(
      list("users", "Customer segments", "Pemda dan pengelola destinasi, operator tur, hotel, serta wisatawan yang ingin kunjungan tanpa antre."),
      list("gem", "Value proposition", "Kunjungan terjadwal dalam batas daya dukung, pengalaman lebih nyaman, dan data kunjungan real-time untuk pemda."),
      list("route", "Channels", "Web dan aplikasi reservasi, API untuk agen perjalanan online dan hotel."),
      list("hands-helping", "Customer relationships", "Kontrak jangka panjang dengan pemda, dasbor pemantauan, dan layanan bantuan bagi operator tur."),
      list("coins", "Revenue streams", "Biaya layanan per reservasi dan komisi dari paket destinasi penyangga."),
      list("cubes", "Key resources", "Tim teknologi, data kunjungan, izin kerja sama dari pemda, dan merek platform."),
      list("tasks", "Key activities", "Mengelola kuota dan jam kunjungan, harga dinamis, serta mempromosikan destinasi penyangga."),
      list("link", "Key partners", "Dinas pariwisata, pengelola situs, hotel, maskapai, dan penyedia pembayaran."),
      list("file-invoice-dollar", "Cost structure", "Pengembangan dan server, operasional, pemasaran destinasi penyangga, serta kepatuhan regulasi.")
    ) else list(
      list("users", "Customer segments", "Wisatawan minat budaya dan sejarah, agen perjalanan, serta pelancong yang mencari destinasi belum ramai."),
      list("gem", "Value proposition", "Akses terkurasi ke situs warisan UNESCO yang masih sepi, dalam satu paket lengkap dan autentik."),
      list("route", "Channels", "Konten digital dan influencer perjalanan, agen perjalanan online, dan kemitraan maskapai."),
      list("hands-helping", "Customer relationships", "Komunitas pelancong budaya, program loyalitas, dan ulasan yang dibagikan wisatawan."),
      list("coins", "Revenue streams", "Penjualan Pass atau paket, komisi akomodasi dan transportasi, serta sponsor."),
      list("cubes", "Key resources", "Konten storytelling berbasis UNESCO, jaringan pemandu lokal, dan merek destinasi."),
      list("tasks", "Key activities", "Mengkurasi paket, memproduksi konten, dan menegosiasikan rute serta harga dengan mitra."),
      list("link", "Key partners", "Maskapai, pengelola situs, hotel butik, restoran lokal, dan UMKM setempat."),
      list("file-invoice-dollar", "Cost structure", "Pemasaran dan produksi konten, gaji pemandu, komisi kanal penjualan, dan operasional.")
    )
    tags$div(class = "bmc", style = paste0("--bmc:", if (m == "A") "#f43f5e" else "#0d9488", ";"),
             lapply(isi, blok))
  })

  # ---- Patch8 ----
  m_jt <- function(x) paste0(ifelse(x < 0, "-", ""), "$", fmt(abs(x) / 1e6), " M")
  m_n <- function(x) format(round(x), big.mark = ".", decimal.mark = ",")
  m_kpi <- function(label, nilai, sub, kelas, ikon) {
    tags$div(
      class = paste("modern-kpi", kelas),
      tags$div(class = "kpi-top",
               tags$span(class = "kpi-label", label),
               tags$div(class = "kpi-icon-pill", icon(ikon))),
      tags$div(class = "kpi-val", style = "font-size:24px;", nilai),
      tags$div(class = "kpi-bottom", tags$span(style = "white-space:normal;", sub))
    )
  }

  # --- Peringatan kualitas data ---
  output$cek_data <- renderUI({
    d <- dat()
    pesan <- character(0)
    if ("pdb_per_kapita" %in% names(d) && any(d$pdb_per_kapita > 200000, na.rm = TRUE)) {
      pesan <- c(pesan, paste0("GDP per capita reaches ", format(round(max(d$pdb_per_kapita, na.rm = TRUE)), big.mark = "."),
                               " USD, which is unrealistic (normal values are below about 150,000)."))
    }
    if ("emisi_co2" %in% names(d) && any(d$emisi_co2 < 0, na.rm = TRUE)) {
      pesan <- c(pesan, "CO2 emissions have negative values, but emissions cannot be negative unless the unit is a change.")
    }
    if (length(pesan) == 0) return(NULL)
    tags$div(
      class = "tab-kes", style = "border-inline-start-color:#f59e0b; background:#fffbeb; margin-bottom:16px;",
      tags$b("Check the data first: "), paste(pesan, collapse = " "),
      " The regression results below cannot be trusted until this column is checked against its source (unit, currency, or wrong column)."
    )
  })

  # --- Tab Peluang Bisnis ---
  bis2_baris <- function(ikon, label, ...) {
    tags$div(class = "bmc-cell", style = "margin-bottom:12px;",
             tags$div(class = "bmc-h", icon(ikon), label), ...)
  }
  bis2_negara <- function(kat) {
    d <- d_terbaru()
    ng <- sort(unique(d$negara[d$kelompok %in% kat]))
    tags$div(class = "nc-chips",
             if (length(ng) > 0) lapply(ng, chip_negara, l = "id") else "No countries in this category in the latest year.")
  }

  output$bis2_over <- renderUI({
    tags$div(
      style = "--bmc:#f43f5e;",
      tags$p(style = "font-size:13px; color:#334155; line-height:1.6;",
             tags$b("Masalah: "), "terlalu banyak turis di satu tempat pada waktu yang sama. Negara berstatus Over tourism pada data terbaru:"),
      bis2_negara("Over tourism"),
      tags$p(style = "font-size:11.5px; color:#64748b; margin:8px 0 14px;",
             "Catatan: status ini dihitung per negara, padahal kemacetan turis terjadi di situs atau kota tertentu."),
      bis2_baris("coins", "Siapa yang membayar",
                 tags$p("Pemerintah daerah dan pengelola situs (kontrak B2G). Turis bukan pembayar utama; mereka hanya menanggung biaya tiket yang kecil.")),
      bis2_baris("cubes", "Produk",
                 tags$p("Sistem tiket berjadwal dengan kuota harian per situs, pungutan di hari puncak, dan tombol pengalihan ke destinasi penyangga di aplikasi turis.")),
      bis2_baris("file-invoice-dollar", "Revenue streams",
                 tags$p("Biaya per tiket dan lisensi tahunan per situs. Pungutan hari puncak menjadi pendapatan pemda, bukan platform.")),
      bis2_baris("check-circle", "Real-world evidence",
                 tags$p("Venesia memungut biaya 5 sampai 10 euro dari wisatawan harian pada 60 hari puncak di 2026. Pemesanan lewat platform online dan dicek dengan kode QR di titik masuk. ",
                        "Kota melaporkan penerimaan lebih dari 5 juta euro pada musim 2026. Hasilnya terhadap kepadatan masih diperdebatkan, jadi jangan klaim lebih dari itu."),
                 tags$p("Situs besar seperti Sagrada Familia dan Machu Picchu juga sudah memakai tiket berjam. Periksa dan kutip sumber resminya di laporan.")),
      bis2_baris("lightbulb", "Nilai tambah yang diusulkan",
                 tags$p("Sistem tiket per situs sudah ada. Yang diusulkan adalah menyambungkan kuota situs yang padat dengan penawaran situs yang sepi dalam satu aplikasi."))
    )
  })

  output$bis2_under <- renderUI({
    tags$div(
      style = "--bmc:#0d9488;",
      tags$p(style = "font-size:13px; color:#334155; line-height:1.6;",
             tags$b("Masalah: "), "kekayaan warisan budaya besar, tetapi kunjungannya sedikit. Negara berstatus Undertourism pada data terbaru:"),
      bis2_negara("Undertourism"),
      tags$p(style = "font-size:11.5px; color:#64748b; margin:8px 0 14px;",
             "Catatan: rasio turis per penduduk bisa rendah hanya karena penduduknya banyak. Anggap ini indikasi awal, bukan bukti."),
      bis2_baris("coins", "Siapa yang membayar",
                 tags$p("Turis budaya yang sudah berada di negara itu (B2C). Situs dan UMKM mitra menerima bagi hasil, jadi mereka tidak membayar di awal.")),
      bis2_baris("cubes", "Produk",
                 tags$p("Pass multi-situs yang berfokus pada situs sepi, dengan paspor stempel digital, rute terkurasi, dan hadiah bila stempel lengkap.")),
      bis2_baris("file-invoice-dollar", "Revenue streams",
                 tags$p("Harga Pass dikurangi bagi hasil ke situs dan UMKM serta biaya per Pass. Tambahan: sponsor hotel dan maskapai.")),
      bis2_baris("check-circle", "Real-world evidence",
                 tags$p("Pass multi-situs sudah umum, misalnya Paris Museum Pass dan Roma Pass. Paspor stempel terbukti dipakai di jalur ziarah Camino de Santiago, ",
                        "tempat peziarah mengumpulkan stempel untuk mendapat sertifikat. Periksa dan kutip sumbernya di laporan."),
                 tags$p("Yang belum terbukti: apakah turis mau mengubah rute demi stempel. Karena itu simulasi memakai asumsi 'kunjungan tambahan', bukan menganggap semua pembeli Pass menambah kunjungan.")),
      bis2_baris("lightbulb", "Nilai tambah yang diusulkan",
                 tags$p("Pass yang ada hampir semuanya menjual situs ikonik. Pass ini sengaja menyalurkan turis ke situs yang sepi, dan uangnya kembali ke komunitas sekitar."))
    )
  })

  output$bis2_risiko <- renderUI({
    tags$ul(
      style = "font-size:13px; line-height:1.8; color:#334155; padding-inline-start:20px;",
      tags$li(tags$b("Penjualan ke pemerintah lambat. "), "Tender dan izin bisa memakan berbulan-bulan, jadi biaya tetap harus cukup untuk menunggu kontrak pertama."),
      tags$li(tags$b("Turis yang ditolak sering hanya pindah jam. "), "Itu bagus untuk kepadatan, tetapi turis yang batal berarti belanja yang hilang. Simulasi menghitung keduanya."),
      tags$li(tags$b("Kunjungan harus benar-benar tambahan. "), "Kalau pembeli Pass tetap mengunjungi situs yang sama seperti rencana awal, tidak ada masalah yang terselesaikan."),
      tags$li(tags$b("Klasifikasi per negara itu kasar. "), "Untuk membuktikan masalahnya, butuh data per situs atau per kota, bukan hanya per negara."),
      tags$li(tags$b("Kategori Seimbang tidak perlu dijual solusi. "), "Cukup dipantau supaya tidak bergeser ke Over tourism."),
      tags$li(tags$b("Data pribadi turis. "), "Platform tiket menyimpan data pengunjung, jadi perlu kepatuhan terhadap aturan privasi, misalnya GDPR di Eropa.")
    )
  })

  # --- Simulasi bisnis ---
  m_calc <- reactive({
    d <- d_pro()
    req(input$pro_negara, nrow(d) > 0)
    r <- d[which(d$negara == input$pro_negara)[1], ]
    req(nrow(r) == 1)
    arr <- r$kedatangan_turis
    req(is.finite(arr), arr > 0)
    belanja <- if (is.finite(r$pendapatan_wisata)) r$pendapatan_wisata / arr else NA_real_

    if (!identical(input$pro_model, "B")) {
      req(input$s_n, input$s_vis, input$s_pf, input$s_dp, input$s_cap, input$s_fee, input$s_fix)
      n <- input$s_n
      V <- input$s_vis * 1e6
      pf <- input$s_pf
      dp <- input$s_dp
      C <- input$s_cap
      O <- V / ((365 - dp) + dp * pf)
      P <- pf * O
      over_hari <- max(0, P - C)
      over <- over_hari * dp
      spare <- (365 - dp) * max(0, C - O)
      alih_p <- max(0, min(input$s_alih, 100 - input$s_geser))
      g <- min(over * input$s_geser / 100, spare)
      al <- over * alih_p / 100
      b <- max(0, over - g - al)
      puncak_after <- min(P, C)
      per_situs <- V * input$s_adopsi / 100 * (input$s_fee - input$s_vc) + input$s_lis * 1e3
      fixv <- input$s_fix
      laba <- n * per_situs - fixv * 1e6
      n_be <- if (per_situs > 0) fixv * 1e6 / per_situs else Inf
      pungutan <- n * dp * puncak_after * input$s_levy
      rugi <- if (is.finite(belanja)) n * b * belanja * input$s_porsi / 100 else NA_real_
      list(model = "A", r = r, arr = arr, belanja = belanja, n = n, V = V, P = P, C = C,
           over_hari = over_hari, over = over, g = g, al = al, b = b,
           alih_lebih = (input$s_alih + input$s_geser) > 100,
           puncak_after = puncak_after, laba = laba, n_be = n_be, pungutan = pungutan,
           rugi = rugi, bagian = n * V / arr,
           fx = function(x) x * per_situs / 1e6 - fixv,
           xs = 1:30, x_now = n, x_lab = "Number of sites using the platform")
    } else {
      req(input$b_bud, input$b_peng, input$b_hrg, input$b_bag, input$b_nsit, input$b_base, input$b_fix)
      budaya <- arr * input$b_bud / 100
      pass <- budaya * input$b_peng / 100
      rev <- pass * input$b_hrg
      payout <- rev * input$b_bag / 100
      per_pass <- input$b_hrg * (1 - input$b_bag / 100) - input$b_vc
      fixv <- input$b_fix
      laba <- pass * per_pass - fixv * 1e6
      tambah <- pass * input$b_kun * input$b_add / 100
      per_situs <- tambah / input$b_nsit
      naik <- per_situs / input$b_base * 100
      pe_be <- if (per_pass > 0) fixv * 1e6 / (budaya * per_pass) * 100 else Inf
      list(model = "B", r = r, arr = arr, belanja = belanja, budaya = budaya, pass = pass, rev = rev,
           payout = payout, laba = laba, per_situs = per_situs, naik = naik, pe_be = pe_be,
           fx = function(x) budaya * x / 100 * per_pass / 1e6 - fixv,
           xs = seq(0.2, 10, by = 0.2), x_now = input$b_peng, x_lab = "Pass buyers among culture tourists (%)")
    }
  })

  output$pro_kpis <- renderUI({
    p <- m_calc()
    if (p$model == "A") {
      sub1 <- if (p$over_hari > 0) {
        paste0("Carrying capacity ", m_n(p$C), " people per day. Before quotas, the peak day is ", round((p$P / p$C - 1) * 100), "% above it.")
      } else {
        "Peak days do not exceed capacity. Lower the capacity to test the quota."
      }
      sub3 <- paste0("Levy for local government. Estimated lost spending: ", if (is.finite(p$rugi)) m_jt(p$rugi) else "no data")
      sub4 <- if (is.finite(p$n_be)) paste0("Break-even at ", ceiling(p$n_be), " sites") else "Not yet at break-even at this cost"
      kpis <- list(
        m_kpi("Peak-day visitors per site", paste0(m_n(p$P), " to ", m_n(p$puncak_after)), sub1, "kpi-red", "users"),
        m_kpi("Excess visitors per year", m_n(p$n * p$over),
              paste0("Rescheduled: ", m_n(p$n * p$g), ". Redirected: ", m_n(p$n * p$al), ". Cancelled: ", m_n(p$n * p$b), "."), "kpi-blue", "route"),
        m_kpi("Levy for local government", m_jt(p$pungutan), sub3, "kpi-green", "landmark"),
        m_kpi("Platform profit per year", m_jt(p$laba), sub4, "kpi-yellow", "chart-line")
      )
    } else {
      sub4 <- if (is.finite(p$pe_be) && p$pe_be <= 100) paste0("Break-even at penetration of ", fmt(p$pe_be), "% of culture tourists") else "Not yet at break-even at this cost"
      kpis <- list(
        m_kpi("Passes sold per year", m_n(p$pass), paste0("Gross revenue ", m_jt(p$rev)), "kpi-blue", "ticket-alt"),
        m_kpi("Additional visits per quiet site", paste0("+", m_n(p$per_situs)),
              paste0("Up ", fmt(p$naik), "% from the pre-program level"), "kpi-green", "seedling"),
        m_kpi("Funds to sites and local SMEs", m_jt(p$payout), "Revenue share from Pass sales", "kpi-yellow", "hands-helping"),
        m_kpi("Platform profit per year", m_jt(p$laba), sub4, "kpi-red", "chart-line")
      )
    }
    tags$div(class = "pro-kpis", kpis)
  })

  output$pro_chart <- renderPlotly({
    p <- m_calc()
    ys <- vapply(p$xs, p$fx, numeric(1))
    y_now <- p$fx(p$x_now)
    plot_ly() %>%
      add_lines(x = p$xs, y = ys, line = list(color = "#0284c7", width = 3),
                hovertemplate = paste0(p$x_lab, ": %{x}<br>Platform profit: $%{y:.2f} M<extra></extra>")) %>%
      add_markers(x = p$x_now, y = y_now,
                  marker = list(size = 13, color = "#f43f5e", line = list(color = "#ffffff", width = 2)),
                  hovertemplate = "Your scenario<br>Platform profit: $%{y:.2f} M<extra></extra>") %>%
      layout(
        showlegend = FALSE,
        shapes = list(list(type = "line", x0 = min(p$xs), x1 = max(p$xs), y0 = 0, y1 = 0,
                           line = list(color = "#94a3b8", dash = "dash", width = 1.5))),
        xaxis = list(title = p$x_lab, gridcolor = "#f1f5f9"),
        yaxis = list(title = "Platform profit (million USD)", gridcolor = "#f1f5f9"),
        margin = list(t = 10, b = 50, l = 65, r = 20)
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$pro_note <- renderUI({
    p <- m_calc()
    konteks <- tags$div(
      tags$b("Data context: "), p$r$negara, " year ", p$r$tahun, ", ", m_n(p$arr), " tourist arrivals",
      if (is.finite(p$belanja)) paste0(", average spending about $", m_n(p$belanja), " per arrival (tourism receipts divided by arrivals).") else "."
    )
    if (p$model == "A") {
      kota <- if (!is.finite(p$rugi)) {
        "Tourism receipts data is unavailable, so the impact on spending cannot be calculated."
      } else if (p$pungutan >= p$rugi) {
        paste0("For the city, the levy (", m_jt(p$pungutan), ") is larger than the estimated lost spending (", m_jt(p$rugi),
               "), so this policy does not hurt financially.")
      } else {
        paste0("Warning: estimated lost spending (", m_jt(p$rugi), ") is larger than the levy (", m_jt(p$pungutan),
               "). Raise the levy or increase the share of visitors who are rescheduled or redirected.")
      }
      peringatan <- NULL
      if (p$bagian > 1) {
        peringatan <- tags$div(style = "color:#be123c; font-weight:700;",
                               "Warning: the sites you simulated exceed total national arrivals. Reduce the number of sites or visits per site.")
      }
      lebih <- if (p$alih_lebih) tags$div("Rescheduled and redirected add up to more than 100%, so the redirected share is cut automatically.") else NULL
      isi <- tagList(
        konteks,
        tags$div(tags$b("Scale: "), paste0(p$n, " sites with ", fmt(p$V / 1e6), " million visits each represent about ",
                                           fmt(p$bagian * 100), "% of national arrivals. This number counts visits, not unique tourists.")),
        tags$div(tags$b("Impact on the city: "), kota),
        peringatan, lebih
      )
    } else {
      isi <- tagList(
        konteks,
        tags$div(tags$b("Note: "), "Passes are sold to tourists already in the country, so national arrivals do not change. ",
                 "What shifts is the visit destination, toward quieter sites."),
        tags$div(tags$b("Model limits: "), "Additional visits depend heavily on the assumed share of truly additional visits. Test several values and report the range.")
      )
    }
    tags$div(class = "pro-note", isi,
             tags$div("The red dot on the chart is your scenario. Above the dashed line means the platform is profitable. All price, cost, and percentage figures are assumptions."))
  })

  output$pro_canvas <- renderUI({
    m <- if (identical(input$pro_model, "B")) "B" else "A"
    blok <- function(b) {
      tags$div(class = "bmc-cell",
               tags$div(class = "bmc-h", icon(b[[1]]), b[[2]]),
               tags$p(b[[3]]))
    }
    isi <- if (m == "A") list(
      list("users", "Customer segments", "Payers: local governments and large site managers. Users: tourists. Distribution: tour operators and online travel agents."),
      list("gem", "Value proposition", "Quotas that are actually enforced, real-time visit data, and levy revenue neatly recorded for local government."),
      list("route", "Channels", "Tenders or direct contracts with local governments. For tourists: an app and an API for travel agents."),
      list("hands-helping", "Customer relationships", "Multi-year contracts, a monitoring dashboard, and a support team during site onboarding."),
      list("coins", "Revenue streams", "Fee per ticket and annual license per site. The levy is local-government revenue, not platform revenue."),
      list("cubes", "Key resources", "Ticketing and quota platform, scanner integration at entry gates, and a government sales team."),
      list("tasks", "Key activities", "Installing the system at sites, managing quotas and peak-day pricing, and analyzing visit data."),
      list("link", "Key partners", "Tourism agencies, site managers, payment providers, hotels, and online travel agents."),
      list("file-invoice-dollar", "Cost structure", "Tech team, servers, payment fees, and government sales with long cycles (counted as fixed cost).")
    ) else list(
      list("users", "Customer segments", "Culture and history tourists already in the country. Partners: quiet sites, local guides, and SMEs."),
      list("gem", "Value proposition", "One Pass for many quiet sites, curated routes, digital stamps, and a reward when complete."),
      list("route", "Channels", "App, hotels and hostels, tourist information centers, and airports."),
      list("hands-helping", "Customer relationships", "Stamp passport gamification, a community of culture travelers, and reviews among tourists."),
      list("coins", "Revenue streams", "Pass sales minus revenue share to partners. Extra: hotel and airline sponsors."),
      list("cubes", "Key resources", "Site curation, a local partner network, and an app with a stamp system."),
      list("tasks", "Key activities", "Negotiating with partners, marketing the Pass to tourists on site, and paying out revenue share on time."),
      list("link", "Key partners", "Site managers, local governments, local SMEs, hotels, and payment providers."),
      list("file-invoice-dollar", "Cost structure", "Revenue share to partners, marketing, payment fees, and app operations.")
    )
    tags$div(class = "bmc", style = paste0("--bmc:", if (m == "A") "#f43f5e" else "#0d9488", ";"),
             lapply(isi, blok))
  })

  # ---- Patch9 ----
  # Judul halaman menggantikan banner lama
  pg_info <- list(
    ringkasan = list("chart-pie", "Problem Map", "Who is most burdened by tourists?", "Problem", "#0284c7"),
    tren = list("chart-line", "Multi-Year Trends", "How does density change each year?", "Problem", "#0284c7"),
    kelompok = list("shield-alt", "Groups and Strategies", "Board of three country groups", "Problem", "#0284c7"),
    bisnis = list("briefcase", "Business Opportunities", "Two models for two problems", "Solution", "#0d9488"),
    produk = list("ticket-alt", "BalancePass Product", "The proposed product", "Solution", "#0d9488"),
    mobile = list("mobile-alt", "Mobile App", "Mockup on a phone screen", "Solution", "#0d9488"),
    prototipe = list("rocket", "Business Simulation", "Is it profitable and does it make an impact?", "Solution", "#0d9488"),
    regresi = list("calculator", "Statistical Analysis", "Economic factors and tourist numbers", "Support", "#64748b"),
    data = list("table", "Complete Dataset", "Data used by the dashboard", "Support", "#64748b")
  )

  output$hero_banner <- renderUI({
    tb <- input$tabs
    if (is.null(tb) || identical(tb, "mulai") || is.null(pg_info[[tb]])) return(NULL)
    p <- pg_info[[tb]]
    d <- dat()
    tags$div(
      class = "pg-head", style = paste0("--pg:", p[[5]], ";"),
      tags$div(class = "pg-ico", icon(p[[1]])),
      tags$div(class = "pg-txt",
               tags$div(class = "pg-crumb", p[[4]]),
               tags$div(class = "pg-title", p[[2]]),
               tags$div(class = "pg-sub", p[[3]])),
      tags$div(class = "pg-badges",
               tags$span(class = "pg-b", paste0(n_distinct(d$negara), " countries")),
               tags$span(class = "pg-b", paste0(min(d$tahun, na.rm = TRUE), " - ", max(d$tahun, na.rm = TRUE))),
               tags$span(class = "pg-b", paste0(nrow(d), " observations")))
    )
  })

  output$country_strip <- renderUI(NULL)

  # Sidebar: legenda warna
  output$sidebar_info_widget <- renderUI({
    l <- get_lang()
    isi <- list(c("#f43f5e", tr("cat_over", l)), c("#f59e0b", tr("cat_balanced", l)), c("#0d9488", tr("cat_under", l)))
    tags$div(
      class = "sidebar-info-card side-legend",
      tags$div(class = "sl-t", "Legend"),
      lapply(isi, function(x) tags$div(class = "sl-row", tags$span(class = "sl-dot", style = paste0("background:", x[1], ";")), x[2])),
      tags$div(class = "sl-foot", paste0(tr("sidebar_course", l), " - ", tr("sidebar_group", l)))
    )
  })

  # Beranda
  output$home_stats <- renderUI({
    d <- d_terbaru()
    req(nrow(d) > 0)
    over <- d$negara[d$kelompok %in% "Over tourism"]
    under <- d$negara[d$kelompok %in% "Undertourism"]
    top <- d[which.max(d$rasio_turis_penduduk), ]
    stat <- function(n, l) tags$div(class = "home-stat", tags$div(class = "home-stat-n", n), tags$div(class = "home-stat-l", l))
    tags$div(
      class = "home-stats",
      stat(length(over), "over tourism"),
      stat(length(under), "undertourism"),
      stat(paste0(fmt(top$rasio_turis_penduduk), "x"), paste0("highest: ", tr_negara(top$negara, "en"))),
      stat(n_distinct(dat()$negara), "countries analyzed")
    )
  })

  iso3 <- c(Brasil = "BRA", India = "IND", Indonesia = "IDN", Italia = "ITA", Jepang = "JPN",
            Kroasia = "HRV", Mesir = "EGY", Prancis = "FRA", Spanyol = "ESP", Thailand = "THA")

  output$home_map <- renderPlotly({
    d <- d_terbaru()
    d$iso <- unname(iso3[as.character(d$negara)])
    d <- d[!is.na(d$iso), ]
    req(nrow(d) > 0)
    d$kat <- ifelse(is.na(d$kelompok), "Seimbang", d$kelompok)
    d$tip <- paste0("<b>", tr_negara(d$negara, "en"), "</b><br>", d$kat, "<br>", fmt(d$rasio_turis_penduduk), " turis per penduduk")
    p <- plot_ly()
    for (k in names(warna_kategori)) {
      s <- d[d$kat == k, ]
      if (nrow(s) == 0) next
      col <- warna_kategori[[k]]
      p <- add_trace(p, data = s, type = "choropleth", locations = ~iso, z = rep(1, nrow(s)),
                     colorscale = list(list(0, col), list(1, col)), showscale = FALSE, showlegend = FALSE,
                     text = ~tip, hoverinfo = "text",
                     marker = list(line = list(color = "#ffffff", width = 1)))
    }
    p %>%
      layout(
        geo = list(showframe = FALSE, showcoastlines = FALSE, showland = TRUE, landcolor = "#e3ecf6",
                   showcountries = TRUE, countrycolor = "#ffffff", showlakes = FALSE,
                   bgcolor = "rgba(0,0,0,0)", projection = list(type = "natural earth")),
        margin = list(t = 0, b = 0, l = 0, r = 0),
        paper_bgcolor = "rgba(0,0,0,0)"
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$home_strip <- renderUI({
    d <- d_terbaru()
    d <- d[!is.na(d$rasio_turis_penduduk), ]
    d <- d[order(-d$rasio_turis_penduduk), ]
    req(nrow(d) >= 4)
    pilih <- rbind(d[1:2, ], d[(nrow(d) - 1):nrow(d), ])
    tags$div(
      class = "strip", style = "margin-bottom:24px;",
      lapply(seq_len(4), function(i) {
        r <- pilih[i, ]
        kat <- if (is.na(r$kelompok)) "Seimbang" else r$kelompok
        u <- url_bendera(r$negara)
        tags$div(
          class = "strip-card", style = paste0("--sc:", warna_kategori[[kat]], ";"),
          if (!is.null(u)) tags$img(src = u, alt = ""),
          tags$div(
            tags$div(class = "strip-n", tr_negara(r$negara, "en")),
            tags$div(class = "strip-k", if (kat == "Seimbang") "Balanced" else kat),
            tags$div(class = "strip-v", paste0(fmt(r$rasio_turis_penduduk), "x tourists per resident"))
          )
        )
      })
    )
  })

  # Papan kelompok
  output$rekom <- renderUI({
    l <- get_lang()
    d <- d_kel() %>% filter(!is.na(kelompok))
    maks <- suppressWarnings(max(d$rasio_turis_penduduk, na.rm = TRUE))
    kolom <- lapply(c("Over tourism", "Seimbang", "Undertourism"), function(kat) {
      d_kat <- d %>% filter(kelompok == kat) %>% arrange(desc(rasio_turis_penduduk))
      st <- rekomendasi_styling[[kat]]
      judul <- if (kat == "Over tourism") tr("cat_over", l) else if (kat == "Undertourism") tr("cat_under", l) else tr("cat_balanced", l)
      pre <- if (kat == "Over tourism") "recom_over" else if (kat == "Undertourism") "recom_under" else "recom_bal"
      kartu <- if (nrow(d_kat) > 0) {
        lapply(seq_len(nrow(d_kat)), function(i) kartu_negara(d_kat[i, ], kat, l, maks))
      } else {
        list(tags$div(class = "nc-empty", icon("globe-asia"), tr("empty_recom_cat", l)))
      }
      tags$div(
        class = "kb-col", style = paste0("--nc:", st$warna_border, "; --nc-bg:", st$warna_bg, ";"),
        tags$div(
          class = "kb-head",
          tags$span(class = "kb-ico", icon(st$icon)),
          tags$div(tags$div(class = "kb-title", judul), tags$div(class = "kb-sub", tr(paste0(pre, "_desc"), l))),
          tags$span(class = "kb-count", nrow(d_kat))
        ),
        tags$div(class = "kb-cards", kartu),
        tags$details(
          class = "kb-pol",
          tags$summary(icon("lightbulb"), " Rekomendasi kebijakan"),
          tags$ul(
            tags$li(tr(paste0(pre, "_p1"), l)),
            tags$li(tr(paste0(pre, "_p2"), l)),
            tags$li(tr(paste0(pre, "_p3"), l))
          )
        )
      )
    })
    tags$div(dir = arah_teks(l), class = "kb-grid", kolom)
  })

  # Peluang bisnis: kartu visual
  bz_stat <- function(n, l) tags$div(class = "bz-stat", tags$div(class = "bz-stat-n", n), tags$div(class = "bz-stat-l", l))

  bz_kartu <- function(w1, w2, ikon, judul, sub, tag, kat, trio, bukti, catatan, tambah) {
    tags$div(
      class = "bz-card", style = paste0("--bz:", w1, "; --bz2:", w2, ";"),
      tags$div(
        class = "bz-head",
        tags$div(class = "bz-ico", icon(ikon)),
        tags$div(tags$div(class = "bz-t", judul), tags$div(class = "bz-s", sub)),
        tags$span(class = "bz-tag", tag)
      ),
      tags$div(
        class = "bz-body",
        tags$div(class = "bz-lbl", "Related countries (latest data)"),
        bis2_negara(kat),
        tags$div(class = "bz-lbl", "Business model"),
        tags$div(class = "bz-trio",
                 lapply(trio, function(t) tags$div(class = "bz-tile", icon(t[[1]]), tags$b(t[[2]]), tags$span(t[[3]])))),
        tags$div(class = "bz-lbl", "Real-world evidence"),
        tags$div(class = "bz-ev", bukti),
        tags$div(class = "bz-note", catatan),
        tags$details(class = "kb-pol", style = paste0("--nc:", w1, ";"),
                     tags$summary("Added value and limitations"), tambah)
      )
    )
  }

  output$bis2_over <- renderUI({
    bz_kartu(
      "#f43f5e", "#be123c", "fire", "Smart Visit Manager", "Controlling crowding at overcrowded sites", "B2G", "Over tourism",
      list(list("coins", "Payer", "Local government and site managers"),
           list("ticket-alt", "Product", "Timed tickets, quotas, levies"),
           list("file-invoice-dollar", "Revenue", "Fee per ticket + site license")),
      list(bz_stat("60 days", "paid days in Venice, 2026 (city example)"),
           bz_stat("5-10 euro", "fee per day-tripper"),
           bz_stat("> 5 million euro", "2026 season revenue")),
      "Venice is in Italy, which has Balanced status in the latest data. So this is a city-level policy example, not proof of the country classification. Its effect on crowding is still debated. Check and cite the official sources in the report.",
      tags$p(style = "margin:6px 0 0;",
             "Per-site ticketing already exists. The added value: linking the quotas of crowded sites with offers at quiet sites in one app. ",
             "Over tourism status is computed per country, but the problem happens at specific sites or cities.")
    )
  })

  output$bis2_under <- renderUI({
    bz_kartu(
      "#0d9488", "#0369a1", "compass", "Heritage Discovery Pass", "Steering tourists to quiet heritage sites", "B2C", "Undertourism",
      list(list("user-friends", "Payer", "Culture tourists in that country"),
           list("passport", "Product", "Multi-site Pass + stamp passport"),
           list("percentage", "Revenue", "Pass price minus revenue share")),
      list(bz_stat("Paris", "Museum Pass, a multi-site pass"),
           bz_stat("Rome", "Roma Pass, a multi-site pass"),
           bz_stat("Camino", "pilgrim stamp passport to Santiago")),
      "Paris, Rome, and the Camino de Santiago are in France, Italy, and Spain, which do not have Undertourism status in the latest data (in the data: Brazil and India). So these are examples of similar products, not proof of the country classification. Not yet proven: whether tourists will change routes for stamps, so the simulation uses an assumption of additional visits. Check and cite the sources in the report.",
      tags$p(style = "margin:6px 0 0;",
             "Existing passes almost all sell iconic sites. This Pass deliberately steers tourists to quiet sites, and the money goes back to the surrounding community. ",
             "The tourist-to-resident ratio can be low simply because the population is large, so treat Undertourism status as an early indication.")
    )
  })

  output$bis2_risiko <- renderUI({
    r <- list(
      list("hourglass-half", "Slow sales", "Government tenders can take months."),
      list("exchange-alt", "Tourists move, not vanish", "Cancellations mean lost spending. Counted in the simulation."),
      list("bullseye", "Visits must be additional", "If routes do not change, the problem is not solved."),
      list("globe", "Data is still per country", "Strong evidence needs data per site or city."),
      list("balance-scale", "Balanced only needs monitoring", "No solution needs to be sold."),
      list("user-shield", "Tourist data privacy", "Rules such as GDPR must be followed.")
    )
    tags$div(
      class = "rs-grid",
      lapply(r, function(x) {
        tags$div(class = "rs-card",
                 tags$div(class = "rs-ico", icon(x[[1]])),
                 tags$div(tags$div(class = "rs-t", x[[2]]), tags$div(class = "rs-d", x[[3]])))
      })
    )
  })

  # # Handler Unduh CSV
  output$dl_csv <- downloadHandler(
    filename = function() {
      paste0("data_tourism_kelompok6_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(dat(), file, row.names = FALSE)
    }
  )
}

# ---------------------------------------------------------------------
# 5. INISIALISASI APLIKASI SHINY
# ---------------------------------------------------------------------
shinyApp(ui, server)

# ---- Patch10 ----

# ---- Patch11 ----

# ---- Patch12 ----

# ---- Patch13 ----

# ---- Patch14 ----

