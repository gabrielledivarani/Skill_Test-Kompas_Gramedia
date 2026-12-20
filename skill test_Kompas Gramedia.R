# ==============================================================================
# Kompas Gramedia - Skill Test Analysis
# Import Dataset.xlsx into R
# ==============================================================================

# Load library
library(readxl)
library(dplyr)
library(lubridate)
library(tidyr)
library(stringr)
library(ggplot2)
library(scales)
library(ggrepel)
library(gridExtra)
library(grid)

# Path file Excel (menggunakan path relatif jika working directory sudah sesuai,
# atau fallback ke path absolut folder kerja)
file_path <- if (file.exists("Dataset.xlsx")) {
  "Dataset.xlsx"
} else {
  "D:/1kerja/Kompas Gramedia/Dataset.xlsx"
}

# Cek daftar sheet yang tersedia di Dataset.xlsx
sheets <- excel_sheets(file_path)
print(sheets)

# Membaca masing-masing sheet ke dalam dataframe/tibble
df_note <- read_excel(file_path, sheet = "Note")
df_performance <- read_excel(file_path, sheet = "Performance Website")
df_landing_page <- read_excel(file_path, sheet = "Top Landing Page")

# Ringkasan awal struktur masing-masing dataset
cat("\n--- Note ---\n")
glimpse(df_note)

cat("\n--- Performance Website ---\n")
glimpse(df_performance)

cat("\n--- Top Landing Page ---\n")
glimpse(df_landing_page)

# ==============================================================================
# Menghitung User per Bulan Berdasarkan Media
# ==============================================================================
# Catatan: Di Excel, nilai Month tersimpan sebagai tanggal di tahun 2026
# (mis. "Jan-25" menjadi 2026-01-25), sedangkan tahun sebenarnya ada di kolom Year.
# Karena itu, bulan diambil dari month(Month) dan digabung dengan kolom Year.

df_performance_clean <- df_performance %>%
  mutate(
    Year = as.integer(Year),
    Month_Num = month(Month),
    Period = make_date(Year, Month_Num, 1),
    Month_Label = format(Period, "%Y-%m")
  )

# 1. Format panjang (long): total user per bulan untuk setiap media
user_per_bulan_media <- df_performance_clean %>%
  group_by(Media, Year, Month_Num, Month_Label, Period) %>%
  summarise(Total_Users = sum(Users, na.rm = TRUE), .groups = "drop") %>%
  arrange(Period, Media)

# 2. Format lebar (wide): perbandingan user per bulan antar media
user_per_bulan_wide <- user_per_bulan_media %>%
  select(Month_Label, Media, Total_Users) %>%
  pivot_wider(names_from = Media, values_from = Total_Users) %>%
  arrange(Month_Label)

# 3. Ringkasan rata-rata, minimum, dan maksimum user per bulan per media
summary_user_media <- user_per_bulan_media %>%
  group_by(Media) %>%
  summarise(
    Jumlah_Bulan = n(),
    Total_Users_Periode = sum(Total_Users),
    Rata_Rata_User_Per_Bulan = mean(Total_Users),
    Min_Users = min(Total_Users),
    Max_Users = max(Total_Users),
    .groups = "drop"
  ) %>%
  arrange(desc(Rata_Rata_User_Per_Bulan))

cat("\n--- User per Bulan Berdasarkan Media (Wide) ---\n")
print(user_per_bulan_wide, n = Inf)

cat("\n--- Ringkasan User per Bulan per Media ---\n")
print(summary_user_media, n = Inf, width = Inf)

# ==============================================================================
# Rata-rata Users per Bulan Tahun 2025 vs 2026 & Persentase Perubahan
# ==============================================================================
# Catatan: Data tahun 2025 terdiri dari 12 bulan (Jan-Des 2025),
# sedangkan data tahun 2026 terdiri dari 8 bulan (Jan-Agu 2026).

avg_user_per_tahun <- user_per_bulan_media %>%
  group_by(Media, Year) %>%
  summarise(
    Jumlah_Bulan = n(),
    Rata_Rata_Users_Per_Bulan = mean(Total_Users),
    .groups = "drop"
  )

perbandingan_user_2025_2026 <- avg_user_per_tahun %>%
  select(Media, Year, Rata_Rata_Users_Per_Bulan) %>%
  pivot_wider(
    names_from = Year,
    values_from = Rata_Rata_Users_Per_Bulan,
    names_prefix = "Avg_"
  ) %>%
  mutate(
    Selisih = Avg_2026 - Avg_2025,
    Perubahan_Persen = ((Avg_2026 - Avg_2025) / Avg_2025) * 100,
    Keterangan = case_when(
      Perubahan_Persen > 0 ~ "Naik",
      Perubahan_Persen < 0 ~ "Turun",
      TRUE ~ "Tetap"
    )
  ) %>%
  arrange(desc(Perubahan_Persen))

cat("\n--- Rata-rata Users per Bulan per Tahun (2025 vs 2026) ---\n")
print(avg_user_per_tahun, n = Inf, width = Inf)

cat("\n--- Perbandingan Rata-rata Users per Bulan: 2025 vs 2026 ---\n")
print(perbandingan_user_2025_2026, n = Inf, width = Inf)

# ==============================================================================
# Menambahkan Kolom Tanggal & Kategori pada Sheet Top Landing Page
# ==============================================================================
# 1. Ekstraksi Tanggal dari URL:
#    - CNBC memiliki format /YYYYMMDDHHMMSS-.../ (8 angka pertama = YYYYMMDD)
#    - Money Kompascom memiliki format /YYYY/MM/DD/ setelah /read/
#    - Detikcom (d-xxxxxxx) dan Kontan tidak memiliki tanggal pada URL -> NA
# 2. Klasifikasi Kategori dari judul URL (slug) & rubrik URL (hasil audit 3.600 URL)

df_landing_page <- df_landing_page %>%
  mutate(
    tanggal_cnbc = str_extract(URL, "(?<=/)(19|20)[0-9]{6}(?=[0-9]{6}-)"),
    tanggal_kompas = str_extract(URL, "(?<=/)(19|20)[0-9]{2}/[0-9]{2}/[0-9]{2}(?=/)") %>%
      str_remove_all("/"),
    Tanggal = ymd(coalesce(tanggal_cnbc, tanggal_kompas), quiet = TRUE),
    sec_url = str_extract(URL, "^[^/]+/[^/]+") %>% str_to_lower(),
    judul_url = URL %>%
      str_remove("[?#].*$") %>%
      str_remove("(/amp)?/?$") %>%
      str_remove("\\.html$") %>%
      str_extract("[^/]+$") %>%
      str_replace_all("[-._]+", " ") %>%
      str_to_lower() %>%
      str_squish(),
    Kategori = case_when(
      # 0. Pengecualian eksplisit hasil verifikasi isi halaman (URL ambigu/viral)
      str_detect(judul_url, "\\b(lagu mbg|bahlil ganteng|yakuza manages)\\b") ~ "Lainnya",

      # 1. Kalender & Libur Nasional (spesifik libur resmi/tanggal merah, bukan promo tiket liburan)
      str_detect(judul_url, "\\b(tanggal merah|cuti bersama|kalender|long weekend|libur nasional|libur resmi|status libur|libur apa|daftar libur|libur atau cuti)\\b") ~ "Kalender & Libur Nasional",

      # 2. Religi (ibadah, surat Al-Quran, haji, tahun baru Islam)
      str_detect(judul_url, "\\b(surat al|surat an|surat ar|surat as|surat yasin|surat pendek|doa|asmaul husna|sholat|shalat|puasa|zakat|ramadhan|idul fitri|idul adha|insyaallah|arab latin|bahasa arab|ayat|muharram|tahun baru islam|daftar tunggu haji|jemaah haji|organisasi islam|daftar agama)\\b") |
        str_detect(sec_url, "/syariah$") ~ "Religi",

      # 3. Ritel & Konsumen (cek sebelum Olahraga agar Promo Indomaret Piala Dunia masuk Ritel)
      str_detect(judul_url, "\\b(promo|indomaret|alfamart|superindo|carrefour|mitra10|azko|ace hardware|diskon|katalog|shopee|tokopedia|toko online|seller|umkm|prj|beras|ayam|telur|cabai|sembako|bulog|minyakita|pangan|gerai|minimarket|swalayan|pasar tanah abang|live shopping|rokok|jastiper|cod|mal terbesar|mal besar|indomie|khong guan|jam tangan|flagship store)\\b") ~ "Ritel & Konsumen",

      # 4. Olahraga & Gaya Hidup (Piala Dunia, sepak bola, wisata, hiburan)
      str_detect(judul_url, "\\b(piala dunia|sepak bola|fifa|ronaldo|messi|cucurella|juara piala dunia|juara dunia|timnas|liga inggris|wasit|half time|olimpiade|badminton|motogp|pendaki|gunung terpendek|wisata|pantai khusus|ikan dori|ikan patin|box office|spider man|star wars|nobar|netflix|film|konser|tiket konser|song jae rim|layang layang)\\b") |
        str_detect(sec_url, "^(style|lifestyle)\\.") ~ "Olahraga & Gaya Hidup",

      # 5. Peristiwa & Bencana (cek sebelum Geopolitik/Bisnis agar gempa/kebakaran tidak salah masuk)
      str_detect(judul_url, "\\b(gempa|tsunami|erupsi|banjir|longsor|kebakaran|terbakar|ludes|demo|unjuk rasa|ricuh|bmkg|bencana|tabrakan|kecelakaan|knkt|korban|evakuasi|malapetaka|macet|kemacetan|jalan ditutup|bom|meledak|tewas|sandera|lockdown)\\b") ~ "Peristiwa & Bencana",

      # 6. Hukum & Kriminal
      str_detect(judul_url, "\\b(tersangka|korupsi|tppu|kejagung|jaksa agung|jampidsus|febrie|kpk|polisi|polri|ppatk|judi online|judol|penipuan|scam|modus baru|ilegal|buronan|penangkapan|ditangkap|ditahan|diinterogasi|kejahatan|vonis|pidana|sengketa|gugatan|eksekusi|operasi patuh|rekayasa keuangan|panama papers|money game)\\b") ~ "Hukum & Kriminal",

      # 7. Desil Kemensos/BPS dicek sebelum Energi agar artikel "Desil Pertalite" masuk Kebijakan Pemerintah
      str_detect(judul_url, "\\b(desil|dtsen|bansos|pkh|bpnt|kemensos|bgn|badan gizi|makan bergizi|mbg)\\b") ~ "Kebijakan Pemerintah",

      # 8. Energi & BBM (cek sebelum Emas & Komoditas agar solar B50 sawit & mobil hybrid/listrik masuk Energi)
      str_detect(judul_url, "\\b(bbm|pertamina|pertamax|pertalite|solar|dexlite|pertamina dex|biosolar|spbu|shell|listrik|pln|mati lampu|minyak|brent|wti|opec|kilang|migas|bph migas|skk migas|gas|lpg|elpiji|cng|energi|b50|biodiesel|pltu|plts|mobil listrik|mobil hybrid|kendaraan listrik|ioniq)\\b") |
        str_detect(sec_url, "/energi$") ~ "Energi & BBM",

      # 9. Teknologi & Digital (cek sebelum Emas agar HP baterai 7000mAh masuk Teknologi, bukan Komoditas)
      str_detect(judul_url, "\\b(ai|gpt|chatgpt|claude|grok|gemini|nvidia|chip|semikonduktor|samsung|iphone|xiaomi|itel|hp murah|hp 3 jutaan|hp android|smartphone|laptop|rtx|aplikasi|software|data center|starlink|starlite|indihome|internet|telkom|digital|gadget|teknologi|top up game|smartfren|xlsmart)\\b") ~ "Teknologi & Digital",

      # 10. Emas & Komoditas
      str_detect(judul_url, "\\b(emas|antam|ubs|galeri|pegadaian|batangan|buyback|logam mulia|perak|nikel|batu bara|batubara|tembaga|timah|mineral|tambang|freeport|iup|sawit|cpo|komoditas)\\b") ~ "Emas & Komoditas",

      # 11. Ketenagakerjaan (cek sebelum Kebijakan Pemerintah agar gaji ASN / PPPK / BPJS Ketenagakerjaan tetap di Ketenagakerjaan)
      str_detect(judul_url, "\\b(gaji|umr|ump|umk|upah|thr|pesangon|tunjangan|bpjs ketenagakerjaan|jht|taspen|nip|pensiun|lowongan kerja|cari kerja|loker|melamar kerja|rekrutmen|pcpm|cv ats|phk|buruh|karyawan|pegawai|pekerja informal|asn|pns|pppk|cpns|bkn|ppg|guru|outsourcing|magang|maganghub|sertifikasi kompetensi|karier|interview|lamaran pekerjaan|bolos kerja|kerja dekat rumah|sekolah kedinasan|open to work|linkedin|kusir delman)\\b") ~ "Ketenagakerjaan",

      # 12. Nilai Tukar & Moneter (cek sebelum Kebijakan & Perbankan agar suku bunga BI, yuan, inflasi tetap di Moneter)
      str_detect(judul_url, "\\b(rupiah|dolar|dollar|usd|yuan|yen|euro|chf|kurs|valas|mata uang|money changer|suku bunga|bi rate|bank indonesia|perry warjiyo|destry|gubernur bi|bos baru bi|nasib bi|inflasi|deflasi|moneter|the fed|fed|cadangan devisa|program strategis bi|citra nusantara|uang tunai|modal asing)\\b") |
        (str_detect(judul_url, "\\bbi\\b") & str_detect(judul_url, "\\b(bunga|transaksi|yuan|kurs|cadangan|devisa|kebijakan)\\b")) ~ "Nilai Tukar & Moneter",

      # 13. Transportasi & Logistik (cek sebelum Pasar Modal & Kebijakan agar Tol Puncak & ongkos transportasi masuk Transportasi)
      str_detect(judul_url, "\\b(krl|lrt|mrt|kai|ka|whoosh|kereta|gapeka|transjakarta|jr connexion|tiket|mudik|tol|jalan perbatasan|jalan ekstrem|pesawat|garuda|maskapai|pelni|ojol|gojek|grab|bandara|pelabuhan|pelita air|asdp|penyeberangan|kemenhub|parkir|penumpang|ongkos transportasi|jne|j t express|spx express|lion parcel|sicepat|anteraja|pos indonesia|resi|ongkir|paket|pengiriman|ekspedisi)\\b") |
        (str_detect(judul_url, "\\bkapal\\b") & !str_detect(judul_url, "\\bperang\\b")) ~ "Transportasi & Logistik",

      # 14. Kebijakan Pemerintah (cek sebelum Pasar Modal / Perbankan agar SBN utang, transfer ke daerah, PBB, UU PFII, PIP masuk Kebijakan)
      str_detect(judul_url, "\\b(prabowo|purbaya|airlangga|susi|menkeu|kemenkeu|bahlil|apbn|anggaran|transfer ke daerah|pajak|pbb|ppn|pph|npwp|coretax|cortex|cukai|bps|pip|kis pbi|bpjs kesehatan|bpkh|bantuan|subsidi|pemerintah|pemprov|presiden|menteri|wamen|mentan|menkop|bapanas|bumn|kopdes|koperasi desa|koperasi merah putih|ekspor|impor|tarif|bpn|atrbpn|ptsl|sertifikat|dukcapil|kartu keluarga|kk online|dirjen|hut ri|upacara|istana|ikn|dhe sda|pfii|pusat finansial|rektor|alutsista|jokowi|bendungan|waduk|lepas status wni|demam babi|kementan|blt)\\b") ~ "Kebijakan Pemerintah",

      # 15. Pasar Modal & Investasi
      str_detect(judul_url, "\\b(saham|ihsg|bursa|msci|ipo|dividen|emiten|bei|reksadana|reksa dana|equity fund|obligasi|bond|sbn|ori|sukuk|kripto|crypto|bitcoin|investor|investasi|danantara|sekuritas|wall street|sp 500|nasdaq|dow|nikkei|kospi|rights issue|rups|komisaris|pemodal asing|berjangka|trading|bbca|bbri|bmri|bbni|tlkm|unvr|pwon|bnbr|goto|asii|adro|ptba|antm|cbdk)\\b") |
        str_detect(URL, "/reksadana/") ~ "Pasar Modal & Investasi",

      # 16. Perbankan & Keuangan
      str_detect(judul_url, "\\b(bank|perbankan|bpd|bca|klikbca|bri|brilink|bni|mandiri|btn|bsi|seabank|ocbc|ojk|lps|atm|rekening|transfer|kredit|kur|kpr|pinjol|pinjaman|paylater|qris|kartu kredit|e money|emoney|fintech|tabungan|deposito|biaya admin|bunga|gopay|ovo|dana|shopeepay|asuransi|pialang|slik|wealth management|usia 30|usia 25|menabung)\\b") |
        str_detect(sec_url, "consumer-banking|/fintech$") ~ "Perbankan & Keuangan",

      # 16. Edukasi & Istilah (cek sebelum Geopolitik agar "konferensi dunia" / "paru-paru dunia" masuk Edukasi)
      str_detect(judul_url, "\\b(apa itu|pengertian|artinya|arti|kepanjangan|singkatan|bedanya|perbedaan|contoh|contohnya|mengenal|ciri|fungsi|jenis|sejarah|asal usul|benar atau salah|panduan|manfaat|julukan|paru paru dunia|ilmuwan palsu|gelar sarjana|ukt|daftar gubernur|kabupaten dan kota|nama kota|smp negeri|kemerdekaan indonesia|benua asia|ibukotanya|gram|kilogram|ons|status jalan|pivot table|radio)\\b") ~ "Edukasi & Istilah",

      # 17. Ekonomi Makro
      str_detect(judul_url, "\\b(ekonomi|resesi|pdb|gdp|pertumbuhan|daya beli|warung madura|imf|bank dunia|world bank|neraca|pengangguran|kemiskinan|termiskin|kesenjangan|standar kaya|manufaktur|negara maju|fdi|investment grade)\\b") ~ "Ekonomi Makro",

      # 18. Geopolitik & Global (tanpa menjaring "meninggal dunia")
      str_detect(judul_url, "\\b(perang|iran|israel|gaza|hamas|khamenei|ayatollah|selat hormuz|kim jong un|korut|korea utara|rusia|ukraina|putin|trump|netanyahu|milisi|sniper|kapal perang|konflik|geopolitik|jepang|china|tiongkok|amerika|eropa|venezuela|pm inggris|starmer|global|asean)\\b") |
        (str_detect(judul_url, "\\bdunia\\b") & !str_detect(judul_url, "\\bmeninggal dunia\\b")) ~ "Geopolitik & Global",

      # 19. Bisnis & Korporasi
      str_detect(judul_url, "\\b(perusahaan|bisnis|korporasi|bikin pt|akuisisi|merger|rugi|laba|pendapatan|properti|apartemen|hotel|pabrik|industri|startup|pailit|bangkrut|bangkrutnya|sritex|tutup|bos|konglomerat|terkaya|super tajir|harta|kekayaan|ceo|founder|pemilik|profil|pengusaha|entitas|dirut|onitsuka|asics|elon musk|prajogo pangestu|adiguna sutowo|sukanto tanoto|haji isam|raffi ahmad|belva|ruangguru|pizza hut|pt pos|mtn|brand|giias|suv|jetour|sucofindo|keripik|mixue|tianlala|kuliner korea)\\b") ~ "Bisnis & Korporasi",

      # 20. Fallback rubrik/subdomain URL jika slug masih ambigu
      str_detect(sec_url, "^investasi\\.kontan|^stocksetup\\.kontan|/bursa-dan-valas$") ~ "Pasar Modal & Investasi",
      str_detect(sec_url, "^(keuangan|finansial)\\.kontan|^personalfinance\\.kontan|/perencanaan-keuangan$") ~ "Perbankan & Keuangan",
      str_detect(sec_url, "^industri\\.kontan|/industri$") ~ "Bisnis & Korporasi",
      str_detect(sec_url, "^internasional\\.kontan") ~ "Geopolitik & Global",
      str_detect(sec_url, "/properti$") ~ "Bisnis & Korporasi",
      str_detect(sec_url, "/infrastruktur$") ~ "Transportasi & Logistik",
      str_detect(sec_url, "^(sosok|peluangusaha|kilaskorporasi)\\.kontan|/sosok$|/solusiukm$|/entrepreneur$") ~ "Bisnis & Korporasi",
      str_detect(sec_url, "^momsmoney\\.kontan|/mymoney$") ~ "Ritel & Konsumen",

      TRUE ~ "Lainnya"
    )
  ) %>%
  select(-tanggal_cnbc, -tanggal_kompas, -sec_url, -judul_url)

# Ringkasan kelengkapan tanggal dan distribusi kategori Top Landing Page
cat("\n--- Kelengkapan Kolom Tanggal per Media (Top Landing Page) ---\n")
df_landing_page %>%
  group_by(Media) %>%
  summarise(
    Total_URL = n(),
    Tanggal_Terisi = sum(!is.na(Tanggal)),
    Tanggal_NA = sum(is.na(Tanggal)),
    .groups = "drop"
  ) %>%
  print(width = Inf)

cat("\n--- Ringkasan Kategori Top Landing Page ---\n")
summary_landing_kategori <- df_landing_page %>%
  group_by(Kategori) %>%
  summarise(
    Jumlah_URL = n(),
    Total_Clicks = sum(`Total Clicks`, na.rm = TRUE),
    Rata_Rata_Clicks = mean(`Total Clicks`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Clicks))

print(summary_landing_kategori, n = Inf, width = Inf)

cat("\n--- Sample 10 Baris Top Landing Page (dengan Tanggal & Kategori) ---\n")
print(head(df_landing_page, 10), width = Inf)

# ==============================================================================
# Visualisasi Tren Page Views (Januari 2025 - Agustus 2026)
# Highlight: Money kompascom vs 3 Kompetitor
# ==============================================================================

df_views_plot <- df_performance_clean %>%
  filter(Period >= as.Date("2025-01-01") & Period <= as.Date("2026-08-01")) %>%
  mutate(
    Media_Label = case_when(
      Media == "Money kompascom" ~ "Money Kompas.com",
      TRUE ~ Media
    ),
    Is_Highlight = Media == "Money kompascom"
  )

# Data titik akhir (Agustus 2026) untuk direct labeling di sisi kanan garis
df_end_labels <- df_views_plot %>%
  filter(Period == max(Period)) %>%
  mutate(
    Label_Text = ifelse(
      Is_Highlight,
      paste0(Media_Label, "\n", number(Views / 1e6, accuracy = 0.1, decimal.mark = ","), " jt"),
      paste0(Media_Label, "  •  ", number(Views / 1e6, accuracy = 0.1, decimal.mark = ","), " jt")
    ),
    Label_Fill = ifelse(Is_Highlight, "#005BAC", "#FFFFFF"),
    Label_Color = ifelse(Is_Highlight, "#FFFFFF", "#475569"),
    Label_Size = ifelse(Is_Highlight, 3.6, 3.1)
  )

# Titik penting pada garis Money Kompas.com (puncak 2025, akhir 2025, puncak 2026)
df_kompas_callouts <- df_views_plot %>%
  filter(
    Media == "Money kompascom",
    Month_Label %in% c("2025-03", "2025-12", "2026-05")
  ) %>%
  arrange(Period) %>%
  mutate(
    Callout_Text = paste0(
      c("Puncak '25 (Mar): ", "Des '25: ", "Puncak '26 (Mei): "),
      number(Views / 1e6, accuracy = 0.1, decimal.mark = ","), " jt"
    ),
    nudge_y_val = c(6.5e6, -6.5e6, 9.0e6)
  )

# Label sumbu X berbahasa Indonesia (2 baris untuk pergantian tahun)
bulan_id <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun",
              "Jul", "Agu", "Sep", "Okt", "Nov", "Des")
x_breaks <- sort(unique(df_views_plot$Period))
x_labels <- sapply(x_breaks, function(d) {
  m <- month(d)
  y <- year(d)
  if (m == 1) {
    paste0(bulan_id[m], "\n", y)
  } else {
    bulan_id[m]
  }
})

# Palet warna: Money Kompas.com biru tegas (#005BAC), 3 kompetitor warna berbeda namun diredam
media_colors <- c(
  "Money Kompas.com" = "#005BAC",
  "CNBCIndonesia"    = "#94A3B8",
  "Kontan.co.id"     = "#7CA196",
  "Detik Finance"    = "#C4A484"
)

p_views <- ggplot() +
  # Latar lembut pemisah tahun 2026
  annotate(
    "rect",
    xmin = as.Date("2025-12-16"), xmax = as.Date("2026-08-08"),
    ymin = -Inf, ymax = Inf,
    fill = "#F1F5F9", alpha = 0.55
  ) +
  geom_vline(
    xintercept = as.Date("2025-12-16"),
    linetype = "dashed", color = "#CBD5E1", linewidth = 0.5
  ) +
  annotate(
    "text", x = as.Date("2025-06-15"), y = 98e6,
    label = "2025", color = "#64748B", fontface = "bold", size = 3.8
  ) +
  annotate(
    "text", x = as.Date("2026-04-15"), y = 98e6,
    label = "2026", color = "#475569", fontface = "bold", size = 3.8
  ) +
  # Layer 1: Garis 3 kompetitor (semua garis penuh/solid, warna lembut di belakang)
  geom_line(
    data = filter(df_views_plot, !Is_Highlight),
    aes(x = Period, y = Views, color = Media_Label),
    linewidth = 1.0, alpha = 0.9
  ) +
  geom_point(
    data = filter(df_views_plot, !Is_Highlight),
    aes(x = Period, y = Views, color = Media_Label),
    size = 1.7, alpha = 0.85
  ) +
  # Layer 2: Garis utama Money Kompas.com (halo putih + garis biru tebal di depan)
  geom_line(
    data = filter(df_views_plot, Is_Highlight),
    aes(x = Period, y = Views),
    color = "#FFFFFF", linewidth = 3.6, lineend = "round"
  ) +
  geom_line(
    data = filter(df_views_plot, Is_Highlight),
    aes(x = Period, y = Views, color = Media_Label),
    linewidth = 2.0, lineend = "round"
  ) +
  geom_point(
    data = filter(df_views_plot, Is_Highlight),
    aes(x = Period, y = Views),
    color = "#FFFFFF", fill = "#005BAC", shape = 21, size = 3.4, stroke = 1.0
  ) +
  # Callout titik penting Money Kompas.com dengan garis penunjuk rapi
  geom_label_repel(
    data = df_kompas_callouts,
    aes(x = Period, y = Views, label = Callout_Text),
    nudge_y = df_kompas_callouts$nudge_y_val,
    direction = "y",
    fill = "#EFF6FF",
    color = "#004687",
    fontface = "bold",
    size = 3.0,
    segment.color = "#005BAC",
    segment.size = 0.4,
    min.segment.length = 0,
    box.padding = 0.25,
    label.size = 0.25,
    label.padding = unit(0.24, "lines"),
    show.legend = FALSE
  ) +
  # Direct label gabungan di akhir garis (Agustus 2026) agar tidak bertumpuk
  geom_label_repel(
    data = df_end_labels,
    aes(
      x = Period, y = Views, label = Label_Text,
      fill = I(Label_Fill), color = I(Label_Color), size = I(Label_Size)
    ),
    nudge_x = 14,
    xlim = c(as.Date("2026-08-10"), NA),
    direction = "y",
    hjust = 0,
    fontface = "bold",
    lineheight = 0.98,
    segment.size = 0.45,
    segment.color = ifelse(df_end_labels$Is_Highlight, "#005BAC", "#CBD5E1"),
    min.segment.length = 0,
    box.padding = 0.35,
    label.size = ifelse(df_end_labels$Is_Highlight, 0, 0.25),
    label.padding = unit(0.28, "lines"),
    label.r = unit(0.16, "lines"),
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = media_colors,
    breaks = c("Money Kompas.com", "CNBCIndonesia", "Kontan.co.id", "Detik Finance")
  ) +
  scale_x_date(
    breaks = x_breaks,
    labels = x_labels,
    expand = expansion(mult = c(0.012, 0.15))
  ) +
  scale_y_continuous(
    limits = c(0, 102e6),
    breaks = seq(0, 100e6, by = 20e6),
    labels = function(x) ifelse(x == 0, "0", paste0(x / 1e6, " jt")),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    title = "Tren Page Views Bulanan: Money Kompas.com vs Kompetitor",
    subtitle = "Periode Januari 2025 – Agustus 2026 (juta views)",
    x = NULL,
    y = "Total Page Views",
    color = NULL,
    caption = "Sumber: Dataset Performance Website (Kompas Gramedia) | Jan 2025 – Agu 2026"
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.y = element_line(color = "#E2E8F0", linewidth = 0.45),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.x = element_line(color = "#CBD5E1", linewidth = 0.5),
    axis.text.x = element_text(color = "#475569", size = 9.2, margin = margin(t = 5)),
    axis.text.y = element_text(color = "#475569", size = 9.8),
    axis.title.y = element_text(color = "#334155", size = 10.5, face = "bold", margin = margin(r = 10)),
    plot.title = element_text(color = "#0F172A", size = 17, face = "bold", margin = margin(b = 4)),
    plot.subtitle = element_text(color = "#475569", size = 11.2, margin = margin(b = 12)),
    plot.caption = element_text(color = "#94A3B8", size = 8.8, hjust = 0, margin = margin(t = 12)),
    legend.position = "top",
    legend.justification = "left",
    legend.key.width = unit(1.6, "cm"),
    legend.text = element_text(size = 10, color = "#334155", face = "bold"),
    legend.margin = margin(b = 6),
    plot.margin = margin(t = 14, r = 12, b = 12, l = 12)
  )

# Simpan output resolusi tinggi (wide format 16 x 7.2 inci, 300 dpi) untuk slide PPT
output_chart_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Tren_Page_Views_Money_Kompascom.png"
} else {
  "Tren_Page_Views_Money_Kompascom.png"
}

ggsave(
  filename = output_chart_path,
  plot = p_views,
  device = ragg::agg_png,
  width = 16,
  height = 7.2,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

cat("\nGrafik berhasil disimpan ke:", output_chart_path, "\n")

# ==============================================================================
# Visualisasi Tabel Estetik Kinerja YoY (Jan-Agu 2025 vs Jan-Agu 2026)
# ==============================================================================
# Menggunakan periode yang sebanding (apple-to-apple: Jan-Agu 2025 vs Jan-Agu 2026)
# agar perbandingan YoY tidak bias karena data 2026 hanya sampai Agustus.

tabel_kinerja_yoy <- df_performance_clean %>%
  filter(Month_Num <= 8) %>%
  group_by(Media, Year) %>%
  summarise(
    Users = mean(Users, na.rm = TRUE),
    Views = mean(Views, na.rm = TRUE),
    Visits = mean(Visits, na.rm = TRUE),
    PV_Visit = sum(Views, na.rm = TRUE) / sum(Visits, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Year,
    values_from = c(Users, Views, Visits, PV_Visit)
  ) %>%
  mutate(
    Users_YoY = ((Users_2026 - Users_2025) / Users_2025) * 100,
    Views_YoY = ((Views_2026 - Views_2025) / Views_2025) * 100,
    Visits_YoY = ((Visits_2026 - Visits_2025) / Visits_2025) * 100,
    PV_Visit_YoY = ((PV_Visit_2026 - PV_Visit_2025) / PV_Visit_2025) * 100,
    Media_Display = ifelse(Media == "Money kompascom", "Money Kompas.com", Media),
    Is_Highlight = Media == "Money kompascom"
  ) %>%
  arrange(desc(Is_Highlight), desc(Views_2026))

cat("\n--- Tabel Kinerja YoY (Apple-to-Apple Jan-Agu 2025 vs 2026) ---\n")
print(
  tabel_kinerja_yoy %>%
    select(
      Media = Media_Display,
      Users_2025, Users_2026, Users_YoY,
      Views_2025, Views_2026, Views_YoY,
      Visits_2025, Visits_2026, Visits_YoY,
      PV_Visit_2025, PV_Visit_2026, PV_Visit_YoY
    ),
  width = Inf
)

# Bangun data koordinat sel untuk render tabel estetik beresolusi tinggi (PNG 300 DPI)
fmt_jt <- function(x) paste0(number(x / 1e6, accuracy = 0.1, decimal.mark = ","), " jt")
fmt_dec <- function(x) number(x, accuracy = 0.01, decimal.mark = ",")
fmt_pct <- function(x) paste0(ifelse(x > 0, "+", ""), number(x, accuracy = 0.1, decimal.mark = ","), "%")

# Posisi kolom lebih ringkas/kompak (13 kolom: Media + 4 grup x 3 subkolom)
col_x <- c(1.075, 2.48, 3.15, 3.95, 4.78, 5.45, 6.25, 7.08, 7.75, 8.55, 9.37, 10.02, 10.80)
col_w <- c(1.95,  0.65, 0.65, 0.78, 0.65, 0.65, 0.78, 0.65, 0.65, 0.78, 0.62, 0.62,  0.76)

n_rows <- nrow(tabel_kinerja_yoy)
row_y <- rev(seq_len(n_rows))

df_cells <- bind_rows(lapply(seq_len(n_rows), function(i) {
  r <- tabel_kinerja_yoy[i, ]
  vals <- c(
    r$Media_Display,
    fmt_jt(r$Users_2025), fmt_jt(r$Users_2026), fmt_pct(r$Users_YoY),
    fmt_jt(r$Views_2025), fmt_jt(r$Views_2026), fmt_pct(r$Views_YoY),
    fmt_jt(r$Visits_2025), fmt_jt(r$Visits_2026), fmt_pct(r$Visits_YoY),
    fmt_dec(r$PV_Visit_2025), fmt_dec(r$PV_Visit_2026), fmt_pct(r$PV_Visit_YoY)
  )
  yoy_num <- c(
    NA, NA, NA, r$Users_YoY,
    NA, NA, r$Views_YoY,
    NA, NA, r$Visits_YoY,
    NA, NA, r$PV_Visit_YoY
  )
  tibble(
    row_id = i,
    y = row_y[i],
    col_id = seq_along(col_x),
    x = col_x,
    w = col_w,
    text = vals,
    yoy_val = yoy_num,
    is_yoy = col_id %in% c(4, 7, 10, 13),
    is_media = col_id == 1,
    is_highlight = r$Is_Highlight
  )
})) %>%
  mutate(
    pill_fill = case_when(
      !is_yoy ~ NA_character_,
      yoy_val >= 0 ~ "#DCFCE7",
      yoy_val > -25 ~ "#FEF3C7",
      TRUE ~ "#FEE2E2"
    ),
    text_color = case_when(
      is_yoy & yoy_val >= 0 ~ "#15803D",
      is_yoy & yoy_val > -25 ~ "#B45309",
      is_yoy ~ "#B91C1C",
      is_highlight & is_media ~ "#005BAC",
      is_highlight ~ "#0F172A",
      is_media ~ "#1E293B",
      TRUE ~ "#475569"
    ),
    text_face = case_when(
      is_highlight | is_yoy | is_media ~ "bold",
      TRUE ~ "plain"
    )
  )

# Spanner headers & subheaders
df_spanners <- tibble(
  xmin = c(0.10, 2.15, 4.45, 6.75, 9.05),
  xmax = c(2.05, 4.35, 6.65, 8.95, 11.20),
  xmid = (xmin + xmax) / 2,
  label = c("MEDIA", "USERS / BULAN", "VIEWS / BULAN", "VISITS / BULAN", "PV / VISIT")
)

df_subheaders <- tibble(
  x = col_x,
  label = c("", rep(c("'25", "'26", "YoY"), 4))
)

df_row_bg <- tibble(
  row_id = seq_len(n_rows),
  y = row_y,
  is_highlight = tabel_kinerja_yoy$Is_Highlight,
  bg_fill = case_when(
    is_highlight ~ "#EFF6FF",
    row_id %% 2 == 0 ~ "#F8FAFC",
    TRUE ~ "#FFFFFF"
  )
)

p_yoy_table <- ggplot() +
  # Background baris
  geom_rect(
    data = df_row_bg,
    aes(xmin = 0.10, xmax = 11.20, ymin = y - 0.44, ymax = y + 0.44, fill = I(bg_fill))
  ) +
  # Aksen garis biru di kiri untuk baris Money Kompas.com
  geom_rect(
    data = filter(df_row_bg, is_highlight),
    aes(xmin = 0.10, xmax = 0.18, ymin = y - 0.44, ymax = y + 0.44),
    fill = "#005BAC"
  ) +
  # Garis pemisah tipis antar baris
  geom_segment(
    data = df_row_bg,
    aes(x = 0.10, xend = 11.20, y = y - 0.44, yend = y - 0.44),
    color = "#E2E8F0", linewidth = 0.45
  ) +
  # Header spanner (baris paling atas tabel)
  geom_rect(
    data = df_spanners,
    aes(xmin = xmin, xmax = xmax, ymin = n_rows + 1.02, ymax = n_rows + 1.65),
    fill = "#0F172A"
  ) +
  geom_text(
    data = df_spanners,
    aes(x = xmid, y = n_rows + 1.335, label = label),
    color = "#FFFFFF", fontface = "bold", size = 3.55
  ) +
  # Subheader ('25, '26, YoY)
  geom_rect(
    aes(xmin = 0.10, xmax = 11.20, ymin = n_rows + 0.48, ymax = n_rows + 1.02),
    fill = "#F1F5F9"
  ) +
  geom_text(
    data = df_subheaders,
    aes(x = x, y = n_rows + 0.75, label = label),
    color = "#334155", fontface = "bold", size = 3.3
  ) +
  # Pill badge khusus kolom YoY
  geom_tile(
    data = filter(df_cells, is_yoy),
    aes(x = x, y = y, width = 0.72, height = 0.52, fill = I(pill_fill)),
    color = NA
  ) +
  # Isi teks sel
  geom_text(
    data = filter(df_cells, is_media),
    aes(x = 0.28, y = y, label = text, color = I(text_color), fontface = text_face),
    hjust = 0, size = 3.8
  ) +
  geom_text(
    data = filter(df_cells, !is_media),
    aes(x = x, y = y, label = text, color = I(text_color), fontface = text_face),
    hjust = 0.5, size = 3.55
  ) +
  # Garis pemisah halus antar grup metrik
  geom_vline(
    xintercept = c(2.10, 4.40, 6.70, 9.00),
    color = "#E2E8F0", linewidth = 0.5
  ) +
  scale_x_continuous(limits = c(0.0, 11.30), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0.45, n_rows + 1.78), expand = c(0, 0)) +
  labs(
    title = "Ringkasan Kinerja Website Year-over-Year (YoY): 2025 vs 2026",
    subtitle = "Perbandingan rata-rata bulanan periode apple-to-apple (Januari – Agustus 2025 vs Januari – Agustus 2026)",
    caption = "Catatan: PV/Visit = total Views / total Visits • Warna YoY: Kuning (> -25%) | Merah (<= -25%) • Sumber: Performance Website"
  ) +
  theme_void(base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    plot.title = element_text(color = "#0F172A", size = 15.5, face = "bold", margin = margin(b = 4)),
    plot.subtitle = element_text(color = "#475569", size = 10.2, margin = margin(b = 12)),
    plot.caption = element_text(color = "#64748B", size = 8.6, hjust = 0, margin = margin(t = 9)),
    plot.margin = margin(t = 14, r = 12, b = 12, l = 12)
  )

output_table_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Tabel_Kinerja_YoY.png"
} else {
  "Tabel_Kinerja_YoY.png"
}

ggsave(
  filename = output_table_path,
  plot = p_yoy_table,
  device = ragg::agg_png,
  width = 11.4,
  height = 5.0,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

cat("\nTabel YoY berhasil disimpan ke:", output_table_path, "\n")

# ==============================================================================
# Visualisasi Diagram Batang Horizontal: Performa Pencarian Organik per Media
# ==============================================================================
# Berdasarkan sheet Note, "Click" adalah klik individu dari hasil pencarian
# Google ke situs (pencarian organik) pada sheet Top Landing Page.

summary_organik_media <- df_landing_page %>%
  group_by(Media) %>%
  summarise(
    Jumlah_URL = n(),
    Total_Clicks = sum(`Total Clicks`, na.rm = TRUE),
    Rata_Rata_Clicks = mean(`Total Clicks`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Share_Persen = (Total_Clicks / sum(Total_Clicks)) * 100,
    Media_Label = ifelse(Media == "Money Kompascom", "Money Kompas.com", Media),
    Is_Highlight = Media == "Money Kompascom",
    Bar_Fill = case_when(
      Media == "Money Kompascom" ~ "#005BAC",
      Media == "CNBC"            ~ "#94A3B8",
      Media == "Kontan"          ~ "#7CA196",
      Media == "Detikcom"        ~ "#C4A484",
      TRUE ~ "#CBD5E1"
    ),
    Bar_Label = paste0(
      number(Total_Clicks, big.mark = ".", decimal.mark = ","),
      " klik  (", number(Share_Persen, accuracy = 0.1, decimal.mark = ","), "%)"
    )
  ) %>%
  arrange(desc(Total_Clicks))

cat("\n--- Performa Pencarian Organik per Media (Top Landing Page) ---\n")
print(
  summary_organik_media %>%
    select(Media = Media_Label, Jumlah_URL, Total_Clicks, Rata_Rata_Clicks, Share_Persen),
  width = Inf
)

p_organik <- ggplot(
  summary_organik_media,
  aes(x = Total_Clicks, y = reorder(Media_Label, Total_Clicks))
) +
  geom_col(aes(fill = I(Bar_Fill)), width = 0.56) +
  geom_text(
    aes(
      x = -35000,
      label = Media_Label,
      color = I(ifelse(Is_Highlight, "#005BAC", "#1E293B"))
    ),
    hjust = 1,
    fontface = "bold",
    size = 4.1
  ) +
  geom_text(
    aes(
      label = Bar_Label,
      color = I(ifelse(Is_Highlight, "#005BAC", "#334155"))
    ),
    hjust = -0.04,
    fontface = "bold",
    size = 3.8
  ) +
  scale_x_continuous(
    limits = c(-420000, max(summary_organik_media$Total_Clicks) * 1.28),
    breaks = seq(0, 1.6e6, by = 400e3),
    labels = function(x) {
      ifelse(x == 0, "0", paste0(number(x / 1e6, accuracy = 0.1, decimal.mark = ","), " jt"))
    },
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Performa Pencarian Organik (Google Search Clicks) per Media",
    subtitle = "Total klik organik dari 900 Top Landing Page setiap media • Diurutkan dari tertinggi",
    x = "Total Klik Pencarian Organik",
    y = NULL,
    caption = "Sumber: Sheet Top Landing Page (Kompas Gramedia) | 1 Click = 1 klik dari hasil pencarian Google"
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.x = element_line(color = "#E2E8F0", linewidth = 0.45),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.y = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(color = "#475569", size = 9.8, margin = margin(t = 5)),
    axis.title.x = element_text(color = "#334155", size = 10.5, face = "bold", margin = margin(t = 8)),
    plot.title.position = "plot",
    plot.title = element_text(color = "#0F172A", size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle = element_text(color = "#475569", size = 10.6, margin = margin(b = 14)),
    plot.caption.position = "plot",
    plot.caption = element_text(color = "#64748B", size = 8.8, hjust = 0, margin = margin(t = 12)),
    plot.margin = margin(t = 16, r = 20, b = 14, l = 18)
  )

output_organik_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Performa_Pencarian_Organik.png"
} else {
  "Performa_Pencarian_Organik.png"
}

ggsave(
  filename = output_organik_path,
  plot = p_organik,
  device = ragg::agg_png,
  width = 11.5,
  height = 5.2,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

cat("\nGrafik pencarian organik berhasil disimpan ke:", output_organik_path, "\n")

# ==============================================================================
# Dekomposisi Statistik Penurunan Views Money Kompas.com (-42,4% YoY)
# Metode: Logarithmic Mean Divisia Index (LMDI)
# Identitas: Views = Users x (Visits / User) x (Views / Visit)
# ==============================================================================

df_decomp_base <- df_performance_clean %>%
  filter(Media == "Money kompascom", Month_Num <= 8) %>%
  group_by(Year) %>%
  summarise(
    Users = mean(Users, na.rm = TRUE),
    Visits = mean(Visits, na.rm = TRUE),
    Views = mean(Views, na.rm = TRUE),
    Visits_per_User = sum(Visits, na.rm = TRUE) / sum(Users, na.rm = TRUE),
    PV_per_Visit = sum(Views, na.rm = TRUE) / sum(Visits, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Year)

v25 <- df_decomp_base$Views[1]
v26 <- df_decomp_base$Views[2]
u25 <- df_decomp_base$Users[1]
u26 <- df_decomp_base$Users[2]
f25 <- df_decomp_base$Visits_per_User[1]
f26 <- df_decomp_base$Visits_per_User[2]
p25 <- df_decomp_base$PV_per_Visit[1]
p26 <- df_decomp_base$PV_per_Visit[2]

# LMDI log-mean weight agar dekomposisi 100% aditif tanpa residual
delta_v <- v26 - v25
L_weight <- (v26 - v25) / log(v26 / v25)

d_users <- L_weight * log(u26 / u25)
d_freq  <- L_weight * log(f26 / f25)
d_pv    <- L_weight * log(p26 / p25)

df_lmdi <- tibble(
  Driver = c("Users (Jangkauan)", "Visits / User (Frekuensi)", "PV / Visit (Kedalaman Baca)"),
  Driver_Short = c("Users\n(Jangkauan)", "Visits / User\n(Frekuensi)", "PV / Visit\n(Engagement)"),
  Dampak_Views = c(d_users, d_freq, d_pv),
  Poin_Persen = (Dampak_Views / v25) * 100,
  Kontribusi_Persen = (Dampak_Views / delta_v) * 100,
  Metrik_2025 = c(u25, f25, p25),
  Metrik_2026 = c(u26, f26, p26),
  YoY_Metrik_Persen = ((Metrik_2026 - Metrik_2025) / Metrik_2025) * 100
)

cat("\n--- Dekomposisi LMDI Penurunan Views Money Kompas.com (-42,4%) ---\n")
print(df_lmdi, width = Inf)

# Data Waterfall Bridge (Panel Kiri)
df_waterfall <- tibble(
  Step = factor(
    c("Jan-Agu\n2025", "Users\n(Jangkauan)", "Visits / User\n(Frekuensi)", "PV / Visit\n(Engagement)", "Jan-Agu\n2026"),
    levels = c("Jan-Agu\n2025", "Users\n(Jangkauan)", "Visits / User\n(Frekuensi)", "PV / Visit\n(Engagement)", "Jan-Agu\n2026")
  ),
  x = 1:5,
  ymin = c(0, v25 + d_users, v25 + d_users + d_freq, v26, 0) / 1e6,
  ymax = c(v25, v25, v25 + d_users, v25 + d_users + d_freq, v26) / 1e6,
  Fill_Color = c("#005BAC", "#DC2626", "#F59E0B", "#94A3B8", "#0F172A"),
  Top_Label = c(
    paste0(number(v25 / 1e6, accuracy = 0.01, decimal.mark = ","), " jt"),
    paste0(number(d_users / 1e6, accuracy = 0.01, decimal.mark = ","), " jt\n(",
           number((d_users / v25) * 100, accuracy = 0.1, decimal.mark = ","), "% pts)"),
    paste0(number(d_freq / 1e6, accuracy = 0.01, decimal.mark = ","), " jt\n(",
           number((d_freq / v25) * 100, accuracy = 0.1, decimal.mark = ","), "% pts)"),
    paste0(number(d_pv / 1e6, accuracy = 0.01, decimal.mark = ","), " jt\n(",
           number((d_pv / v25) * 100, accuracy = 0.1, decimal.mark = ","), "% pts)"),
    paste0(number(v26 / 1e6, accuracy = 0.01, decimal.mark = ","), " jt\n(-42,4% YoY)")
  ),
  Label_Y = c(v25 / 1e6 + 1.1, v25 / 1e6 + 1.4, (v25 + d_users) / 1e6 + 1.4, (v25 + d_users + d_freq) / 1e6 + 1.4, v26 / 1e6 + 1.4),
  Label_Color = c("#005BAC", "#B91C1C", "#B45309", "#475569", "#0F172A")
)

df_connectors <- tibble(
  x = c(1.32, 2.32, 3.32, 4.32),
  xend = c(1.68, 2.68, 3.68, 4.68),
  y = c(v25, v25 + d_users, v25 + d_users + d_freq, v26) / 1e6
)

p_wf <- ggplot(df_waterfall) +
  geom_segment(
    data = df_connectors,
    aes(x = x, xend = xend, y = y, yend = y),
    linetype = "dashed", color = "#94A3B8", linewidth = 0.55
  ) +
  geom_rect(
    aes(xmin = x - 0.32, xmax = x + 0.32, ymin = ymin, ymax = ymax, fill = I(Fill_Color))
  ) +
  geom_text(
    aes(x = x, y = Label_Y, label = Top_Label, color = I(Label_Color)),
    vjust = 0, fontface = "bold", size = 3.4, lineheight = 0.95
  ) +
  scale_x_continuous(
    breaks = df_waterfall$x,
    labels = as.character(df_waterfall$Step),
    expand = expansion(mult = c(0.08, 0.08))
  ) +
  scale_y_continuous(
    limits = c(0, 32),
    breaks = seq(0, 30, by = 5),
    labels = function(x) ifelse(x == 0, "0", paste0(x, " jt")),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(
    title = "Jembatan Penurunan Page Views Money Kompas.com (Waterfall LMDI)",
    subtitle = "Rata-rata bulanan Jan–Agu 2025 ke Jan–Agu 2026 (-10,66 jt views / -42,4% YoY)",
    x = NULL,
    y = "Rata-rata Views / Bulan",
    caption = "Metode: Dekomposisi LMDI pada identitas Views = Users x (Visits/User) x (PV/Visit) • Sumber: Performance Website"
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.y = element_line(color = "#E2E8F0", linewidth = 0.45),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.x = element_line(color = "#CBD5E1", linewidth = 0.6),
    axis.text.x = element_text(color = "#1E293B", face = "bold", size = 10.2, margin = margin(t = 6)),
    axis.text.y = element_text(color = "#475569", size = 9.8),
    axis.title.y = element_text(color = "#334155", face = "bold", size = 10.5, margin = margin(r = 10)),
    plot.title = element_text(color = "#0F172A", size = 15.5, face = "bold", margin = margin(b = 4)),
    plot.subtitle = element_text(color = "#475569", size = 10.5, margin = margin(b = 14)),
    plot.caption = element_text(color = "#64748B", size = 8.8, hjust = 0, margin = margin(t = 12)),
    plot.margin = margin(t = 16, r = 18, b = 14, l = 16)
  )

# Grafik 2 (File Terpisah): Kontribusi Persentase Akar Masalah (disesuaikan tinggi 5.4 in agar sejajar kartu rumus di slide)
df_share <- df_lmdi %>%
  mutate(
    Driver_TwoLine = c(
      "Users\n(Jangkauan)",
      "Visits / User\n(Frekuensi)",
      "PV / Visit\n(Kedalaman Baca)"
    ),
    Fill_Color = c("#DC2626", "#F59E0B", "#94A3B8"),
    Text_Color = c("#B91C1C", "#B45309", "#475569"),
    Metric_Note = c(
      paste0("4,90 jt → 3,19 jt user (", number(YoY_Metrik_Persen[1], accuracy = 0.1, decimal.mark = ","), "%)"),
      paste0("2,94 → 2,75 visit/user (", number(YoY_Metrik_Persen[2], accuracy = 0.1, decimal.mark = ","), "%)"),
      paste0("1,74 → 1,65 PV/visit (", number(YoY_Metrik_Persen[3], accuracy = 0.1, decimal.mark = ","), "%)")
    ),
    Share_Label = paste0(
      number(Kontribusi_Persen, accuracy = 0.1, decimal.mark = ","), "%\n",
      Metric_Note
    )
  )

p_share <- ggplot(
  df_share,
  aes(x = Kontribusi_Persen, y = reorder(Driver_TwoLine, Kontribusi_Persen))
) +
  geom_col(aes(fill = I(Fill_Color)), width = 0.54) +
  geom_text(
    aes(
      x = -2.5,
      label = Driver_TwoLine,
      color = I(c("#B91C1C", "#1E293B", "#1E293B"))
    ),
    hjust = 1, fontface = "bold", size = 4.0, lineheight = 1.05
  ) +
  geom_text(
    aes(label = Share_Label, color = I(Text_Color)),
    hjust = -0.05, fontface = "bold", size = 3.9, lineheight = 1.08
  ) +
  scale_x_continuous(
    limits = c(-34, 148),
    breaks = seq(0, 100, by = 25),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Porsi Kontribusi Akar Masalah (-10,66 jt Views/Bulan)",
    subtitle = "Jan–Agu 2025 vs Jan–Agu 2026 • Money Kompas.com",
    x = "Kontribusi terhadap Penurunan Views",
    y = NULL,
    caption = "Sumber: Performance Website (Kompas Gramedia)"
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = "#E2E8F0", linewidth = 0.8),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.x = element_line(color = "#E2E8F0", linewidth = 0.45),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.y = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(color = "#475569", size = 10.2, margin = margin(t = 5)),
    axis.title.x = element_text(color = "#334155", face = "bold", size = 10.5, margin = margin(t = 8)),
    plot.title.position = "plot",
    plot.title = element_text(color = "#0F172A", size = 15, face = "bold", margin = margin(b = 3)),
    plot.subtitle = element_text(color = "#475569", size = 10.5, margin = margin(b = 12)),
    plot.caption.position = "plot",
    plot.caption = element_text(color = "#64748B", size = 9.0, hjust = 0, margin = margin(t = 10)),
    plot.margin = margin(t = 14, r = 14, b = 12, l = 14)
  )

output_wf_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Dekomposisi_Waterfall_Views.png"
} else {
  "Dekomposisi_Waterfall_Views.png"
}

output_share_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Dekomposisi_Kontribusi_Akar_Masalah.png"
} else {
  "Dekomposisi_Kontribusi_Akar_Masalah.png"
}

ggsave(
  filename = output_wf_path,
  plot = p_wf,
  device = ragg::agg_png,
  width = 11.5,
  height = 6.2,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

ggsave(
  filename = output_share_path,
  plot = p_share,
  device = ragg::agg_png,
  width = 9.4,
  height = 5.4,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

cat("\nGrafik waterfall berhasil disimpan ke:", output_wf_path, "\n")
cat("Grafik kontribusi akar masalah berhasil disimpan ke:", output_share_path, "\n")

# ==============================================================================
# Visualisasi Rumus Dekomposisi LMDI (PNG Resolusi Tinggi untuk Canva / Slide)
# Ukuran disamakan tingginya (5.0 x 5.4 inci) agar sejajar dengan grafik kanan
# ==============================================================================

output_formula_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Rumus_Dekomposisi_LMDI.png"
} else {
  "Rumus_Dekomposisi_LMDI.png"
}

ragg::agg_png(output_formula_path, width = 5.0, height = 5.4, units = "in", res = 300, background = "#FFFFFF")
par(mar = c(0.02, 0.02, 0.02, 0.02), family = "sans")
plot.new()
plot.window(xlim = c(0, 10), ylim = c(0, 10))

# Kotak kartu rumus proporsi portrait dengan background putih
rect(0.05, 0.05, 9.95, 9.95, col = "#FFFFFF", border = "#E2E8F0", lwd = 2)
rect(0.05, 0.05, 0.25, 9.95, col = "#005BAC", border = NA)

# Identitas utama
text(0.65, 9.15, "Identitas Metrik Views", adj = 0, cex = 1.15, font = 2, col = "#005BAC")
text(
  5.1, 7.95,
  expression(plain("Views") == plain("Users") %*% frac(plain("Visits"), plain("Users")) %*% frac(plain("Views"), plain("Visits"))),
  cex = 1.38, col = "#0F172A"
)

segments(0.65, 6.80, 9.45, 6.80, col = "#CBD5E1", lwd = 1.2)

# Kontribusi logaritma tiap faktor (LMDI)
text(0.65, 6.15, "Kontribusi Faktor (LMDI)", adj = 0, cex = 1.15, font = 2, col = "#005BAC")
text(
  5.1, 4.95,
  expression(Delta * plain("Views")[i] == L * (plain("Views")[2026] * "," ~ plain("Views")[2025]) %*% ln * bgroup("(", frac(X[i * "," * 2026], X[i * "," * 2025]), ")")),
  cex = 1.16, col = "#0F172A"
)
text(
  5.1, 3.40,
  expression(plain("dengan ") ~ L * (a * "," ~ b) == frac(a - b, ln * (a / b))),
  cex = 1.20, col = "#334155"
)

segments(0.65, 2.35, 9.45, 2.35, col = "#CBD5E1", lwd = 1.2)

# Porsi kontribusi (%)
text(0.65, 1.80, "Porsi Kontribusi (%)", adj = 0, cex = 1.15, font = 2, col = "#005BAC")
text(
  5.1, 0.92,
  expression(plain("Kontribusi")[i] ~ ("%") == frac(Delta * plain("Views")[i], Delta * plain("Views")[plain("total")]) %*% 100 * "%"),
  cex = 1.25, col = "#0F172A"
)

dev.off()

cat("Gambar rumus LMDI berhasil disimpan ke:", output_formula_path, "\n")

# ==============================================================================
# Perbandingan Rata-rata (Mean) vs Median Top Landing Page per Media
# Mengukur ketimpangan distribusi & ketergantungan klik pada top artikel
# ==============================================================================

summary_mean_median <- df_landing_page %>%
  group_by(Media) %>%
  summarise(
    Jumlah_URL = n(),
    Mean = mean(`Total Clicks`, na.rm = TRUE),
    Median = median(`Total Clicks`, na.rm = TRUE),
    Selisih_Mean_Median = Mean - Median,
    Rasio_Mean_Median = Mean / Median,
    Max_Clicks = max(`Total Clicks`, na.rm = TRUE),
    Top10_Pct_URL_Share = sum(sort(`Total Clicks`, decreasing = TRUE)[1:ceiling(n() * 0.10)]) /
      sum(`Total Clicks`, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  mutate(
    Media_Label = ifelse(Media == "Money Kompascom", "Money Kompas.com", Media),
    Is_Highlight = Media == "Money Kompascom"
  ) %>%
  arrange(desc(Mean))

cat("\n--- Perbandingan Mean vs Median & Konsentrasi Top Artikel ---\n")
print(
  summary_mean_median %>%
    select(Media = Media_Label, Jumlah_URL, Mean, Median, Rasio_Mean_Median, Max_Clicks, Top10_Pct_URL_Share),
  width = Inf
)

# Faktor urutan y dari Mean tertinggi di atas ke terendah di bawah
media_order_mm <- rev(summary_mean_median$Media_Label)

df_mm_plot <- summary_mean_median %>%
  mutate(
    Media_F = factor(Media_Label, levels = media_order_mm),
    y_num = as.numeric(Media_F),
    Seg_Color = ifelse(Is_Highlight, "#005BAC", "#94A3B8"),
    Mean_Label = number(Mean, accuracy = 1, big.mark = ".", decimal.mark = ","),
    Median_Label = number(Median, accuracy = 1, big.mark = ".", decimal.mark = ","),
    Stat_Note = paste0(
      "Rasio ", number(Rasio_Mean_Median, accuracy = 0.01, decimal.mark = ","), "x  •  ",
      "Top 10%: ", number(Top10_Pct_URL_Share, accuracy = 0.1, decimal.mark = ","), "% klik"
    )
  )

# Data legenda titik (Median vs Mean)
df_mm_points <- bind_rows(
  df_mm_plot %>% transmute(Media_F, y_num, Tipe = "Median (Artikel Tipikal)", Nilai = Median, Is_Highlight),
  df_mm_plot %>% transmute(Media_F, y_num, Tipe = "Rata-rata (Mean)", Nilai = Mean, Is_Highlight)
) %>%
  mutate(
    Tipe = factor(Tipe, levels = c("Median (Artikel Tipikal)", "Rata-rata (Mean)")),
    Pt_Fill = case_when(
      Tipe == "Median (Artikel Tipikal)" ~ "#FFFFFF",
      Is_Highlight ~ "#005BAC",
      TRUE ~ "#475569"
    ),
    Pt_Color = ifelse(Is_Highlight, "#005BAC", "#475569")
  )

p_mean_median <- ggplot() +
  # Garis referensi vertikal tipis untuk membantu melihat kemiripan Mean CNBC vs Money Kompas.com
  geom_vline(
    xintercept = c(1748, 1783),
    linetype = "dotted", color = "#CBD5E1", linewidth = 0.6
  ) +
  # Garis dumbbell penghubung Median -> Mean
  geom_segment(
    data = df_mm_plot,
    aes(x = Median, xend = Mean, y = y_num, yend = y_num, color = I(Seg_Color)),
    linewidth = 3.0, alpha = 0.88
  ) +
  # Titik Median (lingkaran berongga) & Rata-rata (lingkaran penuh)
  geom_point(
    data = df_mm_points,
    aes(x = Nilai, y = y_num, shape = Tipe, fill = I(Pt_Fill), color = I(Pt_Color)),
    size = 5.0, stroke = 1.8
  ) +
  # Label angka tepat di kiri (Median) dan kanan (Mean) dengan jarak seragam
  geom_text(
    data = df_mm_plot,
    aes(x = Median - 55, y = y_num, label = Median_Label, color = I(ifelse(Is_Highlight, "#005BAC", "#334155"))),
    hjust = 1, fontface = "bold", size = 4.2
  ) +
  geom_text(
    data = df_mm_plot,
    aes(x = Mean + 55, y = y_num, label = Mean_Label, color = I(ifelse(Is_Highlight, "#005BAC", "#1E293B"))),
    hjust = 0, fontface = "bold", size = 4.2
  ) +
  # Label nama media di sisi kiri
  geom_text(
    data = df_mm_plot,
    aes(x = -60, y = y_num, label = Media_Label, color = I(ifelse(Is_Highlight, "#005BAC", "#1E293B"))),
    hjust = 1, fontface = "bold", size = 4.5
  ) +
  # Kolom ringkasan rasio & konsentrasi Top 10% artikel di sisi kanan
  geom_label(
    data = df_mm_plot,
    aes(
      x = 2080, y = y_num, label = Stat_Note,
      fill = I(ifelse(Is_Highlight, "#EFF6FF", "#F8FAFC")),
      color = I(ifelse(Is_Highlight, "#005BAC", "#334155"))
    ),
    hjust = 0, fontface = "bold", size = 3.7,
    label.size = 0.4, label.padding = unit(0.36, "lines"),
    label.r = unit(0.16, "lines")
  ) +
  scale_shape_manual(
    values = c("Median (Artikel Tipikal)" = 21, "Rata-rata (Mean)" = 16)
  ) +
  scale_x_continuous(
    limits = c(-950, 3220),
    breaks = seq(0, 2000, by = 500),
    labels = function(x) number(x, big.mark = ".", decimal.mark = ","),
    expand = expansion(mult = c(0, 0.01))
  ) +
  scale_y_continuous(
    limits = c(0.45, 4.55),
    breaks = 1:4,
    labels = NULL
  ) +
  guides(
    shape = guide_legend(
      override.aes = list(
        size = 4.5,
        fill = c("#FFFFFF", "#475569"),
        color = c("#475569", "#475569")
      )
    )
  ) +
  labs(
    x = "Klik per URL (Total Clicks)",
    y = NULL,
    shape = NULL,
    caption = "Rasio = Mean/Median (semakin besar = semakin timpang/bergantung pada artikel viral) • Top 10% = 90 dari 900 URL per media"
  ) +
  theme_minimal(base_size = 13, base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.x = element_line(color = "#E2E8F0", linewidth = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(color = "#475569", size = 10.8, margin = margin(t = 5)),
    axis.title.x = element_text(color = "#334155", face = "bold", size = 11.2, margin = margin(t = 8)),
    plot.caption.position = "plot",
    plot.caption = element_text(color = "#64748B", size = 9.4, hjust = 0, margin = margin(t = 12)),
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 11.2, face = "bold", color = "#334155"),
    legend.margin = margin(b = 6),
    plot.margin = margin(t = 8, r = 10, b = 10, l = 8)
  )

output_mm_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Perbandingan_Mean_vs_Median_Landing_Page.png"
} else {
  "Perbandingan_Mean_vs_Median_Landing_Page.png"
}

ggsave(
  filename = output_mm_path,
  plot = p_mean_median,
  device = ragg::agg_png,
  width = 9.6,
  height = 5.0,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

cat("\nGrafik Mean vs Median berhasil disimpan ke:", output_mm_path, "\n")

# ==============================================================================
# Sebaran Usia Postingan Top Landing Page: Postingan Baru vs Lama
# Catatan: Hanya CNBC dan Money Kompascom (1.800 URL) yang memiliki Tanggal di URL
# ==============================================================================

df_usia_url <- df_landing_page %>%
  filter(!is.na(Tanggal)) %>%
  mutate(
    Media_Label = ifelse(Media == "Money Kompascom", "Money Kompas.com", Media),
    Kelompok_Usia = factor(
      case_when(
        Tanggal >= as.Date("2026-06-01") ~ "Jun–Agu 2026 (Baru)",
        Tanggal >= as.Date("2026-01-01") ~ "Jan–Mei 2026",
        year(Tanggal) == 2025            ~ "2025",
        TRUE                             ~ "≤ 2024 (Lama)"
      ),
      levels = c("Jun–Agu 2026 (Baru)", "Jan–Mei 2026", "2025", "≤ 2024 (Lama)")
    )
  )

summary_usia_url <- df_usia_url %>%
  group_by(Media_Label, Kelompok_Usia) %>%
  summarise(
    Jumlah_URL = n(),
    Total_Clicks = sum(`Total Clicks`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Media_Label) %>%
  mutate(
    Persen_URL = (Jumlah_URL / sum(Jumlah_URL)) * 100,
    Persen_Clicks = (Total_Clicks / sum(Total_Clicks)) * 100
  ) %>%
  ungroup()

cat("\n--- Sebaran Usia Postingan Top Landing Page (CNBC vs Money Kompas.com) ---\n")
print(summary_usia_url, width = Inf)

# Siapkan 2 panel terpisah dalam bentuk Donut Chart agar variatif & tidak bercampur
usia_colors <- c(
  "Jun–Agu 2026 (Baru)" = "#005BAC",
  "Jan–Mei 2026"        = "#60A5FA",
  "2025"                = "#CBD5E1",
  "≤ 2024 (Lama)"       = "#D97706"
)

buat_panel_donut <- function(dimensi_col, panel_title) {
  df_d <- summary_usia_url %>%
    mutate(
      Nilai_Persen = .data[[dimensi_col]],
      Media_F = factor(Media_Label, levels = c("CNBC", "Money Kompas.com"))
    ) %>%
    group_by(Media_Label) %>%
    arrange(Kelompok_Usia) %>%
    mutate(
      ymax = cumsum(Nilai_Persen),
      ymin = lag(ymax, default = 0),
      ymid = (ymin + ymax) / 2,
      Total_Sum = ifelse(dimensi_col == "Persen_URL", sum(Jumlah_URL), sum(Total_Clicks)),
      Media_Center = ifelse(Media_Label == "Money Kompas.com", "Money\nKompas.com", Media_Label),
      Center_Text = ifelse(
        dimensi_col == "Persen_URL",
        paste0(Media_Center, "\n(", number(Total_Sum, big.mark = ".", decimal.mark = ","), " URL)"),
        paste0(Media_Center, "\n(", number(Total_Sum / 1e6, accuracy = 0.01, decimal.mark = ","), " jt klik)")
      ),
      Label_Text = paste0(number(Nilai_Persen, accuracy = 0.1, decimal.mark = ","), "%"),
      Is_Small = Nilai_Persen < 7,
      Label_X = ifelse(Is_Small, 4.78, 3.35),
      Text_Col = case_when(
        Is_Small ~ "#334155",
        Kelompok_Usia %in% c("Jun–Agu 2026 (Baru)", "≤ 2024 (Lama)") ~ "#FFFFFF",
        TRUE ~ "#0F172A"
      )
    ) %>%
    ungroup()

  df_center <- df_d %>%
    distinct(Media_F, Media_Label, Center_Text)

  ggplot(df_d) +
    geom_rect(
      aes(xmin = 2.35, xmax = 4.35, ymin = ymin, ymax = ymax, fill = Kelompok_Usia),
      color = "#FFFFFF", linewidth = 0.9
    ) +
    geom_text(
      data = df_center,
      aes(x = 0.0, y = 0.0, label = Center_Text, color = I(ifelse(Media_Label == "Money Kompas.com", "#005BAC", "#1E293B"))),
      fontface = "bold", size = 3.3, lineheight = 1.08
    ) +
    geom_text(
      aes(x = Label_X, y = ymid, label = Label_Text, color = I(Text_Col)),
      fontface = "bold", size = 3.25
    ) +
    coord_polar(theta = "y", start = 0, direction = 1) +
    xlim(c(0.0, 5.10)) +
    facet_wrap(~Media_F, nrow = 1) +
    scale_fill_manual(values = usia_colors) +
    labs(title = panel_title, fill = "Periode Terbit URL:") +
    theme_void(base_family = "sans") +
    theme(
      plot.background = element_rect(fill = "#FFFFFF", color = "#CBD5E1", linewidth = 0.8),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      strip.text = element_blank(),
      panel.spacing = unit(1.4, "lines"),
      plot.title = element_text(color = "#0F172A", size = 12.2, face = "bold", hjust = 0.5, margin = margin(t = 10, b = 4)),
      legend.position = "top",
      legend.title = element_text(size = 9.0, face = "bold", color = "#334155"),
      legend.text = element_text(size = 8.8, face = "bold", color = "#334155"),
      legend.key.size = unit(0.38, "cm"),
      legend.margin = margin(t = 2, b = 4),
      plot.margin = margin(t = 6, r = 14, b = 6, l = 14)
    )
}

p_donut_url <- buat_panel_donut("Persen_URL", "Persentase Jumlah URL Berdasarkan Usia Postingan")
p_donut_clicks <- buat_panel_donut("Persen_Clicks", "Persentase Total Klik Berdasarkan Usia Postingan")

title_usia_grob <- textGrob(
  "Sebaran Usia Postingan Top Landing Page: Baru vs Lama",
  x = 0.04, hjust = 0,
  gp = gpar(fontsize = 15, fontface = "bold", col = "#0F172A")
)
subtitle_usia_grob <- textGrob(
  "Mayoritas berasal dari postingan baru (2026), namun porsi artikel lama Money Kompas.com lebih besar",
  x = 0.04, hjust = 0,
  gp = gpar(fontsize = 9.6, col = "#475569")
)
caption_usia_grob <- textGrob(
  "Cakupan: 1.800 URL CNBC & Money Kompas.com (URL Detikcom & Kontan tanpa tanggal) • Data ≤ 2024: 2009–2024",
  x = 0.04, hjust = 0,
  gp = gpar(fontsize = 8.2, col = "#64748B")
)

combined_usia <- arrangeGrob(
  title_usia_grob,
  subtitle_usia_grob,
  p_donut_url,
  nullGrob(),
  p_donut_clicks,
  caption_usia_grob,
  ncol = 1,
  heights = c(0.075, 0.05, 1.0, 0.13, 1.0, 0.05)
)

output_usia_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Sebaran_Usia_Top_URL.png"
} else {
  "Sebaran_Usia_Top_URL.png"
}

ragg::agg_png(output_usia_path, width = 7.8, height = 8.0, units = "in", res = 300, background = "#FFFFFF")
grid.newpage()
grid.draw(combined_usia)
dev.off()

cat("\nGrafik sebaran usia URL (donut 2 panel) berhasil disimpan ke:", output_usia_path, "\n")

# ==============================================================================
# Peta Topik (Heatmap): Proporsi Klik Organik per Kategori & Media
# ==============================================================================

df_topic_map <- df_landing_page %>%
  mutate(Media_Label = ifelse(Media == "Money Kompascom", "Money Kompas.com", Media)) %>%
  group_by(Media_Label, Kategori) %>%
  summarise(
    Jumlah_URL = n(),
    Total_Clicks = sum(`Total Clicks`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Pastikan seluruh kombinasi Media x Kategori ada (nilai 0 jika tidak ada artikel)
  complete(Media_Label, Kategori, fill = list(Jumlah_URL = 0, Total_Clicks = 0)) %>%
  group_by(Media_Label) %>%
  mutate(Porsi_Clicks = (Total_Clicks / sum(Total_Clicks)) * 100) %>%
  ungroup()

# Urutan kategori: total klik tertinggi ke terendah, dengan "Lainnya" di paling bawah
kat_order <- df_topic_map %>%
  group_by(Kategori) %>%
  summarise(All_Clicks = sum(Total_Clicks), .groups = "drop") %>%
  mutate(Is_Lainnya = Kategori == "Lainnya") %>%
  arrange(Is_Lainnya, desc(All_Clicks)) %>%
  pull(Kategori)

df_topic_map <- df_topic_map %>%
  mutate(
    Kategori_F = factor(Kategori, levels = rev(kat_order)),
    Media_F = factor(Media_Label, levels = c("Money Kompas.com", "CNBC", "Kontan", "Detikcom")),
    Clicks_Fmt = case_when(
      Total_Clicks == 0 ~ "0",
      Total_Clicks >= 1000 ~ paste0(number(Total_Clicks / 1000, accuracy = 1, big.mark = ".", decimal.mark = ","), " rb"),
      TRUE ~ as.character(Total_Clicks)
    ),
    Cell_Label = ifelse(
      Total_Clicks == 0,
      "0%",
      paste0(number(Porsi_Clicks, accuracy = 0.1, decimal.mark = ","), "%  (", Clicks_Fmt, ")")
    ),
    Text_Col = ifelse(Porsi_Clicks >= 13.5, "#FFFFFF", "#0F172A"),
    Text_Face = ifelse(Porsi_Clicks >= 10, "bold", "plain")
  )

p_topic_map <- ggplot(df_topic_map, aes(x = Media_F, y = Kategori_F, fill = Porsi_Clicks)) +
  geom_tile(color = "#FFFFFF", linewidth = 1.1) +
  # Garis bingkai tipis biru untuk menegaskan kolom Money Kompas.com
  geom_tile(
    data = filter(df_topic_map, Media_Label == "Money Kompas.com"),
    aes(x = Media_F, y = Kategori_F),
    fill = NA, color = "#005BAC", linewidth = 0.55, alpha = 0.35
  ) +
  geom_text(
    aes(label = Cell_Label, color = I(Text_Col), fontface = Text_Face),
    size = 3.45
  ) +
  scale_x_discrete(position = "top") +
  scale_fill_gradientn(
    colours = c("#F8FAFC", "#DBEAFE", "#93C5FD", "#2563EB", "#004687"),
    values = rescale(c(0, 4, 10, 18, 28)),
    limits = c(0, 28),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Peta Topik Pencarian Organik: Komposisi Klik per Media",
    subtitle = "Persentase & volume klik dari 900 Top Landing Page setiap media • Semakin gelap warna biru, semakin dominan topik tersebut",
    x = NULL,
    y = NULL,
    fill = "Porsi Klik di Media:",
    caption = "Sumber: Sheet Top Landing Page (Kompas Gramedia) | Angka dalam kurung menunjukkan total klik organik (rb = ribu)"
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.background = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid = element_blank(),
    axis.text.x.top = element_text(
      color = "#0F172A", face = "bold", size = 11.2, margin = margin(b = 8)
    ),
    axis.text.y = element_text(
      color = "#1E293B", face = "bold", size = 10.2, margin = margin(r = 8)
    ),
    plot.title.position = "plot",
    plot.title = element_text(color = "#0F172A", size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle = element_text(color = "#475569", size = 10.0, margin = margin(b = 12)),
    plot.caption.position = "plot",
    plot.caption = element_text(color = "#64748B", size = 8.6, hjust = 0, margin = margin(t = 12)),
    legend.position = "bottom",
    legend.title = element_text(size = 9.5, face = "bold", color = "#334155"),
    legend.text = element_text(size = 9.0, color = "#475569"),
    legend.key.width = unit(1.6, "cm"),
    legend.key.height = unit(0.35, "cm"),
    legend.margin = margin(t = 6),
    plot.margin = margin(t = 16, r = 18, b = 14, l = 16)
  )

output_topic_path <- if (dir.exists("D:/1kerja/Kompas Gramedia")) {
  "D:/1kerja/Kompas Gramedia/Peta_Topik_Media.png"
} else {
  "Peta_Topik_Media.png"
}

ggsave(
  filename = output_topic_path,
  plot = p_topic_map,
  device = ragg::agg_png,
  width = 11.2,
  height = 8.4,
  units = "in",
  dpi = 300,
  bg = "#FFFFFF"
)

cat("\nPeta topik (heatmap) berhasil disimpan ke:", output_topic_path, "\n")
