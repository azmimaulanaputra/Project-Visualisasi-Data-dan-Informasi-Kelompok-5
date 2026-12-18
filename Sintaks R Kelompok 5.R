# 1. MEMANGGIL LIBRARY
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(scales)

# 2. IMPORT DATA
dataset <- read_excel(
  "C:/Users/Hype G12/Downloads/Dataset Kelompok 5.xlsx",
  skip = 1,
  col_names = c(
    "provinsi",
    "tpt_feb",
    "tpt_agu",
    "upah_feb",
    "upah_agu"
  )
)
dataset <- dataset %>%
  mutate(across(c(tpt_feb, tpt_agu), as.numeric))

# 3. VALIDASI DATA
# 3.1 Memeriksa struktur dan tipe data
str(dataset)
sapply(dataset, class)

# 3.2 Memeriksa missing values
colSums(is.na(dataset))

# Menghitung persentase missing values
colMeans(is.na(dataset)) * 100

# Menampilkan baris yang memiliki missing values
dataset[!complete.cases(dataset), ]

# 3.3 Memeriksa data duplikat
sum(duplicated(dataset))

# Menampilkan baris yang terduplikasi
dataset[duplicated(dataset), ]

# 3.4 Memeriksa nama provinsi
sum(is.na(dataset$provinsi))
sum(trimws(dataset$provinsi) == "", na.rm = TRUE)

# Memeriksa nama provinsi yang berulang
dataset$provinsi[
  duplicated(dataset$provinsi)
]

# 3.5 Memeriksa rentang nilai TPT
summary(dataset$tpt_feb)
summary(dataset$tpt_agu)

# Menampilkan nilai TPT di luar rentang 0-100
dataset %>%
  filter(
    (!is.na(tpt_feb) &
       (tpt_feb < 0 | tpt_feb > 100)) |
      (!is.na(tpt_agu) &
         (tpt_agu < 0 | tpt_agu > 100))
  )

# 3.6 Memeriksa nilai upah
summary(dataset$upah_feb)
summary(dataset$upah_agu)

# Menampilkan nilai upah nol atau negatif
dataset %>%
  filter(
    (!is.na(upah_feb) & upah_feb <= 0) |
      (!is.na(upah_agu) & upah_agu <= 0)
  )

# 3.7 Memeriksa jumlah pengamatan
dim(dataset)

# Memeriksa jumlah data nasional dan provinsi
sum(dataset$provinsi == "INDONESIA", na.rm = TRUE)
sum(dataset$provinsi != "INDONESIA", na.rm = TRUE)

# 4. PEMBERSIHAN DAN TRANSFORMASI DATA
# 4.1 Menghapus data duplikat
data <- dataset %>%
  distinct()

# 4.2 Menghapus spasi berlebih pada nama provinsi
data$provinsi <- str_trim(data$provinsi)

# 4.3 Mengubah variabel menjadi numerik
data <- data %>%
  mutate(
    tpt_feb = as.numeric(tpt_feb),
    tpt_agu = as.numeric(tpt_agu),
    upah_feb = as.numeric(upah_feb),
    upah_agu = as.numeric(upah_agu)
  )

# 4.4 Mengubah satuan upah menjadi juta rupiah
data <- data %>%
  mutate(
    upah_feb_jt = upah_feb / 1e6,
    upah_agu_jt = upah_agu / 1e6
  )

# Memeriksa hasil pembersihan
str(data)
summary(data)

# 5. PEMISAHAN DATA NASIONAL DAN PROVINSI
# 5.1 Memisahkan data nasional
nasional <- data %>%
  filter(provinsi == "INDONESIA")

# 5.2 Memisahkan data 38 provinsi
prov <- data %>%
  filter(provinsi != "INDONESIA")

# Memeriksa jumlah data
nrow(nasional)
nrow(prov)

# 6. PENGELOMPOKAN WILAYAH
prov <- prov %>%
  mutate(
    wilayah = case_when(
      row_number() <= 10 ~ "Sumatera",
      row_number() <= 16 ~ "Jawa",
      row_number() <= 19 ~ "Bali & Nusa Tenggara",
      row_number() <= 24 ~ "Kalimantan",
      row_number() <= 30 ~ "Sulawesi",
      TRUE ~ "Maluku & Papua"
    )
  )

# Menyeragamkan penulisan nama wilayah
prov$wilayah <- str_to_title(prov$wilayah)

# Memeriksa hasil pengelompokan
prov %>%
  select(provinsi, wilayah)

# 7. MENYIMPAN DATA HASIL PENGOLAHAN
write.csv(
  prov,
  "data_bersih_provinsi.csv",
  row.names = FALSE
)


# 8. ANALISIS STATISTIK DESKRIPTIF
# Ringkasan statistik seluruh variabel
summary(
  prov[, c(
    "tpt_feb",
    "tpt_agu",
    "upah_feb_jt",
    "upah_agu_jt"
  )]
)

# 9. ANALISIS EKSPLORASI DATA (EDA)
# 9.1 Rata-rata TPT dan upah berdasarkan wilayah
rata_wilayah <- prov %>%
  group_by(wilayah) %>%
  summarise(
    rata_tpt = mean(tpt_agu, na.rm = TRUE),
    rata_upah = mean(upah_agu_jt, na.rm = TRUE)
  )

rata_wilayah

# 9.2 Lima provinsi dengan TPT tertinggi
tpt_tertinggi <- prov %>%
  arrange(desc(tpt_agu)) %>%
  select(provinsi, tpt_agu) %>%
  head(5)
tpt_tertinggi

# 9.3 Lima provinsi dengan TPT terendah
tpt_terendah <- prov %>%
  arrange(tpt_agu) %>%
  select(provinsi, tpt_agu) %>%
  head(5)
tpt_terendah

# 9.4 Lima provinsi dengan upah tertinggi
upah_tertinggi <- prov %>%
  arrange(desc(upah_agu_jt)) %>%
  select(provinsi, upah_agu_jt) %>%
  head(5)
upah_tertinggi

# 9.5 Lima provinsi dengan upah terendah
upah_terendah <- prov %>%
  arrange(upah_agu_jt) %>%
  select(provinsi, upah_agu_jt) %>%
  head(5)
upah_terendah

# 10. UJI NORMALITAS SHAPIRO-WILK
# Uji normalitas TPT Agustus 2024
shapiro.test(prov$tpt_agu)

# Uji normalitas rata-rata upah Agustus 2024
shapiro.test(prov$upah_agu_jt)

# 11. UJI KORELASI SPEARMAN
cor.test(
  prov$upah_agu_jt,
  prov$tpt_agu,
  method = "spearman",
  exact = FALSE
)

# 12. VISUALISASI DATA
# 12.1 Scatter Plot: Hubungan Upah dan TPT Agustus 2024
scatter_plot <- ggplot(
  prov,
  aes(
    x = upah_agu_jt,
    y = tpt_agu
  )
) +
  # Menampilkan titik setiap provinsi
  geom_point(
    color = "steelblue",
    size = 3.5,
    alpha = 0.85
  ) +
  # Menambahkan garis tren linear
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "red",
    fill = "pink",
    linewidth = 1
  ) +
  # Memberikan judul dan keterangan grafik
  labs(
    title = "Hubungan Tingkat Pengangguran Terbuka dan Upah",
    subtitle = "Perbandingan Antarprovinsi di Indonesia Tahun 2024",
    x = "Rata-Rata Upah Bersih",
    y = "Tingkat Pengangguran Terbuka (%)",
    caption = paste(
      "Sumber: Dataset Kelompok 5.",
      "Setiap titik merepresentasikan satu provinsi.",
      "Garis merah menunjukkan tren linear."
    )
  ) +
  # Mengatur tampilan sumbu X
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 6)
  ) +
  # Mengatur tampilan sumbu Y
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    breaks = scales::breaks_pretty(n = 6)
  ) +
  # Mengatur tema grafik
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      hjust = 0.5
    ),
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 11
    ),
    axis.title = element_text(
      face = "bold"
    ),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(
      size = 8,
      hjust = 0
    )
  )
print(scatter_plot)

# Menyimpan grafik scatter plot
ggsave(
  filename = "Scatter_Plot_TPT_Upah_2024.png",
  plot = scatter_plot,
  width = 12,
  height = 8,
  dpi = 300
)

# 12.2 Boxplot: Perbandingan Upah Februari dan Agustus 2024
data_boxplot <- prov %>%
  select(provinsi, upah_feb_jt, upah_agu_jt) %>%
  pivot_longer(
    cols = c(upah_feb_jt, upah_agu_jt),
    names_to = "periode",
    values_to = "Upah"
  ) %>%
  mutate(
    periode = factor(
      periode,
      levels = c("upah_feb_jt", "upah_agu_jt"),
      labels = c("Februari 2024", "Agustus 2024")
    )
  )
data_boxplot

data_boxplot %>%
  group_by(periode) %>%
  summarise(
    Q1 = quantile(Upah, 0.25, na.rm = TRUE),
    Median = quantile(Upah, 0.50, na.rm = TRUE),
    Q3 = quantile(Upah, 0.75, na.rm = TRUE),
    IQR = IQR(Upah, na.rm = TRUE),
    Batas_Bawah = Q1 - 1.5 * IQR,
    Batas_Atas = Q3 + 1.5 * IQR
  )

data_boxplot %>%
  group_by(periode) %>%
  mutate(
    Q1 = quantile(Upah, 0.25, na.rm = TRUE),
    Q3 = quantile(Upah, 0.75, na.rm = TRUE),
    IQR = Q3 - Q1,
    Batas_Atas = Q3 + 1.5 * IQR
  ) %>%
  filter(Upah > Batas_Atas) %>%
  select(provinsi, periode, Upah)

boxplot_upah <- ggplot(data_boxplot, aes(x = periode, y = Upah, fill = periode)) +
  geom_boxplot(width = 0.5, alpha = 0.8) +
  scale_fill_manual(
    values = c(
      "Februari 2024" = "steelblue",
      "Agustus 2024" = "pink"
    )
  ) +
  labs(
    title = "Perbandingan Distribusi Upah Februari dan Agustus 2024",
    subtitle = "Pada 38 Provinsi di Indonesia",
    x = "Periode",
    y = "Rata-Rata Upah (Juta Rupiah)",
    fill = "Periode",
    caption = "Sumber: Dataset Kelompok 5, diolah"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    legend.position = "bottom"
  )

print(boxplot_upah)

# MENYIMPAN GRAFIK
ggsave(
  filename = "Boxplot_Upah_Februari_Agustus_2024.png",
  plot = boxplot_upah,
  width = 10,
  height = 7,
  dpi = 300
)

# MENAMPILKAN INFORMASI HASIL
cat("Jumlah provinsi yang divisualisasikan:", nrow(prov), "\n")
cat("Grafik tersimpan di:", file.path(getwd(), "Boxplot_Upah_Februari_Agustus_2024.png"), "\n")

# 12.3 Dumbbell Plot: Perbandingan TPT Februari dan Agustus 2024
data_dumbbell <- prov %>%
  mutate(
    selisih   = tpt_agu - tpt_feb,
    Perubahan = ifelse(selisih > 0, "Naik", "Turun / Tetap"),
    provinsi  = reorder(provinsi, tpt_agu)
  )

dumbbell_long <- data_dumbbell %>%
  select(provinsi, tpt_feb, tpt_agu) %>%
  pivot_longer(
    cols = c(tpt_feb, tpt_agu),
    names_to = "Periode",
    values_to = "TPT"
  ) %>%
  mutate(
    Periode = recode(
      Periode,
      tpt_feb = "Februari",
      tpt_agu = "Agustus"
    )
  )

dumbbell_tpt <- ggplot() +
  geom_segment(
    data = data_dumbbell,
    aes(x = tpt_feb, xend = tpt_agu, y = provinsi, yend = provinsi, color = Perubahan),
    linewidth = 1.2, alpha = 0.7
  ) +
  geom_point(
    data = dumbbell_long,
    aes(x = TPT, y = provinsi, shape = Periode),
    size = 3, fill = "white", stroke = 1
  ) +
  geom_vline(
    xintercept = nasional$tpt_agu,
    linetype = "dashed", color = "grey30"
  ) +
  annotate(
    "text",
    x = nasional$tpt_agu + 0.08, y = 2,
    label = paste0("Nasional Agustus: ", nasional$tpt_agu, "%"),
    hjust = 0, size = 3.3, color = "grey30"
  ) +
  scale_color_manual(
    values = c("Naik" = "#D62728", "Turun / Tetap" = "#2CA02C")
  ) +
  scale_shape_manual(values = c("Februari" = 1, "Agustus" = 16)) +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "Perubahan Tingkat Pengangguran Terbuka (TPT) per Provinsi, 2024",
    subtitle = "Perbandingan Februari (lingkaran kosong) dan Agustus (lingkaran penuh)",
    x = "TPT (%)", y = NULL,
    color = "Arah perubahan", shape = "Periode",
    caption = "Sumber: Dataset Kelompok 5 (BPS), diolah"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 7),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

print(dumbbell_tpt)
ggsave("Dumbbell_TPT_Februari_Agustus_2024.png", dumbbell_tpt, width = 9, height = 10, dpi = 300)

# Menampilkan perubahan TPT Bangka Belitung
data_dumbbell %>%
  filter(provinsi == "KEP. BANGKA BELITUNG") %>% 
  select(provinsi, tpt_feb, tpt_agu, selisih)