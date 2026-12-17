## =========================================================================
## 14_dogrulama_ornek.R  --  ETIKET DOGRULAMA: ADIM 1 (ORNEK CEKME)
## Girdi : M_etiketli.RData (03_etiketleme_v2.R ciktisi)
## Cikti : dogrulama_kodlama_formu.csv   -> SENIN kodlayacagin form (otomatik etiket YOK)
##         dogrulama_anahtar.csv         -> otomatik etiketler. KODLAMA BITENE KADAR ACMA.
## Tasarim: 200 kayit, BASIT RASTGELE (tabakasiz) -> agirliklandirma gerekmez.
## Eski dogrulama orneginde kullandigin kayitlar varsa onceki_kodlanan.csv
## (tek sutun: baslik) olarak klasore koy; yeni ornek bunlari disarida birakir.
## =========================================================================
suppressPackageStartupMessages(library(readr))
load("M_etiketli.RData"); M <- M_etiketli
f <- function(x) ifelse(is.na(x), "", gsub("\\s+", " ", as.character(x)))
M$.id <- seq_len(nrow(M))

havuz <- M$.id
if (file.exists("onceki_kodlanan.csv")) {
  eski <- read_csv("onceki_kodlanan.csv", show_col_types = FALSE)
  eski_b <- tolower(trimws(eski[[1]]))
  havuz <- M$.id[!(tolower(trimws(M$TI)) %in% eski_b)]
  cat("Eski ornekten disarida birakilan:", nrow(M) - length(havuz), "kayit\n")
}
set.seed(20261211)                      # tohumu DEGISTIRME, makalede yaz
secilen <- sort(sample(havuz, 200))
S <- M[match(secilen, M$.id), ]

# 1) Kodlama formu: otomatik etiket YOK, sira rastgele
form <- data.frame(
  kayit_no   = S$.id, yil = S$PY, baslik = f(S$TI),
  yazar_anahtar_kelimeleri = f(S$DE), ozet = f(S$AB),
  indeks_terimleri = f(S$ID),
  ML = "", Ensemble = "", Deep_learning = "", belirsiz_not = "",
  stringsAsFactors = FALSE)
form <- form[sample(nrow(form)), ]      # karisik sira
write_csv(form, "dogrulama_kodlama_formu.csv")

# 2) Anahtar (otomatik etiketler)
anahtar <- data.frame(kayit_no = S$.id,
  oto_ML = as.integer(S$ML), oto_Ensemble = as.integer(S[["Ensemble"]]),
  oto_Deep_learning = as.integer(S[["Deep learning"]]))
write_csv(anahtar, "dogrulama_anahtar.csv")

cat("\nOrnek 200 kayit. Otomatik ML etiketli:", sum(anahtar$oto_ML),
    "| etiketsiz:", sum(anahtar$oto_ML == 0), "\n")
cat("Ensemble:", sum(anahtar$oto_Ensemble), "| Deep learning:", sum(anahtar$oto_Deep_learning), "\n")
cat("\nSIRADAKI: dogrulama_kodlama_formu.csv'yi kodla (ML/Ensemble/Deep_learning sutunlarina 1 veya 0).\n")
