# =============================================================================
#  01 — KORPUS KURULUMU  (v4)
#
#  v3'ten farkı: K4 (kapsam taraması) ÜÇ PARÇALI ve tek ad altında toplandı.
#    K4a  sözlüksel kural (otomatik)                     -> bu betikte
#    K4b  K4a'nın elediği kayıtların elle gözden geçirilmesi (yanlış eleme geri alınır)
#    K4c  K4a'dan geçen kayıtların elle kapsam denetimi:
#           (i)  atıf sayısına göre ilk TOP_N kayıt  -> OUT olanlar çıkarılır
#           (ii) başlığında alan terimi olmayan "kuyruk"tan rastgele örneklem
#                -> yalnızca ORAN raporlanır, kayıt çıkarılmaz (sınırlılık)
#  K4b ve K4c kararları 02_manuel_tarama_uygula_v3.R'de uygulanır.
#
#  v3'e göre KORUNAN: 1 -> 6 arası adımlar (dönüştürme, yıl filtresi, K3a, K3b,
#  örtüşme testleri, K1) birebir aynıdır; sayılar değişmez.
#
#  K4c ÖLÇÜTÜ (iki kişi aynı ölçütle okur):
#    IN  = kredi/banka kartı dolandırıcılığı makalenin ASIL sorunu ya da ASIL
#          ampirik vakasıdır (yöntem, sistem, veri kümesi çalışması, bu konuda derleme).
#    OUT = kart dolandırıcılığı yalnızca örnek/motivasyon olarak anılıyor
#          (genel aykırı değer, dengesiz veri, veri madenciliği vb.) YA DA
#          makale tespit değil önleme/güvenlik/başka suç türü.
#    Karar yalnızca IN veya OUT olabilir; sınır vakada kart verisiyle deney
#    yapılıyorsa IN, yalnızca anılıyorsa OUT.
#
#  ÇALIŞTIRMA: source("01_korpus_kurulum_v4.R")   <- satır satır değil!
#  SONRA     : TARA dosyalarını doldur -> source("02_manuel_tarama_uygula_v3.R")
#  NOT       : Dolu bir TARA dosyası varsa bu betik ONU EZMEZ (karar kaybı olmasın).
# =============================================================================

pkgs <- c("bibliometrix", "dplyr", "readr")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
invisible(lapply(pkgs, library, character.only = TRUE))
dir.create("outputs", showWarnings = FALSE)

# ---- DOSYA YOLLARI VE PARAMETRELER: yalnızca burayı düzenle -----------------
DIR        <- "Downloads"
SCOPUS_CSV <- file.path(DIR, "scopus2807.csv")
WOS_TXT    <- file.path(DIR, c("wos1384a.txt", "wos1384b.txt", "wos1384c.txt"))
TOP_N      <- 150    # K4c(i): atıfa göre taranacak kayıt sayısı
KUYRUK_N   <- 100    # K4c(ii): kuyruktan örneklem büyüklüğü
SEED       <- 2026
# Başlıkta bunlardan biri varsa kayıt "alan terimi taşıyan çekirdek"tir;
# hiçbiri yoksa kayıt "kuyruk"tadır (alan terimi yalnızca özet/anahtar kelimede).
ALAN_TERIM <- "fraud|card|credit|debit|payment|transaction|scam|money|insurance"
# ----------------------------------------------------------------------------
stopifnot(file.exists(SCOPUS_CSV), all(file.exists(WOS_TXT)))

norm_doi <- function(x) {
  s <- tolower(trimws(ifelse(is.na(x), "", as.character(x))))
  s <- sub("^https?://(dx\\.)?doi\\.org/", "", s)
  ifelse(startsWith(s, "10."), s, NA_character_)
}
norm_ti <- function(x) {
  s <- gsub("[^a-z0-9]", "", tolower(ifelse(is.na(x), "", as.character(x))))
  ifelse(nchar(s) > 15, s, NA_character_)
}
# Kayıt anahtarı: DOI varsa DOI; yoksa normalize başlık + yıl. Yalnızca ASCII
# olduğu için CSV'yi Excel'de açıp kaydetmek anahtarı bozmaz. (02 ile AYNI tanım.)
anahtar_uret <- function(d) {
  doi <- norm_doi(d$DI)
  ti  <- gsub("[^a-z0-9]", "", tolower(ifelse(is.na(d$TI), "", as.character(d$TI))))
  ifelse(!is.na(doi), doi, paste0(ti, "_", d$PY))
}
blob <- function(d) {
  f <- function(x) ifelse(is.na(x), "", as.character(x))
  tolower(paste(f(d$TI), f(d$AB)))
}
kisalt <- function(x, n = 600) substr(gsub("\\s+", " ", ifelse(is.na(x), "", x)), 1, n)
# Özetten, kart/dolandırıcılık geçen ilk cümle (okumayı hızlandırır; karar değildir)
kart_cumlesi <- function(ab) {
  vapply(ifelse(is.na(ab), "", as.character(ab)), function(a) {
    s <- unlist(strsplit(a, "(?<=[.!?])\\s+", perl = TRUE))
    h <- s[grepl("fraud|card", s, ignore.case = TRUE)]
    if (length(h)) substr(h[1], 1, 400) else ""
  }, character(1), USE.NAMES = FALSE)
}
# İsteğe bağlı: K4c_oneri.csv (sütunlar: baslik, oneri) varsa 'oneri' sütununu
# başlık eşleşmesiyle doldurur. Yalnızca okuma yardımıdır; 'karar' sütununa dokunmaz.
oneri_doldur <- function(df) {
  if (!file.exists("K4c_oneri.csv")) return(df)
  on <- readr::read_csv("K4c_oneri.csv", show_col_types = FALSE)
  nb <- function(x) gsub("[^a-z0-9]", "", tolower(ifelse(is.na(x), "", as.character(x))))
  mp <- on$oneri[match(nb(df$baslik), nb(on$baslik))]
  df$oneri <- ifelse(is.na(mp), "", mp)
  cat("  oneri sütunu dolduruldu:", sum(df$oneri != ""), "/", nrow(df), "\n")
  df
}
# Dolu bir TARA dosyasını ezme; boşsa ya da yoksa yaz
yaz_tara <- function(df, yol) {
  if (file.exists(yol)) {
    old <- readr::read_csv(yol, show_col_types = FALSE)
    if ("karar" %in% names(old) && any(!is.na(old$karar) & nzchar(trimws(old$karar)))) {
      cat("  >> ", yol, "zaten dolu karar içeriyor — EZİLMEDİ (mevcut dosya korunur).\n")
      return(invisible(FALSE))
    }
  }
  readr::write_csv(df, yol)
  cat("  >> yazıldı:", yol, "(", nrow(df), "kayıt )\n")
  invisible(TRUE)
}

## 1. Dönüştürme -------------------------------------------------------------
cat("\n--- 1. DÖNÜŞTÜRME ---\n")
S <- convert2df(SCOPUS_CSV, dbsource = "scopus", format = "csv")
W_parts <- lapply(WOS_TXT, function(f) convert2df(f, dbsource = "wos", format = "plaintext"))
W <- Reduce(function(a, b) mergeDbSources(a, b, remove.duplicated = TRUE), W_parts)
nS_raw <- nrow(S); nW_raw <- nrow(W)
S$DB_SRC <- "Scopus"; W$DB_SRC <- "WoS"
cat("Scopus:", nS_raw, "| WoS:", nW_raw, "| Ham toplam:", nS_raw + nW_raw, "\n")

## 2. Yıl filtresi -----------------------------------------------------------
cat("\n--- 2. YIL FİLTRESİ (1993-2025) ---\n")
S$PY <- as.numeric(S$PY); W$PY <- as.numeric(W$PY)
n_yil <- sum(S$PY > 2025, na.rm = TRUE) + sum(W$PY > 2025, na.rm = TRUE)
S <- S[!is.na(S$PY) & S$PY >= 1993 & S$PY <= 2025, ]
W <- W[!is.na(W$PY) & W$PY >= 1993 & W$PY <= 2025, ]
cat("Çıkarılan >2025:", n_yil, "| Kalan:", nrow(S) + nrow(W), "\n")

## 3. K3a — VERİTABANI İÇİ KOPYA ---------------------------------------------
#  Kural: aynı DOI = kopya. DOI'siz kayıtlarda aynı başlık + aynı yıl = kopya.
#  Aynı başlık fakat FARKLI DOI olanlar KORUNUR (konferans literatüründe benzer
#  başlıklı ayrı bildiriler yaygındır).
cat("\n--- 3. K3a: VERİTABANI İÇİ KOPYA ---\n")
ic_kopya_temizle <- function(d, etiket) {
  d$.doi <- norm_doi(d$DI); d$.ti <- norm_ti(d$TI)
  dup_a <- !is.na(d$.doi) & duplicated(d$.doi)
  key   <- ifelse(is.na(d$.doi) & !is.na(d$.ti), paste(d$.ti, d$PY), NA_character_)
  dup_b <- !is.na(key) & duplicated(key)
  dup   <- dup_a | dup_b
  cat(sprintf("  %s — aynı DOI: %d | DOI'siz aynı başlık+yıl: %d | silinen: %d\n",
              etiket, sum(dup_a), sum(dup_b), sum(dup)))
  list(kalan = d[!dup, ], silinen = d[dup, ])
}
rS <- ic_kopya_temizle(S, "Scopus"); rW <- ic_kopya_temizle(W, "WoS")
n_ic <- nrow(rS$silinen) + nrow(rW$silinen)
readr::write_csv(
  data.frame(kaynak = c(rep("Scopus", nrow(rS$silinen)), rep("WoS", nrow(rW$silinen))),
             baslik = c(rS$silinen$TI, rW$silinen$TI),
             yil    = c(rS$silinen$PY, rW$silinen$PY),
             doi    = c(rS$silinen$DI, rW$silinen$DI)),
  "outputs/K3a_ic_kopyalar.csv")
S <- rS$kalan; W <- rW$kalan
cat("  TOPLAM iç kopya:", n_ic, "| Kalan:", nrow(S) + nrow(W), "\n")
cat("  Not: aynı başlık fakat farklı DOI olan kayıtlar KORUNDU.\n")

## 4. K3b — VERİTABANLARI ARASI KOPYA ----------------------------------------
cat("\n--- 4. K3b: VERİTABANLARI ARASI KOPYA ---\n")
dup_doi <- intersect(na.omit(S$.doi), na.omit(W$.doi))
dup_ti  <- intersect(na.omit(S[!(S$.doi %in% dup_doi), ]$.ti),
                     na.omit(W[!(W$.doi %in% dup_doi), ]$.ti))
cat("  DOI eşleşmesi:", length(dup_doi), "| Başlık eşleşmesi:", length(dup_ti), "\n")
W_uniq <- W[!(W$.doi %in% dup_doi) & !(W$.ti %in% dup_ti), ]
M <- dplyr::bind_rows(S, W_uniq)
U <- nrow(M)
cat("  BENZERSİZ KAYIT:", U, "\n")

## 5. Örtüşme testleri -------------------------------------------------------
cat("\n--- 5. ÖRTÜŞME TESTLERİ ---\n")
nS <- nrow(S); nW <- nrow(W); D <- length(dup_doi) + length(dup_ti)
ov <- data.frame(
  metrik = c("Scopus'a özgü", "WoS'a özgü", "Meyer Index (Scopus)", "Meyer Index (WoS)",
             "Traditional Overlap (%)", "Overlap Scopus içinde (%)", "Overlap WoS içinde (%)"),
  deger  = c(nS - D, nW - D, round((nS - D + 0.5*D)/U, 3), round((nW - D + 0.5*D)/U, 3),
             round(100*D/U, 2), round(100*D/nS, 2), round(100*D/nW, 2)))
print(ov, row.names = FALSE)
readr::write_csv(ov, "outputs/ortusme_testleri.csv")

## 6. K1 — geri çekilmiş -----------------------------------------------------
cat("\n--- 6. K1: GERİ ÇEKİLMİŞ ---\n")
retr <- grepl("retract", tolower(ifelse(is.na(M$DT), "", M$DT)))
cat("  Elenen:", sum(retr), "\n")
readr::write_csv(data.frame(baslik = M$TI[retr], yil = M$PY[retr]),
                 "outputs/K1_geri_cekilmis.csv")
M <- M[!retr, ]

## 7. K4a — sözlüksel kural (otomatik) ----------------------------------------
#  Dayanak: anti-fraud literatürü prevention / detection / containment olarak
#  ayrılır (Hove et al., 2024). Bu çalışma DETECTION koluna odaklanır.
cat("\n--- 7. K4a: SÖZLÜKSEL KURAL ---\n")
DET_TERMS <- c("detect", "identif", "classif", "predict", "recogni",
               "screening", "early warning", "anomal", "discover", "monitor")
DET <- paste(DET_TERMS, collapse = "|")

M_pre <- M                       # K4 öncesi (3.001 kayıt)
save(M_pre, file = "M_pre.RData")

has_det <- grepl(DET, blob(M), perl = TRUE)
n_k4a <- sum(!has_det)
cat("  K4a ile elenen:", n_k4a, "| Kalan:", sum(has_det), "\n")
M <- M[has_det, ]                # K4a'dan geçenler

## 8. K4b dosyası — K4a'nın elediklerini gözden geçir ------------------------
cat("\n--- 8. K4b: ELENENLERİN ELLE TARANMASI ---\n")
# Okuma hızını artırmak için kaba konu grubu — KARAR DEĞİL, yalnızca sıralama
grupla <- function(d) {
  b <- blob(d)
  dplyr::case_when(
    grepl("law|legal|criminal|court|regulat|polic(y|ies)|legislat", b) ~ "1-hukuk/politika",
    grepl("consumer|behavio|attitude|intention|survey|student|perception", b) ~ "2-tuketici/davranis",
    grepl("prevent|authenticat|biometric|encrypt|blockchain|secur", b) ~ "3-onleme/guvenlik",
    grepl("review|survey of|bibliometric|overview|taxonomy", b) ~ "4-derleme",
    TRUE ~ "5-teknik/diger")
}
elenen <- M_pre[!has_det, ]
elenen$.grup <- grupla(elenen)
elenen <- elenen[order(elenen$.grup), ]
k4b <- data.frame(id = seq_len(nrow(elenen)), grup = elenen$.grup, baslik = elenen$TI,
                  yil = elenen$PY, tur = elenen$DT, ozet = kisalt(elenen$AB),
                  karar = "", anahtar = anahtar_uret(elenen))
yaz_tara(k4b, "outputs/K4_elenen_TARA.csv")
print(table(elenen$.grup))
cat("  karar: IN = tespit yöntemi/modeli/sistemi sunuyor (geri alınır)\n",
    "        OUT = yalnızca önleme, hukuk, politika, tüketici davranışı\n",
    "        Sınır vaka (hem tespit hem başka kol) -> IN\n")

## 9. K4c dosyaları — K4a'dan GEÇENLERİN kapsam denetimi ----------------------
cat("\n--- 9. K4c: KAPSAM DENETİMİ ---\n")
M$.anahtar <- anahtar_uret(M)
n_dupkey <- sum(duplicated(M$.anahtar))
if (n_dupkey > 0)
  cat("  UYARI:", n_dupkey, "kayıtta anahtar yineleniyor (DOI'siz, aynı başlık+yıl).",
      "TARA dosyalarında aynı anahtar iki satırda görünürse ikisine de AYNI karar ver.\n")
tc <- suppressWarnings(as.numeric(M$TC)); tc[is.na(tc)] <- 0
sira <- order(-tc, M$PY, M$.anahtar)           # eşit atıfta deterministik sıra
ust  <- M[sira[seq_len(min(TOP_N, nrow(M)))], ]
ust_tc <- tc[sira[seq_len(min(TOP_N, nrow(M)))]]

k4c1 <- data.frame(sira = seq_len(nrow(ust)), atif = ust_tc, yil = ust$PY, tur = ust$DT,
                   baslik = ust$TI, kart_cumlesi = kart_cumlesi(ust$AB),
                   ozet = kisalt(ust$AB), oneri = "", karar = "", anahtar = ust$.anahtar)
yaz_tara(oneri_doldur(k4c1), "outputs/K4c_ust_atif_TARA.csv")

# Kuyruk: başlığında alan terimi olmayan ve ilk TOP_N'e girmeyen kayıtlar
kuyruk_havuz <- M[!(M$.anahtar %in% ust$.anahtar) &
                  !grepl(ALAN_TERIM, tolower(ifelse(is.na(M$TI), "", M$TI)), perl = TRUE), ]
cat("  Kuyruk havuzu (başlıkta alan terimi yok, ilk", TOP_N, "dışı):", nrow(kuyruk_havuz), "\n")
set.seed(SEED)
ky <- kuyruk_havuz[sample(nrow(kuyruk_havuz), min(KUYRUK_N, nrow(kuyruk_havuz))), ]
k4c2 <- data.frame(no = seq_len(nrow(ky)), atif = suppressWarnings(as.numeric(ky$TC)),
                   yil = ky$PY, tur = ky$DT, baslik = ky$TI,
                   kart_cumlesi = kart_cumlesi(ky$AB), ozet = kisalt(ky$AB),
                   oneri = "", karar = "", anahtar = ky$.anahtar)
yaz_tara(oneri_doldur(k4c2), "outputs/K4c_kuyruk_TARA.csv")
cat("\n  K4c karar sütunu yalnızca IN veya OUT (ölçüt: bu dosyanın başındaki tanım).\n",
    "  'oneri' sütunu varsa yalnızca okuma yardımıdır; 'karar' sizindir.\n")
cat("  K4c havuz bilgisi 02'de rapora girer: kuyruk havuzu =", nrow(kuyruk_havuz), "\n")
writeLines(as.character(nrow(kuyruk_havuz)), "outputs/K4c_kuyruk_havuz_n.txt")

## 10. Profil (K4a sonrası) ---------------------------------------------------
cat("\n--- 10. PROFİL (K4a sonrası) ---\n")
dt <- tolower(ifelse(is.na(M$DT), "", M$DT))
cat("  Makale:", sum(grepl("article", dt)),
    "| Bildiri:", sum(grepl("conference|proceeding", dt)), "\n")
print(table(M$DB_SRC))
p1 <- sum(M$PY <= 2015); p2 <- sum(M$PY >= 2016 & M$PY <= 2020); p3 <- sum(M$PY >= 2021)
cat(sprintf("  1993-2015: %d (%.1f%%) | 2016-2020: %d (%.1f%%) | 2021-2025: %d (%.1f%%)\n",
            p1, 100*p1/nrow(M), p2, 100*p2/nrow(M), p3, 100*p3/nrow(M)))
cr_ok <- !is.na(M$CR) & nchar(as.character(M$CR)) > 10
cat(sprintf("  CR doluluk: %.1f%%\n", 100*mean(cr_ok)))
cat("  Benzersiz başlık:", length(unique(norm_ti(M$TI))), "/", nrow(M), "\n")

## 11. PRISMA (K4a'ya kadar; K4b/K4c sayıları 02'de eklenir) -------------------
prisma <- data.frame(
  asama = c("Identification — Scopus", "Identification — WoS", "Ham toplam",
            "Yıl filtresi (>2025)", "K3a veritabanı içi kopya",
            "K3b veritabanları arası — DOI", "K3b veritabanları arası — başlık",
            "Benzersiz kayıt", "K1 geri çekilmiş", "K4a sözlüksel kural ile elenen",
            "K4a sonrası kalan"),
  n = c(nS_raw, nW_raw, nS_raw + nW_raw, n_yil, n_ic,
        length(dup_doi), length(dup_ti), U, sum(retr), n_k4a, nrow(M)))
cat("\n--- 11. PRISMA (K4a'ya kadar) ---\n"); print(prisma, row.names = FALSE)
readr::write_csv(prisma, "outputs/prisma_sayilari.csv")

## 12. Kaydet -----------------------------------------------------------------
M$.doi <- NULL; M$.ti <- NULL; M$.anahtar <- NULL
save(M, file = "M_corpus.RData")
cat("\n>> M_pre.RData   (", nrow(M_pre), ") — K4 öncesi\n")
cat(">> M_corpus.RData(", nrow(M), ") — K4a sonrası\n")
cat("\nSIRADAKİ: outputs/ altındaki 3 TARA dosyasının 'karar' sütununu doldur\n",
    "          (K4_elenen_TARA, K4c_ust_atif_TARA, K4c_kuyruk_TARA),\n",
    "          sonra source(\"02_manuel_tarama_uygula_v3.R\")\n")
