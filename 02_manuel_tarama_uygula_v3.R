# =============================================================================
#  02 — K4b + K4c KARARLARINI UYGULA  (v3)
#
#  Girdi : M_pre.RData, M_corpus.RData (01'den)
#          outputs/K4_elenen_TARA.csv      (K4b: K4a'nın elediği kayıtlar)
#          outputs/K4c_ust_atif_TARA.csv   (K4c-i: atıfa göre ilk TOP_N kayıt)
#          outputs/K4c_kuyruk_TARA.csv     (K4c-ii: kuyruktan rastgele örneklem)
#          Hepsinde 'karar' sütunu dolu olmalı: IN veya OUT (SINIR kabul edilmez).
#  Çıktı : M_final.RData  + outputs/K4_rapor.csv, prisma_sayilari_final.csv,
#          EK_K4_kararlari.csv, K4_metodoloji_cumlesi.txt
#
#  Mantık (hepsi K4'ün parçasıdır):
#    K4b : IN kararı verilen elenmiş kayıtlar GERİ ALINIR.
#    K4c-i : OUT kararı verilen ilk-TOP_N kayıtlar ÇIKARILIR.
#    K4c-ii: kuyruk örnekleminde OUT oranı RAPORLANIR; kayıt çıkarılmaz
#            (kuyruğun tamamı taranmadı; bu bir sınırlılıktır).
#
#  v2'den farklar: (1) eşleştirme başlıkla değil KAYIT ANAHTARIYLA (DOI ya da
#  normalize başlık+yıl) yapılır; aynı başlıklı farklı-DOI'li kayıtlar karışmaz.
#  (2) Eski "YÖN 2: 100 kayıtta 0 kapsam dışı" kontrolü kaldırıldı: ölçütü gevşekti
#  (genel tespit yöntemi makalelerini kapsam içi sayıyordu), K4c bunun yerine geçer.
#  (3) Eski K4_elenen_TARA.csv'de 'anahtar' sütunu yoksa başlıkla eşleşme yapılır
#  (uyarı verilir) — önceki 276 karar kaybolmaz.
#
#  ÇALIŞTIRMA: source("02_manuel_tarama_uygula_v3.R")
#  SONRA     : 03_etiketleme_v2.R ve sonrasının TAMAMINI yeniden çalıştır.
# =============================================================================

pkgs <- c("dplyr", "readr"); invisible(lapply(pkgs, library, character.only = TRUE))
dir.create("outputs", showWarnings = FALSE)

load("M_pre.RData")        # K4 öncesi
load("M_corpus.RData")     # K4a sonrası -> M
cat("Başlangıç — M_pre:", nrow(M_pre), "| M_corpus (K4a sonrası):", nrow(M), "\n")

# ---- 01 ile AYNI tanımlar -------------------------------------------------
norm_doi <- function(x) {
  s <- tolower(trimws(ifelse(is.na(x), "", as.character(x))))
  s <- sub("^https?://(dx\\.)?doi\\.org/", "", s)
  ifelse(startsWith(s, "10."), s, NA_character_)
}
anahtar_uret <- function(d) {
  doi <- norm_doi(d$DI)
  ti  <- gsub("[^a-z0-9]", "", tolower(ifelse(is.na(d$TI), "", as.character(d$TI))))
  ifelse(!is.na(doi), doi, paste0(ti, "_", d$PY))
}
norm_bas <- function(x) gsub("[^a-z0-9]", "", tolower(ifelse(is.na(x), "", as.character(x))))
f <- function(x) ifelse(is.na(x), "", as.character(x))
DET_TERMS <- c("detect", "identif", "classif", "predict", "recogni",
               "screening", "early warning", "anomal", "discover", "monitor")
DET <- paste(DET_TERMS, collapse = "|")

oku_karar <- function(yol, ad) {
  if (!file.exists(yol)) stop(ad, ": ", yol, " bulunamadı. Önce 01'i çalıştır.")
  d <- readr::read_csv(yol, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  d$karar <- toupper(trimws(d$karar))
  if (any(d$karar %in% "SINIR"))
    stop(ad, ": ", sum(d$karar %in% "SINIR"), " satırda SINIR var. K4c'de karar yalnızca IN veya OUT olur ",
         "(kart verisiyle deney varsa IN, yalnızca anılıyorsa OUT).")
  bos <- is.na(d$karar) | !(d$karar %in% c("IN", "OUT"))
  if (any(bos)) stop(ad, ": ", sum(bos), " satırda karar eksik/hatalı (IN veya OUT olmalı).")
  d
}

## 1. K4b — yanlış elenenleri geri al ------------------------------------------
ELENEN <- M_pre[!grepl(DET, tolower(paste(f(M_pre$TI), f(M_pre$AB))), perl = TRUE), ]
stopifnot(nrow(ELENEN) + nrow(M) == nrow(M_pre))      # tutarlılık: K4a aynı kural
e <- oku_karar("outputs/K4_elenen_TARA.csv", "K4b")
stopifnot(nrow(e) == nrow(ELENEN))
if ("anahtar" %in% names(e) && !any(is.na(e$anahtar))) {
  geri <- ELENEN[anahtar_uret(ELENEN) %in% e$anahtar[e$karar == "IN"], ]
} else {
  warning("K4_elenen_TARA.csv'de 'anahtar' yok: BAŞLIKLA eşleştirme yapıldı (eski dosya).")
  geri <- ELENEN[norm_bas(ELENEN$TI) %in% norm_bas(e$baslik[e$karar == "IN"]), ]
}
n_in_b <- sum(e$karar == "IN")
if (nrow(geri) != n_in_b)
  warning("K4b: IN sayısı (", n_in_b, ") ile geri alınan kayıt (", nrow(geri), ") farklı — eşleşmeyi kontrol et.")
fn_oran <- 100 * nrow(geri) / nrow(e)
cat(sprintf("\nK4b — taranan: %d | geri alınan: %d | yanlış eleme oranı: %.1f%%\n",
            nrow(e), nrow(geri), fn_oran))

## 2. K4c-i — en çok atıf alan kayıtlar: OUT olanları çıkar -------------------
u <- oku_karar("outputs/K4c_ust_atif_TARA.csv", "K4c-i")
stopifnot("anahtar" %in% names(u), !any(is.na(u$anahtar)))
M$.anahtar <- anahtar_uret(M)
yok <- setdiff(u$anahtar, M$.anahtar)
if (length(yok)) stop("K4c-i: ", length(yok), " anahtar korpusta bulunamadı (01 yeniden çalıştırılmış olabilir). İlk 3: ",
                      paste(head(yok, 3), collapse = " | "))
cik_anahtar <- u$anahtar[u$karar == "OUT"]
cikar <- M$.anahtar %in% cik_anahtar
if (sum(cikar) != length(cik_anahtar))
  warning("K4c-i: OUT sayısı (", length(cik_anahtar), ") ile çıkarılan kayıt (", sum(cikar), ") farklı.")
n_ust <- nrow(u); n_ust_out <- sum(cikar)
cat(sprintf("K4c-i — taranan: %d | OUT (çıkarılan): %d (%.1f%%)\n", n_ust, n_ust_out, 100*n_ust_out/n_ust))
M_k4c <- M[!cikar, ]; M_k4c$.anahtar <- NULL

## 3. K4c-ii — kuyruk örneklemi: yalnızca oran raporla --------------------------
k <- oku_karar("outputs/K4c_kuyruk_TARA.csv", "K4c-ii")
n_ky   <- nrow(k); n_ky_out <- sum(k$karar == "OUT")
havuz  <- if (file.exists("outputs/K4c_kuyruk_havuz_n.txt"))
            as.integer(readLines("outputs/K4c_kuyruk_havuz_n.txt")) else NA_integer_
wilson <- function(x, n, z = 1.96) {
  p <- x/n; d <- 1 + z^2/n
  c((p + z^2/(2*n) - z*sqrt(p*(1-p)/n + z^2/(4*n^2)))/d,
    (p + z^2/(2*n) + z*sqrt(p*(1-p)/n + z^2/(4*n^2)))/d) * 100
}
ci <- wilson(n_ky_out, n_ky)
cat(sprintf("K4c-ii — kuyruk örneklemi: %d | OUT: %d (%.0f%%; %%95 GA %.0f–%.0f%%)\n",
            n_ky, n_ky_out, 100*n_ky_out/n_ky, ci[1], ci[2]))
if (!is.na(havuz)) {
  cat(sprintf("  Kuyruk havuzu: %d kayıt -> tahmini kapsam dışı: %.0f (%.0f–%.0f)\n",
              havuz, havuz*n_ky_out/n_ky, havuz*ci[1]/100, havuz*ci[2]/100))
}
cat("  (Kuyruk kayıtları korpustan ÇIKARILMADI; sınırlılık olarak raporlanır.)\n")

## 4. Nihai korpus -------------------------------------------------------------
#  DİKKAT: !duplicated(TI) YOK; "aynı başlık / farklı DOI" kayıtları bilerek korunur.
M_final <- dplyr::bind_rows(M_k4c, geri)
M_final$.doi <- NULL; M_final$.ti <- NULL; M_final$.anahtar <- NULL   # yardımcı sütunlar
stopifnot(nrow(M_final) == nrow(M) - n_ust_out + nrow(geri))
cat("\n--- NİHAİ KORPUS:", nrow(M_final), "---\n")
cat("  (", nrow(M), "K4a sonrası +", nrow(geri), "K4b geri alınan -", n_ust_out, "K4c-i çıkarılan )\n")

## 5. Profil -------------------------------------------------------------------
dt <- tolower(f(M_final$DT)); n <- nrow(M_final)
n_mak <- sum(grepl("article", dt)); n_bil <- sum(grepl("conference|proceeding", dt))
cat("\nMakale:", n_mak, "| Bildiri:", n_bil, "\n")
print(table(M_final$DB_SRC))
p1 <- sum(M_final$PY <= 2015); p2 <- sum(M_final$PY >= 2016 & M_final$PY <= 2020)
p3 <- sum(M_final$PY >= 2021)
cat(sprintf("1993-2015: %d (%.1f%%) | 2016-2020: %d (%.1f%%) | 2021-2025: %d (%.1f%%)\n",
            p1, 100*p1/n, p2, 100*p2/n, p3, 100*p3/n))
n0 <- sum(M_final$PY == 1993); n1 <- sum(M_final$PY == 2025)
if (n0 > 0) cat(sprintf("Yıllık bileşik büyüme 1993-2025: %.1f%% (%d -> %d)\n",
                        ((n1/n0)^(1/32)-1)*100, n0, n1))
cr_ok <- !is.na(M_final$CR) & nchar(as.character(M_final$CR)) > 10
cat(sprintf("CR doluluk: %.1f%%\n", 100*mean(cr_ok)))

## 6. Raporlar -----------------------------------------------------------------
rap <- data.frame(
  olcum = c("K4a ile elenen", "K4b taranan", "K4b geri alınan", "K4b yanlış eleme oranı (%)",
            "K4c-i taranan (atıfa göre ilk N)", "K4c-i OUT (çıkarılan)",
            "K4c-ii kuyruk havuzu", "K4c-ii örneklem", "K4c-ii örneklemde OUT",
            "K4c-ii OUT oranı (%)", "K4c-ii %95 GA alt", "K4c-ii %95 GA üst",
            "Makale", "Bildiri", "NİHAİ KORPUS"),
  deger = c(nrow(ELENEN), nrow(e), nrow(geri), round(fn_oran, 1),
            n_ust, n_ust_out, havuz, n_ky, n_ky_out,
            round(100*n_ky_out/n_ky, 1), round(ci[1], 1), round(ci[2], 1),
            n_mak, n_bil, nrow(M_final)))
cat("\n"); print(rap, row.names = FALSE)
readr::write_csv(rap, "outputs/K4_rapor.csv")

pr <- readr::read_csv("outputs/prisma_sayilari.csv", show_col_types = FALSE)
pr <- rbind(pr, data.frame(
  asama = c("K4b elle geri alınan", "K4c-i elle çıkarılan (atıfa göre ilk N)", "NİHAİ KORPUS"),
  n = c(nrow(geri), n_ust_out, nrow(M_final))))
readr::write_csv(pr, "outputs/prisma_sayilari_final.csv")

ek <- dplyr::bind_rows(
  data.frame(asama = "K4b",    baslik = e$baslik, yil = e$yil, karar = e$karar),
  data.frame(asama = "K4c-i",  baslik = u$baslik, yil = u$yil, karar = u$karar),
  data.frame(asama = "K4c-ii", baslik = k$baslik, yil = k$yil, karar = k$karar))
readr::write_csv(ek, "outputs/EK_K4_kararlari.csv")

save(M_final, file = "M_final.RData")
cat("\n>> M_final.RData kaydedildi (", nrow(M_final), "kayıt )\n")

## 7. Metodoloji cümlesi (İngilizce; yazarlar kararlara göre düzenler) ----------
tx <- sprintf(
"Scope screening (K4) had three parts. (a) A lexical rule was applied to title and abstract fields, retaining records that contain at least one detection-related term; this excluded %d records. (b) All %d excluded records were reviewed manually, and %d (%.1f%%) were found to present a detection method despite lacking the lexical markers and were reinstated. (c) Because a lexical rule cannot tell whether card fraud is the subject of a paper or only an example, the %d most-cited retained records were read against a single criterion (card fraud is the main problem or the main empirical case); %d were removed. The same criterion was applied to a random sample of %d retained records whose titles contain no field term; %d of them (%.0f%%; 95%% CI %.0f-%.0f%%) did not meet it. These records were not removed, because the remaining tail was not screened in full; this is reported as a limitation. The final corpus comprises %d records.",
  nrow(ELENEN), nrow(e), nrow(geri), fn_oran, n_ust, n_ust_out, n_ky, n_ky_out,
  100*n_ky_out/n_ky, ci[1], ci[2], nrow(M_final))
writeLines(tx, "outputs/K4_metodoloji_cumlesi.txt")
cat("\n--- METODOLOJİ CÜMLESİ (outputs/K4_metodoloji_cumlesi.txt) ---\n", tx, "\n")
cat("\nSIRADAKİ: 03_etiketleme_v2.R -> 03b_k4_duyarlilik.R -> 04 ... 13 (hepsini yeniden çalıştır).\n")
