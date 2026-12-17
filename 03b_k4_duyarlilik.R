# =============================================================================
#  03b — K4 DUYARLILIK: "çekirdek korpus" ile ML payı karşılaştırması
#
#  Soru: Kuyruktaki (başlığında alan terimi olmayan) kayıtlar bulguları
#  değiştiriyor mu? Tüm korpus ile yalnızca başlığında alan terimi olan
#  ÇEKİRDEK korpusta ML payı üç dönem için karşılaştırılır.
#  Girdi : M_etiketli.RData (03'ten)      Çıktı: outputs/K4_duyarlilik_cekirdek.csv
#  ÇALIŞTIRMA: source("03b_k4_duyarlilik.R")      (03'ten sonra)
# =============================================================================
pkgs <- c("dplyr", "readr"); invisible(lapply(pkgs, library, character.only = TRUE))
dir.create("outputs", showWarnings = FALSE)
load("M_etiketli.RData"); M <- M_etiketli
ALAN_TERIM <- "fraud|card|credit|debit|payment|transaction|scam|money|insurance"  # 01 ile AYNI

M$PY <- as.numeric(M$PY)
cek <- grepl(ALAN_TERIM, tolower(ifelse(is.na(M$TI), "", M$TI)), perl = TRUE)
DONEM <- cut(M$PY, c(1992, 2015, 2020, 2025), labels = c("1993-2015", "2016-2020", "2021-2025"))
ml <- as.integer(M$ML) == 1

pay <- function(idx) sapply(levels(DONEM), function(d) {
  i <- idx & DONEM == d
  c(n = sum(i), ml = sum(ml[i]), pay = round(100 * mean(ml[i]), 1))
})
tum <- pay(rep(TRUE, nrow(M))); cekirdek <- pay(cek)
cat("Tüm korpus     :", nrow(M), "kayıt\n"); print(tum)
cat("Çekirdek korpus:", sum(cek), "kayıt (başlıkta alan terimi var,", round(100*mean(cek), 1), "%)\n")
print(cekirdek)

out <- rbind(
  data.frame(korpus = "Tüm", donem = colnames(tum), t(tum), row.names = NULL),
  data.frame(korpus = "Çekirdek (başlıkta alan terimi)", donem = colnames(cekirdek),
             t(cekirdek), row.names = NULL))
readr::write_csv(out, "outputs/K4_duyarlilik_cekirdek.csv")
cat("\n>> outputs/K4_duyarlilik_cekirdek.csv\n",
    "Makaleye: iki korpusta dönem payları birbirine yakınsa 'bulgu kuyruktaki kayıtlara duyarlı değil' yazılır;\n",
    "yakın değilse hakeme dürüstçe fark bildirilir.\n")
