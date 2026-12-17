## =========================================================================
## 14b_dogrulama_hesap.R -- ETIKET DOGRULAMA: ADIM 2 (HESAP)
## Girdi : dogrulama_kodlama_formu.xlsx ya da .csv (SENIN doldurdugun; paket: readxl), dogrulama_anahtar.csv
## Cikti : konsola precision/recall/kappa + dogrulama_sonuc.csv
## Referans (altin standart) = SENIN elle kodun. Kodlar bittikten SONRA calistir;
## otomatik etiketleri gorduktan sonra kod DEGISTIRME.
## =========================================================================
suppressPackageStartupMessages(library(readr))
k <- if (file.exists("dogrulama_kodlama_formu.xlsx")) {
  readxl::read_excel("dogrulama_kodlama_formu.xlsx")
} else read_csv("dogrulama_kodlama_formu.csv", show_col_types = FALSE)
a <- read_csv("dogrulama_anahtar.csv", show_col_types = FALSE)
d <- merge(k, a, by = "kayit_no")
stopifnot(nrow(d) == 200)
for (v in c("ML","Ensemble","Deep_learning"))
  if (any(is.na(d[[v]])) || !all(d[[v]] %in% c(0,1))) stop("Bos ya da 0/1 disi deger var: ", v)

wilson <- function(x, n, z = 1.96) {
  if (n == 0) return(c(NA, NA)); p <- x/n
  m <- (p + z^2/(2*n)) / (1 + z^2/n)
  h <- z * sqrt(p*(1-p)/n + z^2/(4*n^2)) / (1 + z^2/n)
  c(max(0, m - h), min(1, m + h))
}
kappa <- function(h, o) {
  n <- length(h); po <- mean(h == o)
  pe <- mean(h)*mean(o) + (1-mean(h))*(1-mean(o))
  if (pe == 1) NA else (po - pe)/(1 - pe)
}
set.seed(1)
sonuc <- do.call(rbind, lapply(
  list(c("ML","oto_ML"), c("Ensemble","oto_Ensemble"), c("Deep learning","oto_Deep_learning")),
  function(p) {
    h <- d[[ifelse(p[1]=="Deep learning","Deep_learning",p[1])]]; o <- d[[p[2]]]
    tp <- sum(h==1 & o==1); fp <- sum(h==0 & o==1); fn <- sum(h==1 & o==0)
    pw <- wilson(tp, tp+fp); rw <- wilson(tp, tp+fn)
    data.frame(aile = p[1], n_elle_pozitif = sum(h), n_oto_pozitif = sum(o),
      TP = tp, FP = fp, FN = fn,
      precision = round(100*tp/(tp+fp), 1), p_alt = round(100*pw[1]), p_ust = round(100*pw[2]),
      recall = round(100*tp/(tp+fn), 1), r_alt = round(100*rw[1]), r_ust = round(100*rw[2]),
      kappa = round(kappa(h, o), 2))
  }))
print(sonuc, row.names = FALSE)
write_csv(sonuc, "dogrulama_sonuc.csv")
cat("\nHATALI KAYITLAR (inceleme icin):\n")
hata <- d[(d$ML != d$oto_ML) | (d$Ensemble != d$oto_Ensemble) | (d$Deep_learning != d$oto_Deep_learning),
          c("kayit_no","baslik","ML","oto_ML","Ensemble","oto_Ensemble","Deep_learning","oto_Deep_learning")]
write_csv(hata, "dogrulama_hatali_kayitlar.csv"); cat(nrow(hata), "kayit -> dogrulama_hatali_kayitlar.csv\n")
