# PSF 0.5 ile psfplus'ın aynı senaryolardaki davranışı
# Senaryolar proje/PSF_inceleme.R dosyasındaki A3, A5, A7, A8 ve A9 ile aynı.
# Paket klasöründe çalıştırılır: source("karsilastirma/onceki_sonraki.R")
# Çıktılar: karsilastirma/onceki_sonraki_ciktisi.txt ve karsilastirma/ozet.md

if (!requireNamespace("PSF", quietly = TRUE)) install.packages("PSF")
pkgload::load_all(".", quiet = TRUE)

eski_psf <- PSF::psf
eski_tahmin <- PSF:::predict.psf
yeni_psf <- psfplus::psf
yeni_tahmin <- psfplus:::predict.psf

# Hata ve uyarıları yakalayıp sonucu döndüren yardımcı
dene <- function(ifade) {
  uyarilar <- character()
  sonuc <- withCallingHandlers(
    tryCatch(ifade, error = function(e) structure(conditionMessage(e), class = "hata")),
    warning = function(w) {
      uyarilar <<- c(uyarilar, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  list(sonuc = sonuc, uyarilar = uyarilar, hata = inherits(sonuc, "hata"))
}

ozet <- data.frame(senaryo = character(), PSF = character(), psfplus = character())
ekle <- function(senaryo, eski, yeni) {
  ozet[nrow(ozet) + 1, ] <<- c(senaryo, eski, yeni)
  cat("\n", senaryo, "\n  PSF 0.5 : ", eski, "\n  psfplus : ", yeni, "\n", sep = "")
}

cat("Çalıştırma tarihi:", format(Sys.time(), "%d.%m.%Y %H:%M"), "\n")
cat("PSF sürümü:", as.character(packageVersion("PSF")), " | psfplus sürümü:", as.character(packageVersion("psfplus")), "\n")

# A3. Seride tek eksik değer
x <- as.numeric(nottem)
x[5] <- NA
e <- dene(eski_psf(x, cycle = 12))
y <- dene(yeni_psf(x, cycle = 12))
ekle("A3. Seride tek eksik değer (nottem, 5. ay)",
     if (e$hata) paste0("Hata: ", e$sonuc) else "Çalışıyor",
     if (y$hata) paste0("Hata: ", y$sonuc) else
       paste0("Çalışıyor, uyarı: ", y$uyarilar[1], " Eğitimde ", nrow(y$sonuc$train_data), " döngü kaldı."))

# A5. Aynı veriyle 30 çalıştırma, her seferinde farklı global seed
calistir <- function(fonk, tahmin, ...) {
  t(sapply(1:30, function(i) {
    set.seed(i)
    m <- fonk(nottem, ...)
    c(k = m$k, w = m$w, tahmin(m, n.ahead = 12))
  }))
}
e <- calistir(eski_psf, eski_tahmin)
y <- calistir(yeni_psf, yeni_tahmin, seed = NULL)   # seed kapalı, sadece nstart = 25 etkisi
farkli <- function(r) nrow(unique(round(r[, -(1:2)], 6)))
aralik <- function(r) round(max(apply(r[, -(1:2)], 2, function(v) diff(range(v)))), 1)
ekle("A5. 30 farklı seed ile 30 çalıştırma (nottem, psfplus seed = NULL)",
     paste0(farkli(e), " farklı tahmin, seçilen k: ", paste(sort(unique(e[, "k"])), collapse = " "),
            ", aynı ay için en büyük fark ", aralik(e), " derece F"),
     paste0(farkli(y), " farklı tahmin, seçilen k: ", paste(sort(unique(y[, "k"])), collapse = " "),
            ", aynı ay için en büyük fark ", aralik(y), " derece F"))

# A7. 30 değerlik seri, döngü 12 (son 6 değer en yeni veri)
s <- c(rep(1, 12), rep(2, 12), rep(3, 6))
e <- dene(eski_psf(s, k = 2, w = 1, cycle = 12))
y <- dene(yeni_psf(s, k = 2, w = 1, cycle = 12))
ekle("A7. Uzunluk döngünün katı değil (30 değer, döngü 12)",
     paste0(e$uyarilar[1], " Modeldeki en büyük değer ", e$sonuc$dmax, ", en yeni değerler atıldı."),
     paste0(y$uyarilar[1], " Modeldeki en büyük değer ", y$sonuc$dmax, ", en yeni değerler duruyor."))

# A8. 24 satır ve 2 sütunlu tablo, döngü 12
tablo <- data.frame(saat = 1:24, tuketim = 100 + 1:24)
e <- dene(eski_psf(tablo, k = 2, w = 1, cycle = 12))
y <- dene(yeni_psf(tablo, k = 2, w = 1, cycle = 12, value_col = "tuketim"))
ekle("A8. İki sütunlu tablo (saat, tuketim), döngü 12",
     paste0(nrow(e$sonuc$train_data), " döngü, iki sütun alt alta birleşti. Uyarı yok."),
     paste0(nrow(y$sonuc$train_data), " döngü, sadece tuketim sütunu kullanıldı (en küçük ",
            y$sonuc$dmin, ", en büyük ", y$sonuc$dmax, ")."))

# A9. Frekansı 12 olan zaman serisi, cycle = 24 verildi
e <- dene(eski_psf(ts(as.numeric(nottem), frequency = 12), cycle = 24))
y <- dene(yeni_psf(ts(as.numeric(nottem), frequency = 12), cycle = 24))
ekle("A9. Frekansı 12 olan ts, cycle = 24",
     paste0("Kullanılan döngü ", e$sonuc$cycle, ", kullanıcının değeri yok sayıldı."),
     paste0("Kullanılan döngü ", y$sonuc$cycle, "."))

# Değerlendirme fonksiyonu
ev <- evaluate(nottem, test_days = 3, naive_lag = 1)
ekle("Değerlendirme (nottem, son 3 yıl)",
     paste0("Değerlendirme fonksiyonu yok. Dışa açık fonksiyonlar: ", paste(getNamespaceExports("PSF"), collapse = ", "), "."),
     sprintf("evaluate(): PSF RMSE %.2f, MAPE %%%.2f. Önceki yıl tahmini RMSE %.2f, MAPE %%%.2f.",
             ev$summary$RMSE[1], ev$summary$MAPE[1], ev$summary$RMSE[2], ev$summary$MAPE[2]))

# Özet tabloyu markdown olarak kaydet
satirlar <- c("| Senaryo | PSF 0.5 | psfplus |", "|---|---|---|",
              sprintf("| %s | %s | %s |", ozet$senaryo, gsub("\\|", "/", ozet$PSF), gsub("\\|", "/", ozet$psfplus)))
writeLines(c("# PSF 0.5 ve psfplus karşılaştırması", "",
             paste0("Bu tablo `karsilastirma/onceki_sonraki.R` ile üretildi (", format(Sys.Date(), "%d.%m.%Y"), ")."), "",
             satirlar), "karsilastirma/ozet.md", useBytes = FALSE)
