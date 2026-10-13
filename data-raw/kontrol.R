# Temizlenen veride her gün tam mı? Üç veri betiği de bu fonksiyonu kullanıyor.
# veri: tarih, dilim ve yuk sütunları olan tablo, dilim_sayisi: bir gündeki değer sayısı
gun_kontrol <- function(veri, dilim_sayisi) {
  gunluk <- table(veri$tarih)
  tum_gunler <- seq(min(veri$tarih), max(veri$tarih), by = "day")
  sonuc <- c(
    "gün sayısı" = length(gunluk),
    "eksik gün" = length(setdiff(as.character(tum_gunler), names(gunluk))),
    "değeri eksik gün" = sum(gunluk != dilim_sayisi),
    "tekrar eden saat" = sum(duplicated(veri[c("tarih", "dilim")])),
    "eksik değer" = sum(is.na(veri$yuk)))
  print(sonuc)
  if (any(sonuc[-1] > 0)) stop("Veride hâlâ eksik ya da tekrar eden değer var.")
  invisible(sonuc)
}
