# Türkiye saatlik elektrik tüketimi (MWh), EPİAŞ Şeffaflık Platformu, 2016'dan düne kadar
# Paket klasöründe çalıştırılır: source("data-raw/epias.R")
#
# Ham veri data-raw/epias_ham.rds dosyasından okunur. Dosya yoksa önce data-raw/epias_indir.R çalışır
# (EPİAŞ hesabıyla giriş gerekir). Veriyi güncellemek için önce epias_indir.R, sonra bu script çalıştırılır.
#
# Çıktı data-raw/temiz/epias_yuk.rds, her gün 24 satır:
#   yuk                Gerçek Zamanlı Tüketim
#   yuk_tahmin_plani   EPİAŞ'ın ertesi gün için yaptığı Yük Tahmin Planı (psfplus tahminleriyle karşılaştırmak için)
#
# Düzeltmeler (her biri çalışırken ekrana yazılır):
#   Yıl sınırlarında aynı satır iki istekte gelebiliyor, birebir tekrarlar atılır.
#   Ülke tüketimi sıfır olamaz, sıfır ve negatif değerler eksik sayılır.
#   Aynı saate farklı değerler gelirse ortalaması alınır.
#   En fazla 3 saatlik boşluklar komşu saatlerden doğrusal olarak doldurulur, daha uzun boşluklar eksik kalır.
# Örnek: Türkiye 27 Mart 2016'da yaz saatine geçti. EPİAŞ bu gün için 02:00'ye 0 yazıyor ve 04:00'ü iki kez veriyor.
# 02:00 ve 03:00 komşu saatlerden dolduruluyor.

if (!file.exists("data-raw/epias_ham.rds"))
  source("data-raw/epias_indir.R")
source("data-raw/kontrol.R")

# Ham seriyi her gün 24 saat olacak biçimde düzenler (dilim 1 = 00:00 ile 01:00 arası)
saatlik_duzenle <- function(ham, ad, gunler = NULL, en_uzun = 3) {
  n <- nrow(ham)
  ham <- ham[!duplicated(ham), ]
  if (nrow(ham) < n)
    cat(ad, ": birebir tekrar eden ", n - nrow(ham), " satır çıkarıldı\n", sep = "")

  zaman <- as.POSIXct(sub("([+-]\\d{2}):(\\d{2})$", "\\1\\2", ham$date), format = "%Y-%m-%dT%H:%M:%S%z",
                      tz = "Europe/Istanbul")
  veri <- data.frame(tarih = as.Date(format(zaman, "%Y-%m-%d")), dilim = as.integer(format(zaman, "%H")) + 1L,
                     zaman = zaman, deger = ham$deger)
  saat <- function(v) paste(v$tarih, sprintf("%02d:00", v$dilim - 1))
  # Ekrana yazarken 24 saati de etkilenen günler tek satırda gösterilir
  ozet <- function(v) {
    gunler <- split(sprintf("%02d:00", v$dilim - 1), as.character(v$tarih))
    paste(names(gunler), vapply(gunler, function(s) if (length(s) == 24) "(tüm gün)" else paste(s, collapse = " "),
                                character(1)), collapse = ", ")
  }

  sifir <- which(veri$deger <= 0)
  if (length(sifir) > 0) {
    cat(ad, ": sıfır ya da negatif değer eksik sayıldı: ", ozet(veri[sifir, ]), "\n", sep = "")
    veri$deger[sifir] <- NA
  }

  anahtar <- saat(veri)
  tekrar <- unique(anahtar[duplicated(anahtar)])
  if (length(tekrar) > 0) {
    cat(ad, ": tekrar eden saatler (ortalaması alındı): ", paste(tekrar, collapse = ", "), "\n", sep = "")
    ort <- tapply(veri$deger, anahtar, mean, na.rm = TRUE)
    veri <- veri[!duplicated(anahtar), ]
    veri$deger <- as.numeric(ort[saat(veri)])
    veri$deger[is.nan(veri$deger)] <- NA
  }

  if (is.null(gunler)) gunler <- range(veri$tarih)
  izgara <- expand.grid(dilim = 1:24, tarih = seq(gunler[1], gunler[2], by = "day"))
  izgara <- merge(izgara, veri, by = c("tarih", "dilim"), all.x = TRUE)
  izgara <- izgara[order(izgara$tarih, izgara$dilim), ]   # merge saatleri metin gibi sıralıyor

  eksik <- is.na(izgara$deger)
  if (any(eksik)) {
    r <- rle(eksik)
    uzun <- rep(r$values & r$lengths > en_uzun, r$lengths)
    kisa <- which(eksik & !uzun)
    if (length(kisa) > 0) {
      cat(ad, ": komşu saatlerden doldurulan saatler: ", ozet(izgara[kisa, ]), "\n", sep = "")
      izgara$deger[kisa] <- approx(which(!eksik), izgara$deger[!eksik], xout = kisa, rule = 2)$y
    }
    if (any(uzun))
      cat(ad, ": ", en_uzun, " saatten uzun boşluk, eksik bırakılan günler: ",
          paste(unique(izgara$tarih[uzun]), collapse = ", "), "\n", sep = "")
  }
  names(izgara)[names(izgara) == "deger"] <- ad
  izgara
}

ham <- readRDS("data-raw/epias_ham.rds")
epias_yuk <- saatlik_duzenle(ham$tuketim, "yuk")[, c("tarih", "dilim", "zaman", "yuk")]
if (!is.null(ham$plan)) {
  plan <- saatlik_duzenle(ham$plan, "yuk_tahmin_plani", gunler = range(epias_yuk$tarih))
  epias_yuk <- merge(epias_yuk, plan[, c("tarih", "dilim", "yuk_tahmin_plani")], by = c("tarih", "dilim"), all.x = TRUE)
  epias_yuk <- epias_yuk[order(epias_yuk$tarih, epias_yuk$dilim), ]
}
rownames(epias_yuk) <- NULL

gun_kontrol(epias_yuk, 24)
cat("Tarih aralığı:", format(min(epias_yuk$tarih)), "ile", format(max(epias_yuk$tarih)), "\n")
if (!is.null(epias_yuk$yuk_tahmin_plani))
  cat("Tahmin planı olmayan saat:", sum(is.na(epias_yuk$yuk_tahmin_plani)), "\n")

dir.create("data-raw/temiz", showWarnings = FALSE)
saveRDS(epias_yuk, "data-raw/temiz/epias_yuk.rds")
