# psfplus

`psfplus`, CRAN'daki PSF 0.5 paketinin (Bokde, Asencio-Cortés ve Martínez-Álvarez, GPL ≥ 2) üzerine kuruldu. Repo, PSF'nin CRAN aynasındaki (github.com/cran/PSF) sürüm geçmişini de içeriyor. İlk altı commit PSF'nin 0.1 ile 0.5 arasındaki sürümleri, sonrakiler bu projenin değişiklikleri.

Amaç PSF'yi eksik değerli veride çalıştırmak, aynı veriyle her çalıştırmada aynı tahmini vermesini sağlamak, tahmin aralığı ve takvim bilgisi eklemek ve tahminleri ölçen bir fonksiyon yazmak.

## Kurulum

Paket klasöründe:

```r
devtools::install()
```

Kontrol için (Rtools gerekmez, paket derlenen kod içermiyor):

```r
options(buildtools.check = function(action) TRUE)
devtools::check()
```

## PSF 0.5'e göre değişiklikler

| Girdi | PSF 0.5 | psfplus |
|---|---|---|
| `nottem`, 5. değer `NA` | Hata veriyor: "more cluster centers than distinct data points" | Model kuruluyor. `na_action = "drop"` eksik değerli döngüyü çıkarır, `"interpolate"` eksik değeri komşu değerlerden doldurur. İkisi de uyarı verir |
| `nottem`, 30 kez çalıştırma | 11 farklı tahmin. kmeans tek başlangıçla çalışıyor, seçilen k 2 ile 7 arasında değişiyor | Hep aynı tahmin. kmeans 25 başlangıçla çalışıyor ve en iyi çözüm alınıyor (`nstart = 25`) |
| 30 değer, `cycle = 12` | Son 6 değer, yani en yeni veri atılıyor | İlk 6 değer, yani en eski veri atılıyor |
| İki sütunlu tablo (`saat`, `tuketim`) | İki sütun alt alta tek seri yapılıyor, uyarı yok | `value_col` ile seçilen sütun kullanılıyor. Seçilmezse son sayısal sütun alınıyor ve uyarı veriliyor |
| Frekansı 12 olan `ts`, `cycle = 24` | `cycle` 12 alınıyor, kullanıcının değeri yok sayılıyor | `cycle` 24 alınıyor |
| Tahminleri geçmiş günlerde ölçmek | Fonksiyon yok | `evaluate()` |

Aynı örneklerin iki paketle çalıştırılmış hali `karsilastirma/ozet.md` dosyasında, betiği `karsilastirma/onceki_sonraki.R`.

```r
library(psfplus)
p <- psf(nottem)
predict(p, n.ahead = 12)

# son 3 döngüyü (nottem için 3 yıl) tahmin edip RMSE ve MAPE hesaplar
evaluate(nottem, test_days = 3, naive_lag = 1)
```

## Veriler

`data-raw/` klasöründeki script'ler verileri hazırlar, her günün eksiksiz olduğunu kontrol eder ve sonucu `data-raw/temiz/` klasörüne kaydeder. Script'ler paket klasöründe çalıştırılır.

| Script | Veri | Çıktı |
|---|---|---|
| `data-raw/vic_elec.R` | Avustralya, Victoria, yarım saatlik, 2012 ile 2014 (tsibbledata) | `vic_elec_yuk.rds`, 1.095 gün |
| `data-raw/taylor.R` | İngiltere ve Galler, yarım saatlik, Haziran ile Ağustos 2000 (forecast) | `taylor_yuk.rds`, 84 gün |
| `data-raw/epias.R` | Türkiye, saatlik tüketim ve EPİAŞ Yük Tahmin Planı, 1 Ocak 2016 ile 12 Ekim 2026 | `epias_yuk.rds`, 3.938 gün |

EPİAŞ verisi iki adımda hazırlanıyor. `data-raw/epias_indir.R` ham veriyi indirip `data-raw/epias_ham.rds` dosyasına kaydeder. Servis giriş istediği için kullanıcı adını ve şifreyi konsoldan sorar ve hiçbir yere kaydetmez. `data-raw/epias.R` ham veriyi temizler, ham dosya yoksa önce indirme script'ini çalıştırır. Veriyi güncellemek için:

```r
source("data-raw/epias_indir.R")
source("data-raw/epias.R")
```

## Makale

Makale rjtools ile `makale/psfplus.Rmd` dosyasında yazılıyor, kaynakça `makale/RJreferences.bib`. HTML ve PDF için:

```r
source("makale/derle.R")
```

## Kaynak

Bokde, N., Asencio-Cortés, G., Martínez-Álvarez, F. ve Kulat, K. (2017). PSF: Introduction to R Package for Pattern Sequence Based Forecasting Algorithm. The R Journal, 9(1). https://doi.org/10.32614/RJ-2017-021
