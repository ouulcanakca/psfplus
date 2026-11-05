# psfplus

`psfplus`, CRAN'daki PSF 0.5 paketinin (Bokde, Asencio-Cortés ve Martínez-Álvarez, GPL ≥ 2) üzerine kuruldu. Repo, PSF'nin CRAN aynasındaki (github.com/cran/PSF) sürüm geçmişini de içeriyor. İlk altı commit PSF'nin 0.1 ile 0.5 arasındaki sürümleri, sonrakiler bu projenin değişiklikleri.

Amaç PSF'yi eksik değerli veride çalıştırmak, tahmin aralığı ve takvim bilgisi eklemek ve tahminleri ölçen bir fonksiyon yazmak.

## Kurulum

Paket klasöründe önce paket dosyası oluşturulur, sonra bu dosyadan kurulur:

```r
devtools::build()   # bir üst klasöre psfplus_0.0.0.9000.tar.gz dosyasını yazar
install.packages("../psfplus_0.0.0.9000.tar.gz", repos = NULL, type = "source")
```

Bu branch'te (`c-kmeans`) k-means C ile yazıldığı için paket derlenen kod içeriyor. Windows'ta kaynaktan kurmak için Rtools gerekir. `repos = NULL` ile bağımlılıklar kurulmaz, bu yüzden data.table paketinin önceden kurulu olması gerekir. cluster ve parallel paketleri R ile birlikte gelir.

Kontrol için:

```r
options(buildtools.check = function(action) TRUE)
devtools::check()
```

## PSF 0.5'e göre değişiklikler

| Girdi | PSF 0.5 | psfplus |
|---|---|---|
| `nottem`, 5. değer `NA` | Hata veriyor: "more cluster centers than distinct data points" | Model kuruluyor. `na_action = "drop"` eksik değerli döngüyü çıkarır, `"interpolate"` eksik değeri komşu değerlerden doldurur. İkisi de uyarı verir |
| 30 değer, `cycle = 12` | Son 6 değer, yani en yeni veri atılıyor | İlk 6 değer, yani en eski veri atılıyor |
| İki sütunlu tablo (`saat`, `tuketim`) | İki sütun alt alta tek seri yapılıyor, uyarı yok | `value_col` ile seçilen sütun kullanılıyor. Seçilmezse son sayısal sütun alınıyor ve uyarı veriliyor |
| Frekansı 12 olan `ts`, `cycle = 24` | `cycle` 12 alınıyor, kullanıcının değeri yok sayılıyor | `cycle` 24 alınıyor |
| Tahminleri geçmiş günlerde ölçmek | Fonksiyon yok | `evaluate()` |

Aynı örneklerin iki paketle çalıştırılmış hali `karsilastirma/ozet.md` dosyasında, script'i `karsilastirma/onceki_sonraki.R`.

## Yeni özellikler

| Özellik | Nasıl çalışıyor? | Argüman ya da fonksiyon |
|---|---|---|
| Pencere boyutu (W) seçimi | Her aday W ile son 28 gün tek tek, o güne kadarki veriyle tahmin ediliyor. Ortalama mutlak hatası en küçük olan W seçiliyor. PSF 0.5 sadece son güne bakıyordu (`w_test_days = 1`) | `psf(w_test_days = 28)`, sonuç `p$w_errors` |
| Tahmin aralığı | Her saat için eşleşen günlerin kantilleri. 5'ten az eşleşen gün varsa tahmine son günlerin hatalarının kantilleri ekleniyor | `predict(level = c(80, 95), min_neighbors = 5)` |
| Takvim bilgisi | Her gün hafta içi, cumartesi, pazar ya da tatil. Ortalamaya sadece tahmin edilen günle aynı tipteki günler giriyor. Aynı tipte gün yoksa hepsi kullanılıyor | `psf(dates = , holidays = )`, `day_type()`, `tr_holidays` |
| Değerlendirme | Son günler o güne kadarki veriyle tahmin ediliyor. RMSE, MAPE, naive tahminle kıyas ve aralıkların kapsama oranı | `evaluate()` |

`tr_holidays`, Türkiye'nin 2016 ile 2026 arasındaki resmî tatilleri ve dini bayramları. Arifeler `half_day = TRUE` ile işaretli. Veriyi `data-raw/tr_holidays.R` hazırlıyor.

```r
library(psfplus)
p <- psf(nottem)
p$w_errors                                  # her W'nin son 10 yıldaki hatası
predict(p, n.ahead = 12)                    # nokta tahmin
predict(p, n.ahead = 12, level = c(80, 95)) # tahmin aralıklarıyla
plot(p, predict(p, n.ahead = 12, level = c(80, 95)))

# son 3 döngüyü (nottem için 3 yıl) tahmin edip RMSE, MAPE ve kapsama oranını hesaplar
evaluate(nottem, test_days = 3, naive_lag = 1)

# saatlik EPİAŞ verisi, takvim bilgisiyle
epias <- readRDS("data-raw/temiz/epias_yuk.rds")
p_tr <- psf(epias$yuk, cycle = 24, dates = epias$tarih, holidays = tr_holidays$date)
predict(p_tr, n.ahead = 24, level = c(80, 95))
evaluate(epias$yuk, cycle = 24, dates = epias$tarih, holidays = tr_holidays$date)
```

## C ile k-means

Algoritmanın en yavaş adımı k-means. Türkiye verisinde takvimli `psf()` süresinin yüzde 88'i k-means'te geçiyordu. Bu branch'te k-means'in Hartigan-Wong algoritması ve 100 başlangıçlık döngüsü C ile yazıldı (`src/kmeans.c`). Başlangıçlar aynı anda birden fazla çekirdekte çalışıyor. Başlangıç merkezleri `stats::kmeans()` ile aynı şekilde seçildiği ve en iyi başlangıç aynı kurala göre tutulduğu için kümeler değişmiyor.

| Ayar | Ne yapıyor |
|---|---|
| `options(psfplus.threads = 4)` | k-means başlangıçlarının çalıştığı iş parçacığı sayısı. Varsayılanı çekirdek sayısının yarısı |
| `options(psfplus.use_c = FALSE)` | C yerine `stats::kmeans()` kullanılır |

Süre karşılaştırmasının script'i `karsilastirma/c_hiz.R`, sonuçları `karsilastirma/c_hiz.md` dosyasında.

## Veriler

`data-raw/` klasöründeki script'ler verileri hazırlar, her günün eksiksiz olduğunu kontrol eder ve sonucu `data-raw/temiz/` klasörüne kaydeder. Script'ler paket klasöründe çalıştırılır.

| Script | Veri | Çıktı |
|---|---|---|
| `data-raw/vic_elec.R` | Avustralya, Victoria, yarım saatlik, 2012 ile 2014 (tsibbledata) | `vic_elec_yuk.rds`, 1.095 gün |
| `data-raw/taylor.R` | İngiltere ve Galler, yarım saatlik, Haziran ile Ağustos 2000 (forecast) | `taylor_yuk.rds`, 84 gün |
| `data-raw/epias.R` | Türkiye, saatlik tüketim ve EPİAŞ Yük Tahmin Planı, 1 Ocak 2016 ile 12 Ekim 2026 | `epias_yuk.rds`, 3.938 gün |
| `data-raw/tr_holidays.R` | Türkiye'nin resmî tatilleri ve dini bayramları, 2016 ile 2026 | Paket verisi `data/tr_holidays.rda`, 184 gün |

EPİAŞ verisi iki adımda hazırlanıyor. `data-raw/epias_indir.R` ham veriyi indirip `data-raw/epias_ham.rds` dosyasına kaydeder. Servis giriş istediği için kullanıcı adını ve şifreyi konsoldan sorar ve hiçbir yere kaydetmez. `data-raw/epias.R` ham veriyi temizler, ham dosya yoksa önce indirme script'ini çalıştırır. Veriyi güncellemek için:

```r
source("data-raw/epias_indir.R")
source("data-raw/epias.R")
```

## Karşılaştırma

`karsilastirma/sonuclar.R` her veride son 28 günü test eder. PSF 0.5, takvimsiz ve takvimli psfplus, naive tahmin (geçen haftanın aynı günü) ve Türkiye için EPİAŞ Yük Tahmin Planı karşılaştırılır. K ve W test öncesindeki günlerle seçilir, her test günü kendisinden önceki bütün günlerle tahmin edilir. PSF 0.5'in sonucu çalıştırmadan çalıştırmaya değişebildiği için on çalıştırmanın ortalaması alınır. Script yaklaşık 15 dakika sürer, PSF paketi kurulu değilse kurar.

```r
source("karsilastirma/sonuclar.R")
```

MAPE (%):

| Yöntem | Türkiye | Victoria | İngiltere ve Galler |
|---|---|---|---|
| PSF 0.5 | 4,48 | 7,86 | 4,45 |
| psfplus takvimsiz | 4,18 | 8,10 | 2,68 |
| psfplus takvimli | 3,80 | 6,31 | 2,68 |
| Naive | 3,77 | 8,87 | 2,15 |
| EPİAŞ planı | 1,88 | | |

RMSE ve tahmin aralıklarının kapsama oranı `karsilastirma/sonuclar.md` dosyasında. Makaledeki Sonuçlar bölümü script'in kaydettiği CSV dosyalarından okunur.

## Makale

Makale rjtools ile `makale/psfplus.Rmd` dosyasında yazılıyor, kaynakça `makale/RJreferences.bib`. HTML ve PDF için:

```r
source("makale/derle.R")
```

## Kaynak

Bokde, N., Asencio-Cortés, G., Martínez-Álvarez, F. ve Kulat, K. (2017). PSF: Introduction to R Package for Pattern Sequence Based Forecasting Algorithm. The R Journal, 9(1). https://doi.org/10.32614/RJ-2017-021
