# Üç veride son 28 günün tahmin hataları

Bu dosya `karsilastirma/sonuclar.R` ile üretildi (05.11.2026).

Her veride son 28 gün test edildi. K ve W test öncesindeki günlerle seçildi, her test günü kendisinden önceki bütün günlerle tahmin edildi. Naive tahmin geçen haftanın aynı günü. RMSE verinin biriminde (MW), MAPE ve kapsama oranı yüzde olarak. PSF 0.5, naive tahmin ve EPİAŞ planı tahmin aralığı vermiyor.

| Veri | Test dönemi | Eğitim günü | Testteki tatil günü |
|---|---|---|---|
| Türkiye | 15.09.2026 ile 12.10.2026 | 3910 | 0 |
| Victoria | 03.12.2014 ile 30.12.2014 | 1067 | 2 |
| İngiltere ve Galler | 31.07.2000 ile 27.08.2000 | 56 | 0 |

| Veri | Yöntem | RMSE | MAPE | Kapsama %80 | Kapsama %95 | K | W |
|---|---|---|---|---|---|---|---|
| Türkiye | PSF 0.5 | 2.505 | 4,48 |  |  | 2 | 7 |
| Türkiye | psfplus takvimsiz | 2.423 | 4,18 | 89,0 | 96,4 | 2 | 10 |
| Türkiye | psfplus takvimli | 1.960 | 3,80 | 85,1 | 97,3 | 2 | 10 |
| Türkiye | Naive | 1.779 | 3,77 |  |  |  |  |
| Türkiye | EPİAŞ planı | 917 | 1,88 |  |  |  |  |
| Victoria | PSF 0.5 | 471 | 7,86 |  |  | 3 5 | 3 8 |
| Victoria | psfplus takvimsiz | 502 | 8,10 | 69,6 | 88,2 | 3 | 6 |
| Victoria | psfplus takvimli | 380 | 6,31 | 74,7 | 85,4 | 3 | 3 |
| Victoria | Naive | 527 | 8,87 |  |  |  |  |
| İngiltere ve Galler | PSF 0.5 | 1.885 | 4,45 |  |  | 2 | 2 |
| İngiltere ve Galler | psfplus takvimsiz | 1.057 | 2,68 | 64,9 | 70,0 | 2 | 5 |
| İngiltere ve Galler | psfplus takvimli | 1.057 | 2,68 | 64,9 | 70,0 | 2 | 5 |
| İngiltere ve Galler | Naive | 774 | 2,15 |  |  |  |  |

PSF 0.5 satırları 10 çalıştırmanın ortalaması. K ve W sütunlarında bu çalıştırmalarda seçilen bütün değerler var. Çalıştırmalardaki en küçük ve en büyük hatalar:

- Türkiye: MAPE 4,48 ile 4,48 arasında, RMSE 2.505 ile 2.505 arasında.
- Victoria: MAPE 7,70 ile 7,90 arasında, RMSE 469 ile 472 arasında.
- İngiltere ve Galler: MAPE 4,45 ile 4,45 arasında, RMSE 1.885 ile 1.885 arasında.
