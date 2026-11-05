# k-means'in C sürümü: süre karşılaştırması

Bu dosya `karsilastirma/c_hiz.R` ile üretildi (05.11.2026). R version 4.6.1 (2026-06-24 ucrt), 8 mantıksal çekirdek.

Türkiye verisi (3.938 gün, saatlik), takvimli model. Süreler saniye, her durum iki tur çalıştırıldı ve kısa olan süre yazıldı. Hızlanma, stats::kmeans() süresinin o satırdaki süreye oranı.

| k-means | psf() | evaluate() | psf() hızlanma | evaluate() hızlanma | Sonuç stats::kmeans() ile |
|---|---|---|---|---|---|
| stats::kmeans (Fortran) | 29,4 | 40,3 | 1,0 | 1,0 | Aynı |
| C, 1 iş parçacığı | 21,7 | 35,0 | 1,4 | 1,2 | Aynı |
| C, 4 iş parçacığı (varsayılan) | 11,7 | 16,0 | 2,5 | 2,5 | Aynı |
| C, 8 iş parçacığı | 8,9 | 12,3 | 3,3 | 3,3 | Aynı |

Seçilen K = 2, W = 10. evaluate() MAPE yüzde 3,80, yüzde 80 aralığın kapsaması yüzde 85,1.
