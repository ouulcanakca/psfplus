# PSF 0.5 ve psfplus karşılaştırması

Bu tablo `karsilastirma/onceki_sonraki.R` ile üretildi (17.10.2026).

| Senaryo | PSF 0.5 | psfplus |
|---|---|---|
| A3. Seride tek eksik değer (nottem, 5. ay) | Hata: more cluster centers than distinct data points. | Çalışıyor, uyarı: 1 missing values in 1 cycles (1). These cycles were dropped. Eğitimde 19 döngü kaldı. |
| A5. 30 farklı seed ile 30 çalıştırma (nottem, psfplus seed = NULL) | 11 farklı tahmin, seçilen k: 2 3 4 6 7, aynı ay için en büyük fark 9.3 derece F | 1 farklı tahmin, seçilen k: 3, aynı ay için en büyük fark 0 derece F |
| A7. Uzunluk döngünün katı değil (30 değer, döngü 12) | Time series length is not multiple of 12 . Cutting last 6 values! Modeldeki en büyük değer 2, en yeni değerler atıldı. | Time series length is not multiple of 12 . Cutting first 6 values! Modeldeki en büyük değer 3, en yeni değerler duruyor. |
| A8. İki sütunlu tablo (saat, tuketim), döngü 12 | 4 döngü, iki sütun alt alta birleşti. Uyarı yok. | 2 döngü, sadece tuketim sütunu kullanıldı (en küçük 101, en büyük 124). |
| A9. Frekansı 12 olan ts, cycle = 24 | Kullanılan döngü 12, kullanıcının değeri yok sayıldı. | Kullanılan döngü 24. |
| Değerlendirme (nottem, son 3 yıl) | Değerlendirme fonksiyonu yok. Dışa açık fonksiyonlar: psf. | evaluate(): PSF RMSE 2.16, MAPE %3.56. Önceki yıl tahmini RMSE 2.95, MAPE %4.63. |
