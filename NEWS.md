# PanganStat 0.1.0

## Fitur Awal

- Added food price comparison tools.
- Added correlation and dependency analysis.
- Added lead-lag and network analysis.
- Added price shock detection and early warning.
- Added forecasting and forecast accuracy evaluation.
- Added automated report generation.

## Perbaikan

- Pembacaan tanggal seragam lewat `.baca_tanggal()`: teks non-ISO (misalnya "01/01/2024") kini ditolak dengan pesan jelas dan tidak lagi terbaca sebagai tahun 1.
- Konversi angka seragam lewat `.ke_numerik()`: format Indonesia ("12.500"), kolom factor, dan penanda kosong ("-") ditangani; nilai yang gagal dikonversi memberi peringatan.
- `pangan_forecast()` dan `pangan_forecast_accuracy()` memakai satu implementasi SES/Holt (`.ramal_ses_holt()`) dan satu validasi bersama: `beta = 0` diterima, ramalan dibatasi minimal nol, tanggal duplikat atau tidak terbaca ditolak.
- Tanggal ramalan bulanan akhir bulan benar (31 Jan + 1 bulan = 29 Feb 2024); tanggal ramalan data hari kerja melompati akhir pekan.
- `pangan_forecast_accuracy()` mengembalikan objek berkelas `pangan_forecast_accuracy`.
- `pangan_report()` dan `pangan_forecast_accuracy()` berhenti jika ada komoditas yang tidak ditemukan.
- `pangan_report()` menghitung statistik benar untuk kolom factor.
- `pangan_dependency()` memiliki argumen `min_obs` (default 5, minimal 5).
- `pangan_early_warning()`: argumen `min_sd` mencegah Z-score ekstrem dari seri yang hampir konstan; alasan status "Belum cukup data" akurat.
- `pangan_price_shock()`: observasi yang tidak dapat dihitung perubahannya (termasuk tepat setelah harga hilang) berstatus "Tidak Dapat Dinilai", tidak lagi `NA`.
- `pangan_lead_lag()`: `lag_max` yang terlalu besar memberi peringatan, bukan error tak jelas.
- Pesan galat format tanggal tidak lagi merujuk argumen yang tidak tersedia.
- Definisi ganda helper dibuang (`R/baca_tanggal.R`); setiap helper kini didefinisikan satu kali.

## Batasan

- Korelasi dan lead-lag dihitung pada level harga; seri bertren dapat menghasilkan korelasi palsu.
- Z-score `pangan_price_shock()` dihitung dari seluruh sampel, bukan jendela bergulir.
- Hasil `pangan_early_warning()` sangat bergantung pada `min_sd` dan ambang persentase cadangan ketika harga jarang berubah.