library(dplyr)
library(ggplot2)

ozet <- read.csv("fisler_ozet.csv")
kalemler <- read.csv("fisler_kalemler.csv")

cat("--- DONUT MODELİ DENETİM ÖZETİ ---\n")
cat("Toplam Fiş:", nrow(ozet), "\n")
cat("Doğrulanan (True):", sum(ozet$math_valid == "True"), "\n")
cat("Sapma Olan (False):", sum(ozet$math_valid == "False"), "\n\n")

ozet <- ozet %>%
  mutate(
      diff = reported_total - calculated_sum,
          status = ifelse(math_valid == "True", "Doğrulandı", "Sapma Var")
            )

            Q1 <- quantile(kalemler$unit_price, 0.25, na.rm = TRUE)
            Q3 <- quantile(kalemler$unit_price, 0.75, na.rm = TRUE)
            IQR_val <- Q3 - Q1
            ust_sinir <- Q3 + 1.5 * IQR_val

            ortalama_fiyat <- mean(kalemler$unit_price, na.rm = TRUE)
            sd_fiyat <- sd(kalemler$unit_price, na.rm = TRUE)

            kalemler <- kalemler %>%
              mutate(
                  z_score = (unit_price - ortalama_fiyat) / sd_fiyat,
                      is_anomaly = unit_price > ust_sinir | abs(z_score) > 2
                        )

                        cat("--- ANOMALİ (AYKIRI FİYAT) TESPİTİ ---\n")
                        cat("IQR Üst Sınırı:", round(ust_sinir, 2), "\n")
                        cat("Tespit Edilen Aykırı Ürün Sayısı:", sum(kalemler$is_anomaly, na.rm = TRUE), "\n\n")

                        p1 <- ggplot(ozet, aes(x = status, fill = status)) +
                          geom_bar(width = 0.5) +
                            scale_fill_manual(values = c("Doğrulandı" = "#2ecc71", "Sapma Var" = "#e74c3c")) +
                              labs(title = "Donut Modeli Fiş Doğrulama Performansı (n = 50)", x = "Denetim Durumu", y = "Fiş Sayısı") +
                                theme_minimal() + theme(legend.position = "none")

                                p2 <- ggplot(kalemler, aes(x = receipt_id, y = unit_price, color = is_anomaly)) +
                                  geom_point(size = 3, alpha = 0.8) +
                                    geom_hline(yintercept = ust_sinir, linetype = "dashed", color = "red") +
                                      scale_color_manual(values = c("FALSE" = "#3498db", "TRUE" = "#e67e22"), labels = c("Normal", "Anomali")) +
                                        labs(title = "Ürün Kalemleri Birim Fiyat Dağılımı ve Anomali Tespiti", x = "Fiş ID", y = "Birim Fiyat", color = "Durum") +
                                          theme_minimal()

                                          ggsave("dogrulama_grafigi.png", p1, width = 8, height = 4.5, dpi = 150)
                                          ggsave("anomali_grafigi.png", p2, width = 8, height = 4.5, dpi = 150)
                                          
