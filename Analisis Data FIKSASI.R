##INSTALL DAN LOAD PACKAGES
install.packages(c("readxl","car","lmtest","sandwich","psych","ggplot2","gridExtra"))
library(readxl)
library(car)
library(lmtest)
library(sandwich)
library(psych)
library(ggplot2)
library(gridExtra)


##INPUT DATA
df<-read_excel("C:/Users/bdstd/Downloads/data laporan aja.xlsx")
str(df)
colnames(df)<-c("No","Tanggal","Y","X1","X2","D1")
df

##STATISTIKA DESKRIPTIF
describe(df[,c("Y","X1","X2","D1")])
table(df$D1)
prop.table(table(df$D1))

##VISUALISASI DATA
#Boxplot
p_box_y <- ggplot(df, aes(y = Y / 1e6)) +
  geom_boxplot(fill = "#3498db", alpha = 0.7, outlier.color = "red", outlier.size = 3) +
  labs(title = "Pendapatan Harian (Y)", y = "Juta Rp") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 10, hjust = 0.5))

p_box_x1 <- ggplot(df, aes(y = X1)) +
  geom_boxplot(fill = "#2ecc71", alpha = 0.7, outlier.color = "red", outlier.size = 3) +
  labs(title = "Tingkat Okupansi (X1)", y = "Persentase (%)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 10, hjust = 0.5))

p_box_x2 <- ggplot(df, aes(y = X2)) +
  geom_boxplot(fill = "#f1c40f", alpha = 0.7) +
  labs(title = "Frekuensi KA (X2)", y = "Perjalanan/Hari") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 10, hjust = 0.5))

p_box_d1 <- ggplot(df, aes(y = D1)) +
  geom_boxplot(fill = "#e74c3c", alpha = 0.7) +
  labs(title = "Dummy Weekend (D1)", y = "Kode Kategori (0/1)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 10, hjust = 0.5))
grid.arrange(p_box_y, p_box_x1, p_box_x2, p_box_d1, ncol = 2, nrow = 2)
#Scatter Plot Sebaran
ggplot(df, aes(x = X1, y = Y / 1e6, color = as.factor(D1))) +
  geom_point(alpha = 0.8, size = 2.5) +
  scale_color_manual(values = c("0" = "#2c3e50", "1" = "#e74c3c"), 
                     labels = c("Hari Kerja (0)", "Akhir Pekan (1)")) +
  labs(title = "Sebaran Data Harian: Okupansi vs Pendapatan Harian",
       x = "Tingkat Okupansi (%)",
       y = "Pendapatan Harian (Juta Rp)",
       color = "Kategori Hari") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))


##SPESIFIKASI MODEL
#Model Awal
model <- lm(Y ~ X1 + X2 + D1, data = df)
summary(model)
#Model Setelah Variabel X2 Dikeluarkan
model2 <- lm(Y ~ X1 + D1, data = df)
summary(model2)

##PENGUJIAN ASUMSI NON MULTIKOLINIERITAS
vif(model2)

##PENGUJIAN ASUMSI NORMALITAS SISAAN
res<-residuals(model2)
shapiro.test(res)
#Pendeteksian Outlier
std_res<-rstudent(model2)
outliers<-which(abs(std_res)>2.5)
cat("Baris data yang terdeteksi sebagai outlier berdasarkan kriteria |Studentized Residual| > 2.5:\n")
print(outliers)
#Penanganan Outlier
df_clean<-df[-outliers,]
#Model Setelah Outlier Dihapus
model_clean<-lm(Y~X1+D1,data=df_clean)
#Pengujian Asumsi Normalitas Sisaan Setelah Outlier Dihapus
res_clean<-residuals(model_clean)
print(res_clean)
shapiro.test(res_clean)

##PENGUJIAN ASUMSI HOMOSKEDASTISITAS
bptest(model_clean)

##PENGUJIAN ASUMSI NON AUTOKORELASI
dwtest(model_clean)

#Penanganan Adanya Autokorelasi dengan HAC Newey-West
coeftest(model_clean,vcov=vcovHAC(model_clean))

##SUMMARY MODEL AKHIR
summary(model_clean)

