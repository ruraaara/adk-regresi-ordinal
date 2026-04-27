Mental <- read.table(file = "C:/Users/riza4/Downloads/Mental.txt",header=TRUE)
str(Mental)
#buat visualiasasi data untuk mengetahui karakteristik data

library(VGAM)
library(ggplot2)
library(dplyr)
library(tidyr)


Mental <- read.table(file = "C:/Users/riza4/Downloads/Mental.txt", header=TRUE)

fit <- vglm(impair ~ life + ses, 
            family=cumulative(parallel=TRUE), 
            data=Mental)


life_seq <- seq(min(Mental$life), max(Mental$life), length.out=100)

#SES = 0 (tinggi)
pred_ses0 <- predict(fit, 
                     data.frame(ses=0, life=life_seq), 
                     type="response")

#SES = 1 (rendah)
pred_ses1 <- predict(fit, 
                     data.frame(ses=1, life=life_seq), 
                     type="response")

#Gabung jadi dataframe
df_pred <- rbind(
  data.frame(life=life_seq, ses="SES Tinggi",
             impair1=pred_ses0[,1], impair2=pred_ses0[,2],
             impair3=pred_ses0[,3], impair4=pred_ses0[,4]),
  data.frame(life=life_seq, ses="SES Rendah",
             impair1=pred_ses1[,1], impair2=pred_ses1[,2],
             impair3=pred_ses1[,3], impair4=pred_ses1[,4])
)

df_long <- df_pred %>%
  pivot_longer(cols=c(impair1,impair2,impair3,impair4),
               names_to="kategori",
               values_to="prob") %>%
  mutate(kategori=recode(kategori,
                         "impair1"="Ringan",
                         "impair2"="Sedang",
                         "impair3"="Berat",
                         "impair4"="Sangat Berat"))

ggplot(df_long, aes(x=life, y=prob, color=kategori)) +
  geom_line(size=1) +
  facet_wrap(~ses) +
  labs(title="Predicted Probability Gangguan Mental",
       subtitle="Berdasarkan Kejadian Hidup dan Status Sosial Ekonomi",
       x="Skor Kejadian Hidup", y="Peluang", color="Tingkat Gangguan") +
  theme_minimal()

library(ggplot2)

Mental %>%
  count(ses, impair) %>%
  mutate(ses = factor(ses, labels=c("SES Tinggi","SES Rendah")),
         impair = factor(impair, labels=c("Ringan","Sedang","Berat","Sangat Berat"))) %>%
  ggplot(aes(x=ses, y=impair, fill=n)) +
  geom_tile(color="white", size=1) +
  geom_text(aes(label=n), color="white", size=5, fontface="bold") +
  scale_fill_gradient(low="#4e79a7", high="#e15759") +
  labs(title="Hubungan SES dan Gangguan Mental",
       x="Status Sosial Ekonomi", y="Tingkat Gangguan", fill="Jumlah") +
  theme_minimal()

Mental %>%
  mutate(ses = factor(ses, labels=c("SES Tinggi","SES Rendah")),
         impair = factor(impair, labels=c("Ringan","Sedang","Berat","Sangat Berat"))) %>%
  ggplot(aes(x=ses, fill=impair)) +
  geom_bar(position="fill") +
  scale_y_continuous(labels=scales::percent) +
  scale_fill_manual(values=c("#4e79a7","#f28e2b","#e15759","#76b7b2")) +
  labs(title="Proporsi Gangguan Mental per SES",
       x="Status Sosial Ekonomi", y="Proporsi", fill="Tingkat Gangguan") +
  theme_minimal()

fit <- vglm(impair ~ life + ses,family=cumulative(parallel=TRUE), data=Mental)
summary(fit)
mean(Mental$life)

predict(fit, data.frame(ses=0, life=mean(Mental$life)), type="response")

predict(fit, data.frame(ses=1, life=mean(Mental$life)), type="response")

predict(fit, data.frame(ses=0, life=min(Mental$life)), type="response")

predict(fit, data.frame(ses=0, life=max(Mental$life)), type="response")

predict(fit, data.frame(ses=1, life=min(Mental$life)), type="response")

predict(fit, data.frame(ses=1, life=max(Mental$life)), type="response")
library(MASS)
Mental$impair <- factor(Mental$impair)
fit.polr <- polr(impair ~ life + ses, method = "logistic", data=Mental)
summary(fit.polr)
source("C:/Users/riza4/Downloads/ocAME.R",  encoding="latin1")
ocAME(fit.polr)













