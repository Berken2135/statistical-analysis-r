
# LAB 6 — Tests for difference of means & proportions
#Chi-square compares observed and expected frequencies under independence, while 
#Fisher’s exact test computes the exact probability of the observed table assuming independence


# 1a) Degree is independent of sex (Z-test + prop.test)
#two oran(proportion) problemi cinsiyete göre değişiyor mu yoksa aynı mı degree alma oranları
# Data: females 220/520, males 165/480
# H0: p_f = p_m   vs   H1: p_f != p_m


x_f <- 220; n_f <- 520
x_m <- 165; n_m <- 480
#Kadın ve erkeklerde degree alan kişi sayısı (x) ve toplam kişi sayısı (n).

p_f <- x_f / n_f
p_m <- x_m / n_m
#Her grubun örnek oranı kadın degree oranı ve erkek degree oranı

# i)two proportion Z-test (manual) proportion olduğu için Z-Test kullanıyoruz mean olsaydı kullanmazdık
p_pool <- (x_f + x_m) / (n_f + n_m)#Pooled proportion,aynı oranmış gibi davranıyoruz ondan birleştiriyoruz
se <- sqrt(p_pool * (1 - p_pool) * (1/n_f + 1/n_m))#se İki oranın farkının “ne kadar oynayabileceğini” ölçer.
z <- (p_f - p_m) / se #Z istatistiği Pay: gözlenen fark Payda: bu farkın beklenen oynaklığı(se)
#Gözlediğim fark, beklenen oynaklığın kaç katı
p_value_1a_z <- 2 * (1 - pnorm(abs(z)))#2 ile çarpıyourz çünkü hem sağa hem sola bakıyoruz
#Two-tailed p-value


z
p_value_1a_z # burda bu 0.010 çıkıyor yani 0.05 ten küçük olduğu için rejection büyükse kabul

cat("\n1a ANSWER (Z-test): p-value =", p_value_1a_z, "\n")

# ii) prop.test
res_1a_prop <- prop.test(x = c(x_f, x_m), n = c(n_f, n_m), correct = FALSE)
res_1a_prop

cat("\n1a ANSWER (prop.test): p-value =", res_1a_prop$p.value, "\n")



# 1b) Education independent of sex (contingency table + chisq.test + fisher.test)
# Create table for sex vs higher education (0/1)
#Chi-square test of independence (+ Fisher’s exact test)

# Table entries:
# Female: degree=220, no=300
# Male:   degree=165, no=315

tabEdu <- matrix(c(220, 300,
                   165, 315),
                 nrow = 2, byrow = TRUE)#row satır sütun column byrow u sor?

rownames(tabEdu) <- c("Female", "Male")
colnames(tabEdu) <- c("Degree_1", "NoDegree_0")
tabEdu

res_1b_chi <- chisq.test(tabEdu, correct = FALSE)
res_1b_fis <- fisher.test(tabEdu)

res_1b_chi
res_1b_fis

cat("\n1b ANSWER (chisq.test):  p-value =", res_1b_chi$p.value, "\n")
cat("1b ANSWER (fisher.test): p-value =", res_1b_fis$p.value, "\n")
#cat sonuçları okunabilir bir şekilde ekrana yazrımaya yarar
#ki-kare test=Chi-square test




#1-c)Education independent of sex
# H0: Sex and education are independent
# H1: Sex and education are not independent
#Chi-square test of independence (+ Fisher’s exact test)

# Contingency table (from 1b)
tabEdu <- matrix(c(220, 300,
                   165, 315),
                 nrow = 2, byrow = TRUE)

rownames(tabEdu) <- c("Female", "Male")
colnames(tabEdu) <- c("Degree_1", "NoDegree_0")

# Chi-square test of independence
res_1c_chi <- chisq.test(tabEdu, correct = FALSE)

# Fisher's exact test
res_1c_fis <- fisher.test(tabEdu)

# Print results
res_1c_chi
res_1c_fis

cat("\n1c ANSWER (chisq.test):  p-value =", res_1c_chi$p.value, "\n")
cat("1c ANSWER (fisher.test): p-value =", res_1c_fis$p.value, "\n")





# 1d) Mean height independent of sex (Z-test using given variances)
# Female: n=520 mean=166 var=100
# Male:   n=480 mean=174 var=121
# H0: mu_f = mu_m  vs  H1: mu_f != mu_m
#Two-sample Z-test (difference of means, variances given)

n_f <- 520; mean_f <- 166; var_f <- 100
n_m <- 480; mean_m <- 174; var_m <- 121

se_1d <- sqrt(var_f/n_f + var_m/n_m)
z_1d <- (mean_m - mean_f) / se_1d#Bu fark, beklenen dalgalanmanın kaç katı
p_value_1d <- 2 * (1 - pnorm(abs(z_1d)))#because it is two-sided 

z_1d
p_value_1d

cat("\n1d ANSWER (Z-test): p-value =", p_value_1d, "\n")



# From here: Questions 2–6 use weight1.csv


# 0) Read CSV + prepare gain variable


df <- read.csv("weight1.csv", sep = ";", header = TRUE)

# gain = after - before
df$gain <- df$Weight_aft - df$Weight_bef

male   <- subset(df, Sex == 0)
female <- subset(df, Sex == 1)



# 2) On average students gain 2kg? (t.test)
# H0: mean(gain)=2 vs H1: !=2
#One-sample t-test


res2 <- t.test(df$gain, mu = 2)
res2
cat("\nQ2 ANSWER: p-value =", res2$p.value, "\n")  



# 3) Proportion >70kg after: female = male?
# Create binary Over70 and contingency table
#Two-proportion test (Chi-square / Fisher)



df$Over70 <- ifelse(df$Weight_aft > 70, 1, 0)#üstündeyse 1 değilse 0
tab70 <- table(Sex = df$Sex, Over70 = df$Over70)#satırlar cinsiyet sutünlar 1,0
tab70

res3_chi <- chisq.test(tab70, correct = FALSE)
res3_fis <- fisher.test(tab70)

res3_chi
res3_fis

cat("\nQ3 ANSWER (chisq):  p-value =", res3_chi$p.value, "\n")
cat("Q3 ANSWER (fisher): p-value =", res3_fis$p.value, "\n")



# 4) On average males are 5cm taller than females? (t.test with mu=5)
# H0: mean(male_height - female_height)=5 vs H1: !=5
#Two-sample t-test (difference in means, mu = 5)

res4 <- t.test(male$Height, female$Height, mu = 5)
res4
cat("\nQ4 ANSWER: p-value =", res4$p.value, "\n")

#I used a two-sample t-test to check whether the mean height difference between
#males and females equals 5 cm.

# 5) 80% of students gain weight? (prop.test)
# Success = (gain > 0)
#tek grup var ondan one-smaple proportion test
#One-sample proportion test


x <- sum(df$gain > 0, na.rm = TRUE)#na.rm eksikleri yoksay,gain kilo alanlar
n <- sum(!is.na(df$gain))#burda almayanları hesaplar toplamı bulmak için

res5 <- prop.test(x = x, n = n, p = 0.80, correct = FALSE)
x; n
res5
cat("\nQ5 ANSWER: p-value =", res5$p.value, "\n")

#I used a one-sample proportion test to check whether the proportion of students
#who gained weight equals 0.8. accepted

# 6) On average male students gain 4kg? (t.test)rejection
#One-sample t-test

#t test varsayılan two sided varyans bilinmediği için t-test
res6 <- t.test(male$gain, mu = 4)#1.cisi erkeklerin kilo artışları,2.cisi ortalama kilo art.4
res6
cat("\nQ6 ANSWER: p-value =", res6$p.value, "\n")

