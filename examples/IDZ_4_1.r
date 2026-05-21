#regress

# Руками
y<- c(11.5, 14.16, 24.03, 15.97, 11.78, 16.30, 10.13, 15.54, 12.49, 15.14, 15.2, 18.78, 17.01, 22.76, 9.54, 10.08, 13.09, 18.1, 16.68, 9.86, 12.56, 20.47, 7.86, 15.72, 11.56, 20.92, 15.22, 12.24, 19.17, 14.09, 17.39, 15.23, 13.52, 19.6, 7.93, 14.27, 10.61, 19.6, 22.48, 20.22, 22.32, 11.61, 11.28, 12.59, 18.83, 7.68, 16.98, 19.54, 16.67, 10.27)
x<- c(1, 3, 2, 1, 1, 2, 5, 3, 6, 0, 5, 2, 6, 5, 2, 3, 6, 5, 2, 4, 4, 6, 1, 5, 6, 6, 4, 3, 1, 3, 0, 1, 0, 0, 2, 1, 0, 0, 1, 3, 6, 6, 1, 2, 1, 1, 1, 4, 6, 2)

dat<-data.frame(Y=y,X=x)

#Линейная модель
n<-dim(dat)[1]
x0<-array(1,dim=n)

x<-dat$X
Y<-as.matrix(y)

Xl<-matrix(c(x0,x), nrow=2, ncol=n, byrow=TRUE)
Sl<- Xl%*%t(Xl)

S1l<-solve(Sl)

bhatl<-S1l%*%Xl%*%Y
print(bhatl[1])
print(bhatl[2])

plot(x,y,cex=2)


x1<-c(min(x), max(x))
y1<- bhatl[1]+bhatl[2]*x1
points(x1,y1,"l", col="blue", cex=1)




#если не хотим руками еборить, в приниципе уже не надо хихи ураура
q1<-lm(Y~X, data=dat)
#names(q1)
#q1$"coefficients
q1s<-summary(q1)








#Полиномиальная модель(квадратичная для чмонь)
# 1    1    1
# x1   x2   x3
# x1^2 x2^2 x3^2

X<-matrix(c(x0,x,x^2), nrow = 3, ncol = n, byrow = TRUE)

S<-X%*%t(X)

S1<-solve(S)

bhat<-S1%*%X%*%Y

x2<-x1[1]+c(0:1000)*(x1[2]-x1[1])/1000
y2<-bhat[1]+bhat[2]*x2+bhat[3]*x2*x2

points(x2,y2,"l", col="red", cex=1)


# legend("topleft", legend = c("linear", "quadratic"), col = c("blue", "red"))





# #это если ручками не хотим
q2<-lm(Y~I(X)+I(X^2), data = dat)
q2s<-summary(q2)

B<-q2s$"cov.unscaled"
V<-q2s$sigma^2*B

sig2<-diag(V)

sig21<- diag(1/sqrt(sig2))
CR<-sig21%*%V%*%sig21












res<-Y-t(X)%*%bhat
res1<-q2$residuals #res1 и res это типо одно и то же 
#sum(res1!=res)


min_val <- min(res)
max_val <- max(res)
breaks <- seq(from = min_val, 
              to = ceiling(max_val / 1.9) * 1.9, 
              by = 1.9)

# Строим гистограмму с этими breaks
h<-hist(res, breaks = breaks, probability = TRUE, 
     main = "Histogram with bin width 1.9", 
     xlab = "Values")

# Добавляем нормальную кривую
curve(dnorm(x, mean = mean(res), sd = sd(res)), 
      add = TRUE, col = "red", lwd = 2)


# h <- hist(res, probability=TRUE)
# curve(dnorm(x, mean = mean(res), sd = sd(res)), 
#       add = TRUE, col = "red", lwd = 2)
brk <- h$breaks[-c(2, 8, 9)] #- убрали 2 и 8 разделитель
brk <- c(min(h$breaks), brk[brk > min(h$breaks) & brk < max(h$breaks)], max(h$breaks))
hh <- hist(res, breaks = brk, main = "Histogram with bin width 1.9", 
     xlab = "Values")


#дальше еборим все что у нас было с сложным критерием хи квадрат 



# Тест хи-квадрат на нормальность
brk2 <- hh$breaks  # Границы интервалов
observed <- hh$counts  # Наблюдаемые частоты

# Ожидаемые вероятности для N(mean(res), sd(res))
expected_probs <- diff(pnorm(brk2, mean = mean(res), sd = sd(res)))
expected <- n * expected_probs

# Статистика хи-квадрат
chi2_stat <- sum((observed - expected)^2 / expected)
df <- length(observed) - 2  # df = (число интервалов - 1) - 2 (оценены mean и sd)
p_value <- pchisq(chi2_stat, df, lower.tail = FALSE)

# Критическое значение для alpha = 0.05
critical_value <- qchisq(1 - 0.05, df)

# Вывод результатов
cat("Статистика хи-квадрат:", chi2_stat, "\n")
cat("Критическое значение (alpha=0.05):", critical_value, "\n")
cat("P-значение:", p_value, "\n")

# Проверка гипотезы
if (chi2_stat > critical_value) {
  cat("Отвергаем H0: остатки не нормальны (на уровне значимости 0.05)\n")
} else {
  cat("Не отвергаем H0: остатки нормальны (на уровне значимости 0.05)\n")
}











#это вариант магистрапроверяла, совпало в итоге только критическое значение, что же это значит....
res<-Y-t(X)%*%bhat
res1<-q2$residuals #res1 и res это типо одно и то же 
#sum(res1!=res)


min_val <- min(res)
max_val <- max(res)
breaks <- seq(from = min_val, 
              to = max_val + 1.5, 
              by = 1.5)

# Строим гистограмму с этими breaks
h<-hist(res, breaks = breaks, probability = TRUE, 
     main = "Histogram with bin width 1.9", 
     xlab = "Values")

# Добавляем нормальную кривую
curve(dnorm(x, mean = mean(res), sd = sd(res)), 
      add = TRUE, col = "red", lwd = 2)


# h <- hist(res, probability=TRUE)
# curve(dnorm(x, mean = mean(res), sd = sd(res)), 
#       add = TRUE, col = "red", lwd = 2)
brk <- h$breaks[-c(2, 7)] #- убрали 2 и 8 разделитель
brk <- c(min(h$breaks), brk[brk > min(h$breaks) & brk < max(h$breaks)], max(h$breaks))
hh <- hist(res, breaks = brk, main = "Histogram with bin width 1.9", 
     xlab = "Values")


#дальше еборим все что у нас было с сложным критерием хи квадрат 



# Тест хи-квадрат на нормальность
brk2 <- h$breaks  # Границы интервалов
observed <- h$counts  # Наблюдаемые частоты

# Ожидаемые вероятности для N(mean(res), sd(res))
expected_probs <- diff(pnorm(brk2, mean = mean(res), sd = sd(res)))
expected <- n * expected_probs

# Статистика хи-квадрат
chi2_stat <- sum((observed - expected)^2 / expected)
df <- length(observed) - 2  # df = (число интервалов - 1) - 2 (оценены mean и sd)
p_value <- pchisq(chi2_stat, df, lower.tail = FALSE)

# Критическое значение для alpha = 0.05
critical_value <- qchisq(1 - 0.2, df)

# Вывод результатов
cat("Статистика хи-квадрат:", chi2_stat, "\n")
cat("Критическое значение (alpha=0.05):", critical_value, "\n")
cat("P-значение:", p_value, "\n")

# Проверка гипотезы
if (chi2_stat > critical_value) {
  cat("Отвергаем H0: остатки не нормальны (на уровне значимости 0.05)\n")
} else {
  cat("Не отвергаем H0: остатки нормальны (на уровне значимости 0.05)\n")
}

























#4
q2int<-confint(q2, level = 0.95)


#5

q0<-lm(Y~1)
lin.a<-anova(q1,q2)
ind.a<-anova(q0,q1)
t.aov<-rbind(lin.a[2,], ind.a[2,]) # Pr(>F)
SSE<-t.aov$RSS
DfR<-t.aov$Res.Df
SSH<-t.aov$"Sum of Sq"
Df<-t.aov$Df 
SSE.m<-SSE/DfR
SSH.m<-SSH/Df

#ну а тут хз, не понимаю
# (1) Проверка линейности: H0: зависимость линейна (β₃ = 0)
test_linearity <- anova(q1, q2)
p_linearity <- test_linearity$`Pr(>F)`[2]

# (2) Проверка независимости: H0: Y не зависит от X (β₂ = 0)
test_independence <- anova(q0, q1)
p_independence <- test_independence$`Pr(>F)`[2]

# Вывод результатов
cat("Проверка линейности (p-value):", p_linearity, "\n")
if (p_linearity > 0.05) {
  cat("Вывод: зависимость линейна (не отвергаем H0)\n")
} else {
  cat("Вывод: зависимость нелинейна (отвергаем H0)\n")
}

cat("\nПроверка независимости (p-value):", p_independence, "\n")
if (p_independence < 0.05) {
  cat("Вывод: Y зависит от X (отвергаем H0)\n")
} else {
  cat("Вывод: Y не зависит от X (не отвергаем H0)\n")
}

qf(0.95, df1=2, df2=47)


# Рассчитываем AIC для линейной и квадратичной модели
aic_q0 <- AIC(q0)
aic_q1 <- AIC(q1)
aic_q2 <- AIC(q2)

# Рассчитываем BIC для линейной и квадратичной модели
bic_q0 <- BIC(q0)
bic_q1 <- BIC(q1)
bic_q2 <- BIC(q2)

# Выводим результаты
cat("AIC для не зав от х модели:", aic_q0, "\n")

cat("AIC для линейной модели:", aic_q1, "\n")
cat("AIC для квадратичной модели:", aic_q2, "\n")
cat("BIC для не зав от х модели:", bic_q0, "\n")

cat("BIC для линейной модели:", bic_q1, "\n")
cat("BIC для квадратичной модели:", bic_q2, "\n")

#одно и то же, просто еще доп. значения


AIC_results <- AIC(Model_0, Model_1, Model_2)
BIC_results <- BIC(Model_0, Model_1, Model_2)

# Логарифмы правдоподобия
logLik_values <- c(logLik(Model_0), logLik(Model_1), logLik(Model_2))

# Вывод результатов
print("AIC сравнение:")
print(AIC_results)

print("BIC сравнение:")
print(BIC_results)

print("Логарифмы правдоподобия:")
print(logLik_values)

