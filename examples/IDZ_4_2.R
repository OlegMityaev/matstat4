n <- 45
alpha <- 0.05
h <- 1.8

Y <- c(18.32, 19.76, 18.48, 28.13, 27.77, 28.08, 15.13, 15.26, 12.18, 17.33, 17.73, 14.62, 23.22, 22.86, 23.57, 10.74, 13.46, 12.07, 28.36, 30.92, 29.18, 27.82, 29.69, 29.71, 16.25, 14.03, 14.82, 16.69, 18.93, 22.00, 26.85, 29.72, 25.78, 19.26, 21.11, 18.18, 30.85, 31.64, 34.79, 14.76, 14.04, 16.57, 19.92, 18.91, 18.73)


A <- c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3)

B <- c(1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5, 5, 5, 1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5, 5, 5, 1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5, 5, 5)











# 1 задание

dat <- data.frame(Y = Y, A = A, B = B)
dat <- dat[order(dat$A),]
dat <- dat[order(dat$B),]
dat$Af <- as.factor(A)
dat$Bf <- as.factor(B)

#здесь значения для свободных параметров
q <- lm(Y ~ as.factor(A)*as.factor(B), data = dat) # эквивалентны q <- lm(Y ~ as.factor(A) + as.factor(B) + as.factor(A):as.factor(B), data=dat)
#anova(q)
#более информативный вывод про наши свободные параметры(коэффициенты)
qs <- summary(q)
# берем только информацию о коэффициентах
qc <- qs$coefficients



d1 <- 3 # узнать можно sort(unique(dat$A)) # уровень для A
d2 <- 5 # уровень для B

dat$ow <- paste0(dat$A, ":", dat$B) #смотрим как соотносятся значения из A и B
ow.levels <- levels(as.factor(dat$ow))
n.levels <- length(ow.levels)

n < length(Y)
XM <- matrix(0, nrow = n.levels, ncol = n) # индикаторная матрица
for (i in 1:n.levels){
	(dat$ow == ow.levels[i])
	XM[i, (dat$ow == ow.levels[i])] <- 1
}
YM <- as.matrix(dat$Y)


S <- XM %*% t(XM)
S1 <- solve(S)
bhat <- S1 %*% XM %*% YM # оценка параметров

SSE <- sum((YM - t(XM) %*% bhat)^2) #сумма квадратов остатков
s2 <- SSE /(n - d1*d2) #несмещенная оценка дисперсии # qs$sigma^2 то же самое, но короче и без матриц














## задание 2

#запуталась, проде это при фиксированных А
# А = 1 при разных В
y1 <- as.numeric(c(qc[1], qc[1]+qc[4], qc[1]+qc[5], qc[1]+qc[6], qc[1]+qc[7]))
# А = 2 при разных В
y2 <- as.numeric(c(qc[1]+qc[2], qc[1]+qc[2]+qc[4]+qc[8], qc[1]+qc[2]+qc[5]+qc[10], qc[1]+qc[2]+qc[6]+qc[12], qc[1]+qc[2]+qc[7]+qc[14]))
# А = 3 при разных В
y3 <- as.numeric(c(qc[1]+qc[3], qc[1]+qc[3]+qc[4]+qc[9], qc[1]+qc[3]+qc[5]+qc[11], qc[1]+qc[3]+qc[6]+qc[13], qc[1]+qc[3]+qc[7]+qc[15]))



#А вот это при фиксированных B, вот теперь вроде как меня и просят.....
#ну можно было бы просто по индексам обратиться к тем, которые я определила, но я не ищу легких путей
levels(as.factor(A))
x <- c(1:d1)
# B = 1 при разных A
y1 <- as.numeric(c(qc[1], qc[1]+qc[2], qc[1]+qc[3]))
# B = 2 при разных A
y2 <- as.numeric(c(qc[1]+qc[4], qc[1]+qc[4]+qc[2]+qc[8], qc[1]+qc[4]+qc[3]+qc[9]))
# B = 3 при разных A
y3 <- as.numeric(c(qc[1]+qc[5], qc[1]+qc[5]+qc[2]+qc[10], qc[1]+qc[5]+qc[3]+qc[11]))
# B = 4 при разных A
y4 <- as.numeric(c(qc[1]+qc[6], qc[1]+qc[6]+qc[2]+qc[12], qc[1]+qc[6]+qc[3]+qc[13]))
# B = 5 при разных A
y5 <- as.numeric(c(qc[1]+qc[7], qc[1]+qc[7]+qc[2]+qc[14], qc[1]+qc[7]+qc[3]+qc[15]))


ylim <- c(min(c(y1, y2, y3, y4, y5)), max(c(y1, y2, y3, y4, y5)))

plot(x, y1, "l", col = "red", ylim = ylim, lwd = 2, xlab = "Уровни фактора А", ylab = "Мат. ожидание Y")
points(x, y2, "l", col = "blue", lwd = 2)
points(x, y3, "l", col = "green", lwd = 2)
points(x, y4, "l", col = "orange", lwd = 2)
points(x, y5, "l", col = "purple", lwd = 2)

points(x, y1, col = "red", pch = 19, cex = 1)
points(x, y2, col = "blue", pch = 19, cex = 1)
points(x, y3, col = "green", pch = 19, cex = 1)
points(x, y4, col = "orange", pch = 19, cex = 1)
points(x, y5, col = "purple", pch = 19, cex = 1)

legend("topright", legend = c("B = 1", "B = 2", "B = 3", "B = 4", "B = 5"), col = c("red", "blue", "green", "orange", "purple"), lwd = 3, cex = 1.25)

#ну вроде пересекаются, при этом другая проверка с anova(q) показывает маленькие варианты (< 0.05) -> взаимодействие статистически значимо, ну значит точно есть взаимодействие, модель неаддитивна



















# задание 3 (хуита, что-то не так, не могу понять что именно, либо шаг хуевый, либо малов ебанат и просто так дал шаг, в принципе у магистров смотрела не так уж и плохо но не проверяла, так одним глазком, поэтому бросаю эту хуйню и иду дальше)

res <- q$residuals

xx <- min(res) + c(0:1000)*(max(res) - min(res))/1000
yy <- dnorm(xx, 0, sqrt(s2))


#начинается ебатория, предполагаю надо строить гистограмму с шагом.... ну щас подумаем бл сука заебал пропускать номера и даже не комментирует же бл сукааааа
min_val <- min(res)
max_val <- max(res)
brks <- seq(from = min_val, to = ceiling(max_val / h) * h, by = h)
hh <- hist(res, breaks = brks, probability = TRUE) #короче если я делаю шагом то у меня всего 3 палки будет кашмар, хз как правильно,
#ну бл 3 столбца это мало, что же делать???? можно конечно без шага и как-то по-другому, или уменьшить шаг, хзхзхзхзхз 
hh$counts
points(xx, yy, col = "red", lwd = 2, "l")
#ну еще способ для построения графика нормального распределения, но они отличаюся, хотя в презе был первый вариант, ну и у магистров....
# а вот дипсик говорит иначе, что вторая будет лучше 
curve(dnorm(x, mean = mean(res), sd = sd(res)), 
      add = TRUE, col = "blue", lwd = 2)


#погнали проверять гипотезу, как понимаю будет вроде показываться как в 1 части через х^2
#реализовала как в первой части хз на сколько верно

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















# 4 задание

q <- lm(Y~as.factor(A)*as.factor(B),data = dat)    # Ò Û˜ÂÚÓÏ ‚ÒÂı ‚Á‡ËÏÓ‰ÂÈÒÚ‚ËÈ
q12 <- lm(Y~as.factor(A)+as.factor(B),data = dat)  # ‡‰‰ËÚË‚Ì‡ˇ, ÓÚÒÛÚÒÚ‚ÛÂÚ ¿*¬
q1 <- lm(Y~as.factor(B),data = dat)                # ÓÚÒÛÚÒÚ‚ÛÂÚ ¿
q2 <- lm(Y~as.factor(A),data = dat)                # ÓÚÒÛÚÒÚ‚ÛÂÚ B
q0 <- lm(Y~1,data = dat)                           # ÓÚÒÛÚÒÚ‚ÛÂÚ ‚ÒÂ


q12a <- anova(q12,q)
nms <- names(q12a)
a.o.v <- matrix(unlist(q12a),nrow = 2,ncol = 6)[2,3:6]
names(a.o.v) <- nms[3:6]
rdf <- q12a$Res.Df[2] #36 = n - (d1*d2) = 48 - 4*3
xal <- qf(1 - alpha, a.o.v[1], rdf)
a.o.v <- c("H_(12)", a.o.v, xal)
AOV <- as.data.frame(t(a.o.v))
names(AOV) <- c("H",nms[3:6],"x_alpha")


q1a <- anova(q1,q)
a.o.v <- matrix(unlist(q1a),nrow = 2,ncol = 6)[2,3:6]
names(a.o.v) <- nms[3:6]
xal <- qf(1 - alpha, a.o.v[1], rdf)
a.o.v <- c("H_(1)",a.o.v, xal)
AOV <- rbind(AOV, a.o.v)


q2a <- anova(q2,q)
a.o.v <- matrix(unlist(q2a),nrow = 2,ncol = 6)[2,3:6]
names(a.o.v) <- nms[3:6]
xal <- qf(1 - alpha, a.o.v[1], rdf)
a.o.v <- c("H_(2)", a.o.v, xal)
AOV <- rbind(AOV, a.o.v)


q0a <- anova(q0,q)
a.o.v <- matrix(unlist(q0a),nrow = 2,ncol = 6)[2,3:6]
names(a.o.v) <- nms[3:6]
xal <- qf(1 - alpha, a.o.v[1], rdf)
a.o.v <- c("H_(0)", a.o.v, xal)
AOV <- rbind(AOV,a.o.v)


a.o.v <- c("Err", rdf, q12a$RSS[2], NA, NA, NA)
AOV <- rbind(AOV, a.o.v)
AOV$MRSS <- as.numeric(AOV$`Sum of Sq`) / as.numeric(AOV$Df)
AOV1 <- AOV[, c(1, 3, 2, 7, 4, 6, 5)]
AOV1


















# 5 задание

aic <- AIC(q12, q1, q2, q0, q)$AIC
bic <- BIC(q12, q1, q2, q0, q)$BIC
AOV1$AIC <- aic
AOV1$BIC <- bic

#а вот это хз зачем у малова, 
AOV1$H[which(AOV1$AIC==min(AOV1$AIC))]
AOV1$H[which(AOV1$BIC==min(AOV1$BIC))]



#ну короче это то же самое работает так же просто красивый вывод из дипсика
# Вычисляем AIC и BIC
aic <- AIC(q, q12, q1, q2)  # Исключаем q0, если не нужно
bic <- BIC(q, q12, q1, q2)

# Создаём таблицу сравнения
model_comp <- data.frame(
  Model = c("Full (A*B)", "Additive (A+B)", "Only B", "Only A"),
  AIC = aic$AIC,
  BIC = bic$BIC
)

# Вывод лучшей модели
best_aic <- model_comp$Model[which.min(model_comp$AIC)]
best_bic <- model_comp$Model[which.min(model_comp$BIC)]

cat("Лучшая модель по AIC:", best_aic, "\n")
cat("Лучшая модель по BIC:", best_bic, "\n\n")

# Вывод таблицы
print(model_comp)


















































