# help(runif)
# x<- -3+c(0:1000)/1000*6
# y1<-dnorm(x)
# y2<-dt(x,2)
# y3<-dt(x,5)
# y4<-dt(x,10)
# y5<-dt(x,50)

# # pdf("Student.pdf", width=9, height=6)

# plot(x,y1,"l")
# points(x,y2,"l",col="red")
# points(x,y3,"l",col="blue")
# points(x,y4,"l",col="green")
# points(x,y5,"l",col="purple")
# legend("topleft",legend=c("N(0,1)","S_2","S_5","S_10","S_50"), col=c("black","red","blue","green","purple"),lwd=3,cex=1)

a<-5
sig<-1
n<-100
x<-rnorm(n,a,sig)

## порядковые статистики
xs<-sort(x)

### выборочная функция распределения
Fn<-ecdf(x)
plot.ecdf(x,cex=0.3)
points(xs,c(0:(n-1)/n),cex=0.5)
mm<-c(xs[1],xs[n])
xx<-mm[1]+c(0:1000)/1000*(mm[2]-mm[1])
yy<-pnorm(xx,a,sig)
points(xx,yy,col="red",cex=0.3)

### выборочное мат ожидание
m<-mean(x)
s2<-var(x) #выборочная дисперсия - это нельзя использовать (говно отрава), т.к. это несмещенная оценка дисперсии (исправленная выборочная дисперсия)
s22<-s2*(n-1)/n # вот это можно
s222<-mean(x^2)-m^2 # это тоже можно

### ассиметрия
asi<-mean((x-m)^3)/s22^(3/2)
exc<-mean((x-m)^4)/s22^2 - 3

### медиана
med<-xs[(trunc(n/2)+1)]
prob<-sum(x>=3 & x<=5)/n # вероятность попадания в интервал [3, 5]

### 3-е задание вывод ответа надо, в ответе значение и смещение омп 

### 4 доверительные интервалы. для pois ди можно ассимптотические строить
al<-0.05
tal<-qt(al/2,n-1,lower.tail=FALSE)
d<-tal*sqrt(s22)/sqrt(n-1)
lw<-m-d
up<-m+d
x1al<-qchisq(al/2,n-1) # хи квадрат с n-1 степеней свободы
x2al<-qchisq(al/2,n-1,lower.tail=FALSE)
lw<-c(lw,n*s22/x2al)
up<-c(up,n*s22/x1al)
nm<-c("mean", "var")
ci<-data.frame(Param=nm,Q5=lw,Q95=up)
# dev.off()
a0<-2
sig20<-4
xs<-sort(x)
v1<-c(1:n)
v2<-xs
v3<-c(0:(n-1))/n
v4<-c(1:n)/n
v5<-pnorm(xs,a0,sqrt(sig20))
v6<-abs(v5-v3)
v7<-abs(v5-v4)
v8<-pmax(v6,v7)
KS.tab<-data.frame(i=v1,X=v2,Fn=v3,Fnpls=v4,F0=v5,"d(Fn,F0)"=v6,"d(Fnpls,F0)"=v7,"max(v6,v7)"=v8)

Dn<-max(v8)

KS.tab[KS.tab$"max(v6,v7)"==Dn]
Dnn<-sqrt(n)*Dn

#   ---- новая темка

sig <- 3
b1<-10
b2<-2
b3<-1
al<-0.5
x<-round(rnorm(100,5,1),digits=2)
y<-b1+b2*x+b3*x^2+rnorm(100,0,sig)
dat<-data.frame(Y=y,X=x)
# в отчете должна быть модель линейной регрессии
# E(Y|Z) = \beta_1 + \beta_2 * Z
# Y = \beta_1 + \beta_2 * Z + \epsylon
#E(\epsylon) = 0; D(\epsylon) = \sigma^2
#Y = X^T * \beta + \epsylon

# есть готовая функция для дальнеших действий, это использовать необязательно

n<-dim(dat)[1]
x0<-array(1,dim=a)
x<-dat$X
y<-dat$Y
Xl<-matrix(c(x0,x),nrow=2,ncol=n,byrow=TRUE)
Y<-as.matrix(y)
Sl<-Xl%*%t(Xl)
Sll<-solve(Sl)
bhatl<-Sll%*%Xl%*%Y
#--------------

q1<-lm(Y~X,data=dat) # готовая функция линейной модели
bhatl<-q1$coefficients
x<-dat$X
y<-dat$Y
plot(x,y,cex=2)
x1<-c(min(x),max(x))
y1<-bhatl[1]+bhatl[2]*x1
points(x1, y1,"l",col="red",cex=2,lwd=3)
qls<-summary(q1)
#quadratic
X<-matrix(c(x0,x,x^2),nrow=3,ncol=n,byrow=TRUE)
S<-X%*%t(X)
S1<-solve(S)
bhat0<-S1%*%X%*%Y

#

dat$X2<-dat$X^2
q2a<-lm(Y~X+X2,data=dat)
q2<-lm(Y~I(X)+I(X^2),data=dat)
bhat<-q1$coefficients
x2<-x1[1]+c(0:1000)*(x1[2]-x1[1])/1000
y2<-bhat[1]+bhat[2]*x2+bhat[3]*x2^2
points(x2,y2,"l",col="blue")
#red - линейная, blue - квадратичная

#

q2s<-summary(q2)
q2a<-anova(q2) # проверка гипотез, последовательный метод
q2c<-confint(q2) #particular
q2cc<-confint(q2,level=1-al/2)[c(2,3),] # joint доверительные интервалы
# в отчете должна быть оформленная таблица, а не то как R пишет в консоль

# второе задание
q2s$sigma^2 # вывести в отчет
res<-q2$residuals
res0<-Y-t(X)%*%bhat0
h<-hist(res,probability=TRUE)
xx<-c(min(res),max(res))
x3<-xx[1]+c(0:1000)*(xx[2]-xx[1])/1000
y3<-dnorm(x3,0,q2s$sigma)
points(x3,y3,"l"col="red")

#e~N(0,sigma^2)

# 3

#brk<-
#hh<-
#nu<-hh$counts

# в отчете указать p значение ещё хуйню типо граничные значения что-ли +
# таблицу вывести (нижние верхние границы для каждого интервала) 

#4

cip<-as.matrix(q2c)[c()]

#5 проверка гипотез
#ANOVA
q0<-lm(Y~1,data=dat)
# H_0: beta3=0 (linear)
# надо проверить две гиптоезы:
# 1) гипотеза линейности: E(Y|Z) = \beta_1 + \beta_2 * Z + \beta_3 * Z^2
# гипотеза (H_Dl): \beta3 = 0 
lin.a<-anova(q1,q2)
#RESULTS
t.aov<-rbind(lin.a[2,],ind.a[2,])
# 2) гипотеза независимости: H_{DI}: \beta_3=0, \beta_2=0
ind.a<-anova(q1,q2)

# отдельно посчитать и вывести границы критической области
# нужна постановка задач, модели, гипотезы

# --- информационные критерии
aic<-AIC(q2,q1,q0)
bic<-BIC(q2,q1,q0)
# tt.aov$AIC<-aic$AIC

# вторая часть



