#' ---
#' title: "Regresna analyza, cast1"
#' author: "Jozef Barčák"
#' ---
library(latexpdf)
library(ggplot2)
#' priklad
#'
#' Data prednaska, prelozte regresnu priamku dvojicami
#'  (velkost, vypoctovy cas)
#'
x <- c(1,2,4,5,8)
y <- c(10,12,15,18,25)
plot(x,y,type="b",pch=16,xlab="velkost",ylab='cas')
#' Prelozenie priamky y=a+bx, zakladne charakteristiky,
#' ich vyznam.
lr1 <- lm(y~x)
