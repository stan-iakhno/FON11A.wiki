`# Fit regression line`

`require(stats)`

`reg<-lm(butyrate_CD$CD ~ butyrate_CD$Butyric_acid)`

`coeff=coefficients(reg)`

`# equation of the line : `

`eq = paste0("y = ", round(coeff[2],1), "*x ", round(coeff[1],1))`

`# plot`

`plot(butyrate_CD$Butyric_acid,butyrate_CD$CD, main=eq, ann = F)`

`abline(reg, col="blue")`