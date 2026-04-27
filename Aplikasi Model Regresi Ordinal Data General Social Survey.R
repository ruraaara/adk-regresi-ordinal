gss <- read.csv(file = "GSSdata.csv")
gss1 <- subset(gss, select=c(DEGREE, AGEWED))
gss1$DEGREE <- factor(gss1$DEGREE)
levels(gss1$DEGREE)
dim(gss1)
gss1 <- subset(gss1, DEGREE != "")
gss1$DEGREE <- factor(gss1$DEGREE, levels=c("LT HIGH SCHOOL","HIGH SCHOOL","JUNIOR COLLEGE","BACHELOR","GRADUATE"))
levels(gss1$DEGREE)
dim(gss1)
summary(gss1)
gss2 <- na.omit(gss1)
summary(gss2)
dim(gss2)
library(VGAM)
fit.po <- vglm(DEGREE ~ AGEWED, family=cumulative(parallel=TRUE), data=gss2)
summary(fit.po)
fit.po <- vglm(DEGREE ~ AGEWED, family=cumulative(parallel=TRUE), data=gss2)
fit.npo <- vglm(DEGREE ~ AGEWED, family=cumulative(parallel=FALSE), data=gss2)
lrtest(fit.npo,fit.po)




