setwd("~/Desktop")
scjdata <- read.csv("master_dataframe_indiascjustices1.csv")
View(scjdata)

prop.table(table(scjdata$nepo))

##converting date fields into format readable by R
scjdata$DOB <- (as.Date(scjdata$DOB, format = "%d/%m/%Y"))
scjdata$HC_Start <- (as.Date(scjdata$HC_Start, format = "%d/%m/%Y"))
scjdata$SC_Elevation <- (as.Date(scjdata$SC_Elevation, format = "%d/%m/%Y"))
scjdata$DoR <- (as.Date(scjdata$DoR, format = "%d/%m/%Y"))

#calculating ages at which each judge was promoted to high court and supreme court by subtracting their appointment dates from their dates of birth
scjdata$Age_HC_Promotion_days <- scjdata$HC_Start  - scjdata$DOB
scjdata$Age_HC_Promotion_days <- as.numeric(scjdata$Age_HC_Promotion_days)
scjdata$Age_SC_Promotion_days <- scjdata$SC_Elevation  - scjdata$DOB
scjdata$Age_SC_Promotion_days <- as.numeric(scjdata$Age_SC_Promotion_days)

#calculating the high court tenure 
scjdata$HC_tenure_days <- scjdata$SC_Elevation  - scjdata$HC_Start
scjdata$HC_tenure_days <- as.numeric(scjdata$HC_tenure_days)

library(texreg)


##testing seniority principle thresholds
#hc
table(scjdata$Age_HC_Promotion_days<16425)
judges_under_45 <- scjdata[scjdata$Age_HC_Promotion_days<16425,]
View(judges_under_45)
prop.table(table(
  factor(
    judges_under_45$nepo,
    levels = c(0, 1),
    labels = c("No Family Connections", "Family Connections")
  )
))


#sc

table(scjdata$Age_SC_Promotion_days<20075)
min(scjdata$Age_SC_Promotion_days, na.rm = TRUE)
summary(scjdata$Age_SC_Promotion_days)
#all scjs are at least 55 years old


     

##regression models

#model one: HC promotion age ~ nepo
lm_hc_nepo<- lm( Age_HC_Promotion_days ~ nepo, data = scjdata)
screenreg(lm_hc_nepo)
wordreg(lm_hc_nepo, file = "lm1.doc")
summary(lm_hc_nepo)
boxplot(Age_HC_Promotion_days ~ nepo,
        data = scjdata,
        xlab = "Evidence of Eminent Family Background",
        ylab = "Age at HC Promotion (days)")
abline(h = 16425, lty = 2, lwd = 2)
text(x = 1, y = 16425, labels = "45 year threshold", pos = 3)

#model two: SC promotion age ~ nepo
lm_sc_nepo <- lm( Age_SC_Promotion_days ~ nepo, data = scjdata)
screenreg(lm_sc_nepo)
wordreg(lm_sc_nepo, file = "lm2.doc")
summary(lm_sc_nepo)
boxplot(Age_SC_Promotion_days ~ nepo,
        data = scjdata,
        xlab = "Evidence of Eminent Family Background",
        ylab = "Age at SC Promotion (days)")
abline(h = 20075, lty = 2, lwd = 2)
text(x = 1, y = 20075, labels = "55 year threshold", pos = 3)



##analysing scjs appointed straight from the bar
elevated_from_bar <- scjdata[
  is.na(scjdata$Age_HC_Promotion_days) & row(scjdata) != 5,
]
#row 5 is a justice for whom data is missing but he did serve as an HCJ
View(elevated_from_bar)

table(elevated_from_bar$relation.post)


