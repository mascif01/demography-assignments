library(tidyverse)
library(demography)
library(forecast)
library(ggplot2)


###Exercise 1
data_mauritius <- read.table("Mauritius.txt", header = TRUE)
N_total_women <- 491310
N_total_men <- 493900
N_total_population <- N_total_women + N_total_men

#total number of births
N_births <- sum(data_mauritius$Births)

#Crude Birth Rate (CBR)
CBR <- (N_births / N_total_population) * 1000
cat("1.1 Crude Birth Rate (CBR per 1000 inhabitants):", round(CBR, 2), "\n")

#General Fertility Rate (GFR)
#taking the male population in reproductive ages (15-49), as per the dataset
N_fertile_women <- sum(data_mauritius$Women)
GFR <- (N_births / N_fertile_women) * 1000
cat("1.2 General Fertility Rate (GFR per 1000 fertile women):", round(GFR, 2), "\n")

#Age-Specific Fertility Rates for each age group (ASFR) 
data_mauritius <- data_mauritius %>%
  mutate(
    ASFR = Births / Women, # Rate per woman
    ASFR_1000 = ASFR * 1000 # Rate per 1000 women
    )
cat("1.3 Age-Specific Fertility Rates :\n")
print(data_mauritius %>% select(AgeGroup, ASFR_1000) %>% mutate(ASFR_1000 = round(ASFR_1000, 2)))

#plot the age pattern of fertility (n_F_x against age group)
ggplot(data_mauritius %>% mutate(order=1:6), aes(x=order, y=ASFR)) +
  geom_line(color="darkred", linewidth = 1)+
  geom_point(size=4, fill="darkred", color="white", stroke=3, shape=21)+
  scale_x_continuous(breaks = c(1, 2, 3, 4, 5,6), minor_breaks=NULL, labels=data_mauritius$AgeGroup)+
  labs(x="Age Group of the mother (years)", y="Age-Specific Fertility Rate (ASFR)", title="Age Pattern of fertility - Mauritius")+
  theme_minimal() 

#Total Fertility Rate (TFR)
#the age intervals are 5 years (n=5)
n <- 5
TFR <- sum(data_mauritius$ASFR) * n
cat("1.4 Total Fertility Rate (TFR - children per woman):", round(TFR, 2), "\n")

#Mean Age of Childbearing (¯x)
data_mauritius$x <- seq(15, 40, 5)+2.5
MAB <- sum(data_mauritius$ASFR * (data_mauritius$x)) / sum(data_mauritius$ASFR)
cat("1.6 Mean Age of Childbearing:", round(MAB, 2), "\n")

#Variance of Age of Childbearing using the formula provided
VAB<-sum(data_mauritius$ASFR*(data_mauritius$x - MAB)**2) / sum(data_mauritius$ASFR)
cat("1.7 Variance Age of Childbearing:", round(VAB, 2), "\n")



###Exercise 2
data_france <-read.table("FRANCEfert2010.txt", header=TRUE)
SRB <- 1.05

#plot the age-schedule of fertility and the mean age at childbearing
#fertility rates for each age group and MAB
data_france <- data_france %>%
  mutate(ASFR = Births / Women) %>%
  mutate(x = ages + 0.5)
MAB <- sum(data_france$ASFR * (data_france$x)) / sum(data_france$ASFR)
cat("2.1 Mean Age of Childbearing:", round(MAB, 2), "\n")


ggplot(data_france, aes(x=ages, y=ASFR)) +
  geom_line(color="darkgreen",linewith=1)+
  geom_point(size=3, fill="darkgreen", color="white", stroke=2, shape=21)+
  geom_vline(xintercept=MAB, color= "green")+
  labs(x="Age of mothers (years)", y="Age-Specific Fertility Rate (ASFR)", title="Age specific fertility rate - France")+
  geom_label(aes(x = 39, y =0.13),
             label=paste0("Mean age at childbearing"),
             label.size=NA, size=4)+
  geom_curve(aes(x = 38, y = 0.12, xend = 31, yend = 0.085),
             color = "black", curvature=-.3,
             arrow =arrow(length = unit(0.015, "npc"))) +
  theme_minimal()

#Total Fertility Rate (TFR)
TFR <- sum(data_france %>% select(ASFR))
cat("2.2 Total Fertility Rate (TFR):", round(TFR, 2), "\n")

#Gross Reproduction Rate (GRR) and the Net Reproduction Rate (NRR)
data_france <- data_france %>%
  mutate(FemaleBirths = Births / (SRB+1))
data_france <- data_france %>%
  mutate(F_F_x = FemaleBirths/Women)
GRR <- sum(data_france %>% select(F_F_x))
cat("2.3 Gross Reproduction Rate (GRR):", round(GRR, 2), "\n")

l0 <- 100000 #radix
NRR <- sum(data_france$F_F_x*data_france$Lx/l0)
cat("2.3 Net Reproduction Rate (NRR):", round(NRR, 2), "\n")

#The Gross Reproduction Rate (0.98) and the Net Reproduction Rate (0.97) are both slightly below 1, indicating that, under current fertility and mortality conditions, women are almost reproducing their own numbers but slightly below full generational replacement.

#In other words, if these conditions remain constant and in the absence of migration, the female population would slowly decline over time, although the system is very close to replacement.


###Exercise 3
data_colombia <- read.table("COLOMBIAparity.txt", header = TRUE)

#Parity Progression Ratios (PPR) for the transitions: PPR(2,3) and PPR(5,6), computed as (Probability of moving from parity i to i+1) = P(X >= i+1) / P(X >= i)
#transforming the parity column as a numeric column
data_colombia<-data_colombia %>%
  mutate(parity=0:10)
PPR23 <- sum(data_colombia%>%filter(parity >= 3)%>% select(Pperc)) / sum(data_colombia%>%filter(parity >= 2)%>% select(Pperc))
PPR56 <- sum(data_colombia%>%filter(parity >= 6)%>% select(Pperc)) / sum(data_colombia%>%filter(parity >= 5)%>% select(Pperc))
cat("3.1 Parity Progression Ratios (PPR) for the transitions PPR(2,3) and PPR(5,6) are, respectedely:", round(PPR23, 2), round(PPR56, 2),  "\n")

#cohort Total Fertility Rate (TFR)
sumW <- sum(data_colombia$Pperc)
data_colombia$Pi <- sumW - c(0, cumsum(data_colombia$Pperc)[-as.numeric(data_colombia%>%count())])
data_colombia$Bi <- c(0, data_colombia$Pi[-1])
sumB <- sum(data_colombia$Bi)
TFR <- sumB/sumW
cat("3.2 cohort Total Fertility Rate (TFR):", round(TFR, 2), "\n")

#mean parity, assuming that women in the open-ended category “10+” have, on average, 11 children
data_colombia[11, 1] <- 11
mp <- sum(data_colombia$parity * data_colombia$Pperc)/sum(data_colombia$Pperc)
cat("3.3 mean parity:", round(mp, 2), "\n")



###Exercise 4
data_Births <-read.table("BirthsCZE.txt", header=TRUE)
data_Exposures <-read.table("ExposuresCZE.txt", header=TRUE)
data_lx <-read.table("lxCZE.txt", header=TRUE)
#creating suitable objects
colnames(data_Births) <- 1950:2011
colnames(data_Exposures) <- 1950:2011
colnames(data_lx) <- 1950:2011
#ages
data_Births$ages <- 12:55
data_Exposures$ages <- 12:55
data_lx$yearsold <- 0:110
data_lx$yearsold[111]<-("100+")
#dimensionality check
stopifnot(nrow(data_Births) == nrow(data_Exposures), ncol(data_Births) == ncol(data_Exposures))

#Total Fertility Rate (TFR) for all available years
ASFR <- data_Births/data_Exposures
ASFR <- ASFR %>%
  select(-ages)
TFR<-colSums(ASFR)
summary(TFR)
plot(1950:2011, TFR, type="l", lwd=2, xlab="years", ylab="TFR", main="Total Fertility Rate - Czech Republic") #or
ggplot()+
  geom_line(aes(x=1950:2011, y=TFR), color="purple")+
  geom_point(aes(x=1950:2011, y=TFR), size=2, fill="purple", color="white", stroke=1, shape=21)+
  labs(y="Total Fertility Rate (TFR)", x="Year", title="Total Fertility Rate - Czech Republic") +
  scale_x_continuous(breaks = seq(1950, 2010, by = 10)) +
  theme_minimal()

#maternity rates, assuming a sex ratio at birth equal to 1.05
SBR = 1.05
FemaleBirths <- data_Births / (SRB+1)
pi_f <- 1/(1+SRB)
FxF <- pi_f*FemaleBirths
head(FxF)

#mean ages at maternity (AM) over years + plot
ages <- 12:55
midages <- ages + 0.5
AM <- colSums(FxF * midages) / colSums(FxF)
AM <- AM[-length(AM)]
plot(1950:2011, AM, type = "l", lwd=2, ylab="Mean ages at Maternity (AM)", xlab="Year", main="Mean ages at Maternity over years - Czech Republic") #or
ggplot()+
  geom_line(aes(x=1950:2011, y=AM), color="orange")+
  geom_point(aes(x=1950:2011, y=AM), size=2, fill="orange", color="white", stroke=1, shape=21)+
  labs(y="Mean ages at Maternity (AM)", x="Year", title="Mean ages at Maternity over years - Czech Republic") +
  scale_x_continuous(breaks = seq(1950, 2010, by = 10)) +
  theme_minimal()

#compute and plot the probability of surviving to AM, p(AM)
pAM<-as.data.frame(cbind(1950:2011,round(AM)))
colnames(pAM) <- c("year", "AM")
pAM <- pAM %>%
  mutate(pAM = NA)

for(i in 1:62){
  col <- pAM[i,1]
  row <- pAM[i, 2]
  pAM[i,3] <- data_lx %>%
    select(paste(col)) %>%
    slice(row) %>%
    as.numeric()
}
pAM <- pAM %>%
  mutate(pAM=pAM/100000)

ggplot(pAM, aes(x=year, y=pAM))+
  geom_line(color="blue")+
  geom_point(size=2, fill="blue", color="white", stroke=1, shape=21)+
  labs(y="Probability of surviving to AM over years (pAM)", x="Year", title="Probability of surviving to AM - Czech Republic") +
  scale_x_continuous(breaks = seq(1950, 2010, by = 10)) +
  theme_minimal()

#compute and plot (together with the actual TFR) the replacement TFR
TFRrep <- (1+SRB)/pAM$pAM
ggplot() +
  geom_line(aes(x = 1950:2011, y = TFR, color = "Actual TFR"), linewidth = 1) +
  geom_line(aes(x = 1950:2011, y = TFRrep, color = "Replacement TFR"), linewidth = 1) +
  geom_point(aes(x = 1950:2011, y = TFR, fill = "Actual TFR"), size = 2, color = "white", stroke = 1, shape = 21) +
  geom_point(aes(x = 1950:2011, y = TFRrep, fill = "Replacement TFR"), size = 2, color = "white", stroke = 1, shape = 21) +
  scale_color_manual(name = NULL, values = c("Actual TFR" = "black", "Replacement TFR" = "cyan")
  ) +
  scale_fill_manual(name = NULL, values = c("Actual TFR" = "black", "Replacement TFR" = "cyan")
  ) +
  labs(y = "Total Fertility Rates (TFR)", x = "Year", title = "Total and Replacement TFR - Czech Republic") +
  scale_x_continuous(breaks = seq(1950, 2010, by = 10)) +
  theme_minimal() +
  theme(legend.position = "top", legend.text = element_text(size = 11)
  )



#Exercise 5
data_dea <-as.matrix(read.table("DeaDEN.txt", header=TRUE, check.names = FALSE))
data_exp <-as.matrix(read.table("ExpDEN.txt", header=TRUE, check.names = FALSE))
stopifnot(all(dim(data_dea) == dim(data_exp)))   #dimensionality check

#forecast Danish female mortality up to the period 2050–2054 using the Lee–Carter model within a Poisson framework, and to extrapolate the time-index κ by means of a Random Walk with Drift

ages5  <- seq(0, by=5, length.out = nrow(data_dea))
ageLabs <- paste0(ages5, "-", ages5+4)

N <- ncol(data_dea)      #number of observed periods    
start0 <- 1885           #setting the first period as 1885-1889

perLabs <- sapply(0:(N-1), function(i){
  a1 <- start0 + 5*i
  a2 <- a1 + 4
  paste0(a1, "–", a2)
})

colnames(data_dea) <- perLabs
colnames(data_exp) <- perLabs

#period labels
if (!is.null(colnames(data_dea))) {
  perLabs <- colnames(data_dea)
} else {
  perLabs <- seq_len(ncol(data_dea))  
}

m <- nrow(data_dea)   # number of classes of ages
n <- ncol(data_dea)   # number of time periods observed

#observed log death rates
lMX <- log(data_dea / data_exp)   # log-mx obs (m x n)

#Lee–Carter (Poisson) 
source("FUNCTIONSleecarter.r")
args(LCpoi)
fitLC <- LCpoi(Dth = data_dea, Exp = data_exp)

a <- fitLC$Alpha   # a_x
b <- fitLC$Beta    # b_x
k <- fitLC$Kappa   # κ_t

#log-mx estimated over the time periods observed
One_n   <- rep(1, n)
lMX.FIT <- a %*% One_n + b %*% t(k)   # m x n

#forecasting kappa_t till 2050–54 given that the last period observed i 2005–2009
#therefore 9 future periods: 2010–14,...,2050–54
nF <- 9
perLabsF   <- c("2010–2014","2015–2019","2020–2024","2025–2029",
                "2030–2034","2035–2039","2040–2044","2045–2049","2050–2054")
perLabsTot <- c(perLabs, perLabsF)

#random Walk with Drift (RWD) per κ_t
theta   <- (k[n] - k[1]) / (n - 1)              
k.for   <- k[n] + (1:nF) * theta                
sig2    <- (1/(n-1)) * sum((diff(k) - theta)^2) 
se.k.for <- sqrt(sig2 * (1:nF))                 

k.for.up  <- k.for + 1.96 * se.k.for            # upper bound of the CI 95%
k.for.low <- k.for - 1.96 * se.k.for            # lower bound of the CI 95%

#Log-mx forecast  
One_F      <- rep(1, nF)
lMX.FOR     <- a %*% One_F + b %*% t(k.for)      # m x nF
lMX.FOR.up  <- a %*% One_F + b %*% t(k.for.up)
lMX.FOR.low <- a %*% One_F + b %*% t(k.for.low)

##then plot over time (from 1885–1889 to 2050–2054) the actual, fitted, and forecast death rates (on a logarithmic scale) for the following age groups: 0–4, 20–24, 40–44, 60–64, 80–84, and 100–104.
#plot the previous outcomes along with the associated 95% confidence intervals

targetAges <- c("0-4","20-24","40-44","60-64","80-84","100-104")
whi <- match(targetAges, ageLabs)   

par(mfrow = c(3, 2), mar = c(4, 4, 2, 1))

for (i in whi) {
  ran <- range(lMX[i,], lMX.FIT[i,], lMX.FOR[i,],
               lMX.FOR.up[i,], lMX.FOR.low[i,], na.rm = TRUE)
  
  plot(1:n, lMX[i,], pch = 16, ylim = ran, xlim = c(1, n + nF),
       xaxt = "n", xlab = "", ylab = "log(m_x)",
       main = paste("Age", ageLabs[i]))
  
  axis(1, at = c(1:n, n + 1:nF),
       labels = c(perLabs, perLabsF),
       las = 2, cex.axis = 0.7)
  
  # fitted (pink curve)
  lines(1:n, lMX.FIT[i,], col = "purple", lwd = 2)
  
  # forecast (dotted pink curve)
  lines((n+1):(n+nF), lMX.FOR[i,], col = "deeppink", lwd = 2)
  lines((n+1):(n+nF), lMX.FOR.up[i,],  col = "deeppink4", lwd = 2, lty = 3)
  lines((n+1):(n+nF), lMX.FOR.low[i,], col = "deeppink4", lwd = 2, lty = 3)
  
  legend("topright", c("Actual","LC fit","Forecast","95% CI"),
         pch = c(16, NA, NA, NA),
         lty = c(NA, 1, 1, 3),
         col = c(1, "purple", "deeppink", "deeppink4"),
         bty = "n", cex = 0.8)
}
par(mfrow = c(1, 1))



#Exercise 6
data_pop <-read.table("PopBir2010.txt", header=TRUE)

#plot the development of the total female population over the forecast years
#(same as for the previous exercise)  
ages5   <- seq(0, by = 5, length.out = nrow(data_pop))
ageLabs <- paste0(ages5, "-", ages5 + 4)

#initial female pop (2010–2014)
P0 <- as.numeric(data_pop$Wi)
stopifnot(length(P0) == length(ages5))

#Age-Specific Fertility Rates (ASFR) 2010 for age (only 15–49)
ASFR2010 <- rep(0, length(P0))
fert_idx <- which(ages5 >= 15 & ages5 <= 45)   # classes 15–19,...,45–49
ASFR2010[fert_idx] <- data_pop$B[fert_idx] / data_pop$Wi[fert_idx]

#checking the objects exist from the previous exercise
stopifnot(exists("lMX.FOR"), exists("perLabsF"))

#mortality from Lee–Carter Poisson (Exercise 5)
#converting log-mx forecast into mx forecast
MX.for <- exp(lMX.FOR)   # matrix m x nF

#and now from mx to five-years probability of deaths (qx) and of survival (Sx)
ax <- 2.5 #assumed
qx <- (5 * MX.for) / (1 + (5 - ax) * MX.for)
qx[qx > 1] <- 1          
Sx <- 1 - qx             

#loop of female projection (close pop)
SRB  <- 1.05 #assumed
pi_f <- 1 / (1 + SRB)    

yearsF <- perLabsF      

m  <- nrow(Sx)           #number of classes of age
nF <- ncol(Sx)           #number of forecast periods

TotFem <- numeric(nF + 1)
TotFem[1] <- sum(P0)

PF <- matrix(NA_real_, nrow = m, ncol = nF + 1,
             dimnames = list(ageLabs, c("2010", yearsF)))
PF[, 1] <- P0

step_forward <- function(Pt, Sx_col) {
  Pnext <- numeric(length(Pt))
  
  #number of births in the five years : sum (ASFR * female pop fertile * 5)
  births_total <- 5 * sum(ASFR2010[fert_idx] * Pt[fert_idx], na.rm = TRUE)
  fem_births   <- pi_f * births_total
  
  #0–4: newborn survivors
  Pnext[1] <- fem_births * Sx_col[1]
  
  #5–99: survivors of the previous class
  Pnext[2:(m - 1)] <- Pt[1:(m - 2)] * Sx_col[1:(m - 2)]
  
  #100+: survivors from 95–99 and 100+
  Pnext[m] <- Pt[m - 1] * Sx_col[m - 1] + Pt[m] * Sx_col[m]
  
  return(Pnext)
}

#projection for all forecast periods
for (t in 1:nF) {
  PF[, t + 1] <- step_forward(PF[, t], Sx[, t])
  TotFem[t + 1] <- sum(PF[, t + 1])
}


plot(0:nF, TotFem / 1e3, type = "b", pch = 16, lwd = 2, xaxt = "n", xlab = "Period", ylab = "Total female population (thousands)", main = "Denmark – Projected Female Population (2010–2054)", col = "yellow")

axis(1, at = 0:nF, labels = FALSE)

text(x  = 0:nF,
     y  = par("usr")[3] - 0.02 * diff(par("usr")[3:4]),
     labels = c("2010", yearsF),
     srt = 45, adj = 1, xpd = TRUE, cex = 0.8)

grid() #or
df <- data.frame(Period = 0:nF,
  Year   = c("2010", yearsF),
  TotFem = TotFem / 1e3)

ggplot(df, aes(x = Period, y = TotFem)) +
  geom_line(linewidth = 1, color = "yellow") +
  geom_point(size = 2, color = "yellow") +
  scale_x_continuous(
    breaks = df$Period,
    labels = df$Year) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title  = element_text(hjust = 0.5)
  ) +
  labs(
    x = "Period",
    y = "Total female population (thousands)",
    title = "Projected Female Population (2010–2054) - Denmark"
  )

#total female population in the interval 2050–2054
Tot2050_54 <- TotFem[length(TotFem)]
cat("6.2 Total projected female population (2050–2054):",
    round(Tot2050_54 / 1e6, 2), "million women\n")

#year in which the Danish female population reaches its maximum
labels_all <- c("2010", yearsF)  # 2010 base + forecast periods
idx_max    <- which.max(TotFem)
per_max    <- labels_all[idx_max]

#extracting the central year of out of the five
to_midyear <- function(lbl) {
  if (lbl == "2010") return(2010)
  start <- as.integer(substr(lbl, 1, 4))
  return(start + 2)   #central year
}
year_mid <- to_midyear(per_max)
cat("6.3 Danish female population reaches its maximum in period:", per_max,
    "(~ mid-year", year_mid, ")\n",
    "Value:", format(round(TotFem[idx_max], 0), big.mark = " "), "\n")

#produce two bar plots to illustrate the age structure of the Danish female population in 2010 and in 2054
#age structure: 2010 vs 2050–2054 

P2010 <- PF[, 1]
P2054 <- PF[, ncol(PF)]   #last column = 2050–54

P2010k <- P2010 / 1e3
P2054k <- P2054 / 1e3

par(mfrow = c(1, 2), mar = c(4, 5, 4, 2))

barplot(rev(P2010k),
        horiz = TRUE, names.arg = rev(ageLabs),
        main = "2010", xlab = "Thousands",
        col = "lightblue", border = NA)    

barplot(rev(P2054k),
        horiz = TRUE, names.arg = rev(ageLabs),
        main = "2050–2054", xlab = "Thousands",
        col = "lightgreen", border = NA)    

par(mfrow = c(1, 1))
