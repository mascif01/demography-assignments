library(ggplot2)
library(dplyr)
library(tidyr)
options(digits=10)

### Exercise 1
#cohort probability of death before age 1
cohort_births_2000 <- 10000
deaths_before_2001 <- 1200
deaths_after_2001_before_age1 <- 500
cohort_deaths <- deaths_before_2001 + deaths_after_2001_before_age1
cohort_q0 <- cohort_deaths / cohort_births_2000
cat("Ex1: cohort prob death before age 1 =", cohort_q0, "\n") # 0.17

# Lexis diagram 
# representing time horizontally (years) and age vertically
plot(0,1, t="n", axes=T, xlab="year", ylab="age",
     xlim=c(2000, 2002), ylim=c(0, 1.5), main = "Lexi diagram - Death cohort of 2000")
abline(v=2000:2002)
abline(h=0:2)
for(i in seq(-2002, -1998)){
  abline(a=i,b=1)
}

# pointing out the cohort of 2000 <1y
segments(2000,0,2001,1, lwd=2, col="blue") 
segments(2001,0,2002,1, lwd=2, col="blue") 
segments(2001,1,2002,1, lwd=2, col="blue") 
segments(2000,0,2001,0, lwd=2, col="blue") 

# marking the 8300 that survived >1y symbolically
segments(2000.3,0,2001.3,1, lwd = 2, col = "darkgreen") 
segments(2001.3,1,2002.3,2, lwd = 2, col = "darkgreen") 
text(2000.5, 1, "8300 survived >1y", pos=4, col = "darkgreen")

# marking the deaths symbolically
segments(2000.2,0,2000.5,0.3, lwd = 2, col = "red") 
points(2000.5,0.3, pch=19, col="red")
text(2000.5, 0.3, "1200 died in 2000", pos=4, col = "red")

segments(2000.7,0,2001.5,0.8, lwd = 2, col = "red") 
points(2001.5, 0.8, pch=19, col="red")
text(2001.5, 0.8, "500 died in 2001 <1y", pos=2, col = "red")

### Exercise 2
# Lexis diagram 
# representing time horizontally (years) and age vertically
plot(0,1, t="n", axes=T, xlab="year", ylab="age",
     xlim=c(2000, 2003), ylim=c(0, 1.5), main = "Lexi diagram for Sweden")
abline(v=2000:2003)
abline(h=0:2)
for(i in seq(-2002, -1998)){
  abline(a=i,b=1)
}

# pointing out the cohort of 2000 <1y
segments(2000,0,2001,1, lwd=2, col="blue") 
segments(2001,0,2002,1, lwd=4, col="blue") 
segments(2001,1,2002,1, lwd=2, col="blue") 
segments(2000,0,2001,0, lwd=2, col="blue") 

# pointing out the cohort of 2001 <1y
segments(2001,0,2002,1, lwd=2, col="violet") 
segments(2002,0,2003,1, lwd=2, col="violet") 
segments(2002,1,2003,1, lwd=2, col= "violet") 
segments(2001,0,2002,0, lwd=2, col="violet") 

born2000 <- 90441
dead2000 <- 267
dead2001_born2000 <- 43
survived2000 <- born2000 - (dead2000 + dead2001_born2000)
#90131 survived the 1y of age being born in the 2000

born2001 <- 91466
dead2001_born2001 <- 291
dead2002 <- 48
survived2001 <- born2001 - (dead2001_born2001 + dead2002)
#91127 survived the 1y of age being born in the 2001

# marking symbolically the 90131 that survived >1y born in 2000
segments(2000.3,0,2001.3,1, lwd = 2, col = "darkgreen") 
segments(2001.3,1,2002.3,2, lwd = 2, col = "darkgreen") 
text(2000.5, 1, "90131 survived >1y", pos=4, col = "darkgreen")

# marking symbolically the 91466 that survived >1y born in 2001
segments(2001.3,0,2002.3,1, lwd = 2, col = "darkgreen") 
segments(2002.3,1,2003.3,2, lwd = 2, col = "darkgreen") 
text(2001.8, 1, "90466 survived >1y", pos=4, col = "darkgreen")

# marking the deaths symbolically
segments(2000.2,0,2000.5,0.3, lwd = 2, col = "red") 
points(2000.5,0.3, pch=19, col="red")
text(2000.5, 0.3, "267 died in 2000", pos=4, col = "red")

segments(2001.2,0,2001.6,0.4, lwd = 2, col = "red") 
points(2001.6,0.4, pch=19, col="red")
text(2001.6, 0.4, "291 died in 2001", pos=4, col = "red")

segments(2000.7,0,2001.5,0.8, lwd = 2, col = "red") 
points(2001.5, 0.8, pch=19, col="red")
text(2001.5, 0.8, "43 died in 2001 <1y", pos=2, col = "red")

segments(2001.6,0,2002.35,0.7, lwd = 2, col = "red") 
points(2002.35, 0.7, pch=19, col="red")
text(2002.35,0.7, "48 died in 2002 <1y", pos=2, col = "red")

# conventional infant mortality rate for 2001
IMR_2001 <- (dead2001_born2000+dead2001_born2001)/born2001
cat("Ex2: conventional infant mortality rate for 2001 =", IMR_2001, "\n") #0.003651630114

# cohort probability of dying under age 1 for 2001
cohort_deaths_2001 <- dead2001_born2001 + dead2002
cohort_q0_2001 <- cohort_deaths_2001 / born2001
cat("Ex2: cohort probability of dying under age 1 for 2001 =", cohort_q0_2001, "\n") #0.003706295

### Exercise 3
# loading the data
file.path <- "F:/ENSAI/demography/first assignment/DataSwedenRussia.txt"
data <- read.table(file.path, header = TRUE)

# CDR for both countries
# totals for Sweden
pop_sweden <- sum(data$popSWE, na.rm = TRUE)
deaths_sweden <- sum(data$deaSWE, na.rm = TRUE)

# totals for Russia
pop_russia <- sum(data$popRUS, na.rm = TRUE)
deaths_russia <- sum(data$deaRUS, na.rm = TRUE)

# CDR as total deaths/ total pop 
cdr_sweden <- deaths_sweden / pop_sweden
cat("Sweden - total population:", pop_sweden, " total deaths:", deaths_sweden,
    " CDR:", round(cdr_sweden, 6), "(", round(cdr_sweden*1000, 3), "per 1000)\n")
#CDR: 0.010063 ( 10.063 per 1000)

cdr_russia <- deaths_russia / pop_russia
cat("Russia - total population:", pop_russia, " total deaths:", deaths_russia,
    " CDR:", round(cdr_russia, 6), "(", round(cdr_russia*1000, 3), "per 1000)\n")
#CDR: 0.00742 ( 7.42 per 1000)

# population structure for both countries
# subset without the information regarding the deaths
df_long <- data %>%
  select(ages, popSWE, popRUS) %>%
  # transforming data from wide to long format
  pivot_longer(cols = c(popSWE, popRUS),
               names_to = "country",
               values_to = "population") %>%
  mutate(pop_plot = ifelse(country == "popSWE", -population, population),
         country = recode(country, popSWE = "Sweden", popRUS = "Russia"))

ggplot(df_long, aes(x = ages, y = pop_plot, fill = country)) +
  geom_col(width = 0.9) +
  coord_flip() +
  scale_y_continuous(labels = function(x) format(abs(x), big.mark = ",")) +
  labs(title = "Population pyramid — Sweden vs Russia (1960)",
       x = "Age",
       y = "Population",
       fill = "Country") #+
  #scale_fill_brewer(palette = "Set1")

  theme_minimal()
  
# in a population pyramid, the younger population is represented at the bottom of the graph (the lower ages on the vertical axis).
  
# looking at the pyramid the graph:
  ##Sweden (blue) has a relatively narrow base, meaning the share of children and young people is smaller compared to adults and the elderly.
  ##Russia (red) has a much wider base, which indicates a larger share of young people (ages 0–20).
  
# therefore, Russia can be considered the “younger” population, because it has relatively more children and young people, while Sweden has an “older” population structure with fewer children and more elderly.  
  
# age specific death rate 
df <- data %>%
    mutate(mx_sw = deaSWE / popSWE,  #death rate for Sweden
           mx_ru = deaRUS / popRUS)  #death rate for Russia
  
# reshaping again to long format for plotting
  df_long <- df %>%
    select(ages, mx_sw, mx_ru) %>%
    pivot_longer(cols = c(mx_sw, mx_ru),
                 names_to = "country",
                 values_to = "mx") %>%
    mutate(country = recode(country,
                            mx_sw = "Sweden",
                            mx_ru = "Russia"))
  
# log scale on y-axis
ggplot(df_long, aes(x = ages, y = mx, color = country)) +
    geom_line(size = 1) +
    geom_point(size = 0.8) +
    scale_y_log10() +
    labs(title = "Age-specific death rates (log scale)",
         x = "Age",
         y = "Death rate mx (log scale)",
         color = "Country") 
  
    theme_minimal()

# looking at the graph it is clear that Russia has a higher mortality at both young and adult age, being the red logarithmic curve always above the blue one. Sweden overtakes Russia only for old ages (> 75 years of age)
    
# standardized crude rate    
standFUN <- function(N.A, D.A, N.B, D.B){
  ## age distribution of country A and B
  C.A <- N.A / sum(N.A)
  C.B <- N.B / sum(N.B)
  ## age-specific death rate in country A and B
  M.A <- D.A / N.A
  M.B <- D.B / N.B
  ## average age distribution
  C.ave <- (C.A + C.B)/2
  ## age-standardized crude death rate for country A and B
  ASCDR.A <- sum(M.A * C.ave)
  ASCDR.B <- sum(M.B * C.ave)
  ## preparing the outcomes
  outcome <- c(ASCDR.A, ASCDR.B)
  ## giving the outcomes
  return(outcome)
}

ASCDR <- standFUN(N.A=data$popSWE,
         D.A=data$deaSWE,
         N.B=data$popRUS,
         D.B=data$deaRUS)    
cat("Ex3: Standardized crude rates for Sweden and Russia are, respectively,", ASCDR, "\n")

# decomposition of the differences between rates 
decompFUN <- function(N.A, D.A, N.B, D.B){
  ## age distribution of country A and B
  C.A <- N.A / sum(N.A)
  C.B <- N.B / sum(N.B)
  ## age-specific death rate in country A and B
  M.A <- D.A / N.A
  M.B <- D.B / N.B
  ## average age distribution
  C.ave <- (C.A + C.B)/2
  ## crude death rates
  CDR.A <- sum(D.A)/sum(N.A)
  CDR.B <- sum(D.B)/sum(N.B)
  ## actual difference
  diff.CDR <- CDR.A - CDR.B
  ## contribution age composition
  contr.age.comp <- sum((C.A - C.B) * ((M.A + M.B)/2))
  ## contribution rates
  contr.rates <- sum((M.A - M.B) * ((C.A + C.B)/2))
  ## preparing the outcomes
  outcome <- c(CDR.A, CDR.B, diff.CDR, contr.age.comp, contr.rates)
  ## giving the outcomes
  return(outcome)
}

DCDR <- decompFUN(N.A=data$popSWE,
                 D.A=data$deaSWE,
                 N.B=data$popRUS,
                 D.B=data$deaRUS)    
cat("Ex3: The decomposition of the differences between rates for Sweden and Russia allows to get five results that are, respectively, the CDR of Sweden, the CDR of Russia, the difference between these two, the structural component of the differences (due to pop. structure) and finally the mortality component; The numerical results are :", DCDR, "\n")

### Exercise 4 
q85 <- 0.08265
q86 <- 0.09410
q87 <- 0.10503
q88 <- 0.11659
q89 <- 0.13285

# probability of surviving from age 85 to exact age 90
p85_90 <- (1-q85)*(1-q86)*(1-q87)*(1-q88)*(1-q89)
cat("Ex4 : the correct probability of surviving from age 85 to exact age 90 is :", p85_90, "\n")

# probability of dying before reaching exact age 90 for those who survive to exact age 85
q85_90 <- 1 - p85_90
cat("Ex4 : the probability of dying before reaching exact age 90 for those who survive to exact age 85 is :", q85_90, "\n")

### Exercise 5
# recreating in r the table; the missing values are initialized as NA since they have to be calculated later
life_table <- data.frame(
  age_int = c("0", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95-99", "100-104", "105-109", "110+"),
  nqx = c(0.00328, 0.00071, NA, 0.00044, 0.00097, 0.00131, 0.00150, NA, 0.00351, 0.00578, 0.00940, 0.01378, 0.01848, 0.02545, NA, 0.05815, 0.10331, 0.19419, NA, 0.57698, 0.77932, 0.91065, 0.96649, 1.00000),
  lx = c(100000, 99672, 99602, 99560, NA, 99419, 99289, 99140, 98928, 98581, NA, 97089, 95751, 93982, 91590, 88261, NA, 74540, 60065, 38535, NA, 3597, 321, 11),
  ndx = c(328, 71, 42, 44, 97, 130, NA, 212, 348, 570, 921, NA, 1769, 2392, 3329, 5133, 8588, NA, 21530, 22234, 12704, NA, 311, 11),
  nLx = c(99693, 398521, 497899, NA, 497366, 496768, 496086, 495211, NA, 491595, 487910, 482246, 474524, 464234, 450151, NA, 396002, 339402, 248657, 135058, 45017, 7414, 504, 14),
  Tx = c(8425267, NA, 7927053, 7429155, 6931454, NA, 5937320, 5441234, 4946023, 4452173, 3960577, 3472667, NA, 2515897, 2051663, 1601512, 1172069, 776066, 436664, 188008, 52950, 7933, NA, 14),
  ex = c(NA, 83.53, 79.59, 74.62, 69.65, 64.72, 59.80, 54.88, 50.00, NA, 40.41, 35.77, 31.23, NA, 22.40, 18.15, 14.10, 10.41, 7.27, NA, 3.25, 2.21, 1.61, 1.34)
)

# number of people alive: l_x+n = l_x * n_p_x 
# eventually, also l_x+n = l_x - n_d_x
life_table$lx[5] <- round(life_table$lx[4]*(1 - life_table$nqx[4]), 0)
life_table$lx[11] <- round(life_table$lx[10]*(1 - life_table$nqx[10]), 0)
life_table$lx[17] <- round(life_table$lx[16]*(1 - life_table$nqx[16]), 0)
life_table$lx[21] <- round(life_table$lx[20]*(1 - life_table$nqx[20]), 0)

# number of death people between x and n+x: n_d_x = l_x - l_x+n
life_table$ndx[7] <- life_table$lx[7] - life_table$lx[8]
life_table$ndx[12] <- life_table$lx[12] - life_table$lx[13]
life_table$ndx[18] <- life_table$lx[18] - life_table$lx[19]
life_table$ndx[22] <- life_table$lx[22] - life_table$lx[23]

# death probability: n_q_x = n_d_x / l_x
life_table$nqx[3] <- round(life_table$ndx[3] / life_table$lx[3], 5)
life_table$nqx[8] <- round(life_table$ndx[8] / life_table$lx[8], 5)
life_table$nqx[15] <- round(life_table$ndx[15] / life_table$lx[15], 5)
life_table$nqx[19] <- round(life_table$ndx[19] / life_table$lx[19], 5)

# person-years lived: n_L_x = T_x+n - T_x --> that is because T_x = sum for a=x -> infinity (n_L_a) and T_x+n = sum for a=x+n -> infinity (n_L_a) 
life_table$nLx[4] <- life_table$Tx[4] - life_table$Tx[5]
life_table$nLx[9] <- life_table$Tx[9] - life_table$Tx[10]
life_table$nLx[16] <- life_table$Tx[16] - life_table$Tx[17]

# retrocumulated of person-years: T_x = T_x+n + n_L_x
life_table$Tx[2] <- life_table$Tx[3] + life_table$nLx[2]
life_table$Tx[6] <- life_table$Tx[7] + life_table$nLx[6]
life_table$Tx[13] <- life_table$Tx[14] + life_table$nLx[13]
life_table$Tx[23] <- life_table$Tx[24] + life_table$nLx[23]

# mean expectancy of life at birth: e_x = T_x / l_x
life_table$ex[1] <- round(life_table$Tx[1] / life_table$lx[1], 2)
life_table$ex[10] <- round(life_table$Tx[10] / life_table$lx[10], 2)
life_table$ex[14] <- round(life_table$Tx[14] / life_table$lx[14], 2)
life_table$ex[20] <- round(life_table$Tx[20] / life_table$lx[20], 2)

# Print the completed life table
print("Ex 5 : Completed Life Table:")
print(life_table)

# probability that a woman just entering her childbearing years (age 15) will die before the end of her reproductive life (age 50): 50-15_q_15 = prob(15 <= death <= 50|alive at 15)
l15 <- life_table$lx[life_table$age_int == "15-19"]
l50 <- life_table$lx[life_table$age_int == "50-54"]

#50-15_q_15 = (l15 - l50)/ l15 = 1 - l50/l15
prob_die_15_to_50 <- 1 - l50/l15
cat("Ex 5 : the probability of dying between age 15 and 50 (for a woman at age 15) is :", prob_die_15_to_50, "\n")

# probability that a newborn girl will die during her childbearing years (age 15-50): prob(15 <= death <= 50) = (l15 - l50) / l0
l0 <- life_table$lx[life_table$age_int == "0"]
prob_newborn_die_15_to_50 <- (l15 - l50) / l0
cat("Ex 5 : the probability of a newborn dying between age 15 and 50:", prob_newborn_die_15_to_50, "\n")

### Exercise 6
tot_pop <- 400
percent_age_20_25 <- 0.06
prob_survive_to_20 <- 0.85 #l_20/l_0
prob_survive_to_25 <- 0.82 #l_25/l_0

# population in the 20-25 age group
pop_20_25 <- tot_pop * percent_age_20_25
cat("Ex 6 : the population in age group 20-25 is :", pop_20_25, "\n")

# stationary population : the population in an age group (n_N_x) is equal to the person-years lived (n_L_x) for that age group.
nL_20 <- pop_20_25

## the number of births (l0)

# the formula for n_L_x with uniform distribution of deaths is:
# n_L_x = n * (l_x + l_x+n) / 2, given n = 5

# it's possible to compute : 
# l_20 = l_0 * prob_survive_to_20
# l_25 = l_0 * prob_survive_to_25

# therefore, nL_20 = 5 * (l0 * prob_survive_to_20 + l0 * prob_survive_to_25) / 2 --> from which nL_20 = l0 * 5 * (prob_survive_to_20 + prob_survive_to_25) / 2

# solving for l0
l0 <- nL_20 * 2 / (5 * (prob_survive_to_20 + prob_survive_to_25))

cat("Ex 6 : the number of expected children born each year (l0) is:", l0, "\n")

# expectation of life at birth (e0)
# stationary population : the total population is equal to T0 (total person-years lived from birth).
# e0 = T0 / l0
T0 <- tot_pop
e0 <- T0 / l0

cat("Ex 6 : the expectation of life at birth (e0) is:", e0, "\n therefore almost 70 years")
