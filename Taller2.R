# Materia: Cálculo Actuarial para Personas
# Taller 1
# Universidad La Salle México
# Profesor: José Enrique Pérez Salvador

# Download and load the required packages
options(repos = c(CRAN = "https://cloud.r-project.org/"))


if (!require("lifecontingencies", quietly = TRUE)) {
  install.packages("lifecontingencies")
  library("lifecontingencies")
}

if (!require("this.path", quietly = TRUE)) {
  install.packages("this.path")
  library("this.path")
}

if (!require("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
  library("dplyr")
}

# Path of this file and the input files
path <- dirname(this.path::this.path())
# Read the mortality table
# Male
e_m <- read.csv(paste0(path, "/Export_m.csv"), skip = 23)
colnames(e_m) <- c("x", "qx")
# Female
e_f <- read.csv(paste0(path, "/Export_f.csv"), skip = 23)
colnames(e_f) <- c("x", "qx")

# Create the actuarial table
# Male
omega_m <- max(e_m$x)
x <- as.data.frame(0:omega_m)
colnames(x) <- "x"
e2_m <- left_join(x, e_m, by = c("x")) %>% mutate_if(is.numeric, coalesce, 0)
name_lt_m <- "SPH2008"
radix_m <- 1000000
lt_m <- probs2lifetable(e2_m$qx, radix = radix_m, type = "qx", name = name_lt_m) # nolint
# Female
omega_f <- max(e_f$x)
x <- as.data.frame(0:omega_f)
colnames(x) <- "x"
e2_f <- left_join(x, e_f, by = c("x")) %>% mutate_if(is.numeric, coalesce, 0)
name_lt_f <- "SPM2008"
radix_f <- 1000000
lt_f <- probs2lifetable(e2_f$qx, radix = radix_f, type = "qx", name = name_lt_f) # nolint


# Exercise 9

# List of tables
list_lt <- list(lt_f, lt_f)
# For a whole life insurance or lifetime annuity, the temporality must be MORE than w-min(x,y), where w is the maximum age in the table(s) # nolint
# or just leave n empty (blank)
# Whole life insurance on joint life status
res9 <- Axyzn(list_lt, x = c(60, 70), n = 41, i=0.05, k=1, status = "joint", type = "EV", power = 1 ) # nolint
# Whole life insurance on last survivor status
res10 <- Axyzn(list_lt, x = c(60, 70), n = 41, i=0.05, k=1, status = "last", type = "EV", power = 1 ) # nolint
# Life annuity on joint life status with payments in advance
res11 <- axyzn(list_lt, x = c(60, 70), n = 41, i=0.05, k=1, status = "joint", type = "EV", power = 1, payment = "advance" ) # nolint

res12 <- 100000*res9/(res11-2*res10) # nolint
print("Exercise 9:")
print("Premium:") # nolint
print(round(res12, 2))
# Reserve at time 0
V0 <- 100000*res9 + 2*res12*res10 - res12*res11
print("Reserve at time 0:")
print(round(V0, 2))
# Calculate the reserve at time t = 5 years, assuming that both lives are still alive at that time. # nolint
V5_c <- sum(100000*Axyzn(list_lt, x = c(65, 75), i=0.05, k=1, status = "joint", type = "EV", power = 1 ), 
            2*res12*Axyzn(list_lt, x = c(65, 75), i=0.05, k=1, status = "last", type = "EV", power = 1 ), 
            - res12*axyzn(list_lt, x = c(65, 75), i=0.05, k=1, status = "joint", type = "EV", power = 1, payment = "advance" )) # nolint
print("Reserve at time 5 years (conditional on both lives being alive):")
print(round(V5_c, 2))
# Calculate the reserve at time t = 5 years, assuming that (60) is still alive and (70) is dead at that time. # nolint
V5_d <- 2*res12*Axn(lt_f, x = 65, i=0.05, k=1, type = "EV", power = 1 ) # nolint
print("Reserve at time 5 years (conditional on (60) being alive and (70) being dead):") #nolint
print(round(V5_d, 2))
# Calculate the reserve at time t = 5 years, assuming that (60) is dead and (70) is still alive at that time. # nolint
V5_e <- 2*res12*Axn(lt_f, x = 75, i=0.05, k=1, type = "EV", power = 1 ) # nolint
print("Reserve at time 5 years (conditional on (60) being dead and (70) being alive):") #nolint
print(round(V5_e, 2))
# Calculate the reserve at time t = 5 years, assuming that both lives are dead at that time. # nolint
V5_e <- 0 # nolint
print("Reserve at time 5 years (conditional on both lives being dead):")
print(round(V5_e, 2))

# Exercise 10
# List of tables
list_lt <- list(lt_m, lt_m)
# For a whole life insurance or lifetime annuity, the temporality must be MORE than w-min(x,y), where w is the maximum age in the table(s) # nolint
# or just leave n empty (blank)
# 10-year term insurance on joint life status
res13 <- Axyzn(list_lt, x = c(50, 50), n = 10, i=0.05, status = "joint", type = "EV", power = 1 ) # nolint
# Lifetime annuity on last survivor status with payments in advance
res14 <- axyzn(list_lt, x = c(60, 60), n = 41, i=0.05, status = "last", type = "EV", power = 1, payment = "advance" ) # nolint
# Deferred 1-year annuity on joint life status with payments in advance (just a trick to calculate 10pxy * v^10) # nolint
res15 <- axyzn(list_lt, x = c(50, 50), m = 10, n = 1, i=0.05, status = "joint", type = "EV", power = 1, payment = "advance" ) # nolint
# 10-year annuity on joint life status with payments in advance
res16 <- axyzn(list_lt, x = c(50, 50), n = 10, i=0.05, status = "joint", type = "EV", power = 1, payment = "advance" ) # nolint


# Answer to exercise 10
res17 <- (60000 * res15 * res14 + 400000 * res13) / res16
print("Exercise 10:")
print("Premium:") # nolint
print(round(res17, 2))
# Calculate the reserve at time t = 0 years.
V0 <- 60000 * res15 * res14 + 400000 * res13 - res17 * res16
print("Reserve at time 0 years:") # nolint
print(round(V0, 2))
#  Calculate the reserve at time t = 5 years, assuming that both lives are still alive at that time. # nolint
V5_c <- sum(60000 * axyzn(list_lt, x = c(55, 55), m = 5, n = 1, i=0.05, status = "joint", type = "EV", power = 1, payment = "advance" ) * axyzn(list_lt, x = c(60, 60), n = 41, i=0.05, status = "last", type = "EV", power = 1 )
      ,400000 * Axyzn(list_lt, x = c(55, 55), n = 5, i=0.05, status = "joint", type = "EV", power = 1 )
      ,- res17 * axyzn(list_lt, x = c(55, 55), n = 5, i=0.05, status = "joint", type = "EV", power = 1, payment = "advance" ))
print("Reserve at time 5 years (conditional on both lives being alive):") # nolint
print(round(V5_c, 2))
# Calculate the reserve at time t = 5 years, assuming that (50) is still alive and (50) is dead at that time. # nolint
V5_d <- 60000 * axn(lt_m, x = 55, m=5, i=0.05, type = "EV", power = 1 ) # nolint
print("Reserve at time 5 years (conditional on (50) being alive and (50) being dead):") # nolint
print(round(V5_d, 2))

