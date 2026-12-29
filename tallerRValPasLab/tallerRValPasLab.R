# Materia: Cálculo Actuarial para Personas
# Examen Casero 1
# Universidad La Salle México
# Profesor: José Enrique Pérez Salvador

# Download and load the required packages
options(repos = c(CRAN = "https://cloud.r-project.org/"))

packages <- c(
  "lifecontingencies",
  "this.path",
  "dplyr",
  "readxl",
  "lubridate"
)

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

# Path of this file and the input files
path <- dirname(this.path::this.path())
# Load the customized functions
source(paste0(path, "/tallerRValPasLab_functions.R"))
# Radix for the actuarial tables
radix <- 10000000000
# Read the mortality table
# Male
emssa97h <- read.csv(paste0(path, "/EMSSA97H.csv"))
colnames(emssa97h) <- c("x", "qxp1")
# Female
emssa97m <- read.csv(paste0(path, "/EMSSA97M.csv"))
colnames(emssa97m) <- c("x", "qxp1")
# Read the disability table
eiss97 <- read.csv(paste0(path, "/EISS97.csv"))
colnames(eiss97) <- c("x", "qxp2")
# Read the withdrawal table
rotata <- read.csv(paste0(path, "/ROTATA.csv"))
colnames(rotata) <- c("x", "qxp3")
# Read the retirement table
winklevoss <- read.csv(paste0(path, "/WINKLEVOSS.csv"))
colnames(winklevoss) <- c("x", "qxp4")

# Create the multiple decrement table for males
asdt_h <- data.frame(x = emssa97h$x)
asdt_h <- asdt_h %>% left_join(emssa97h, by = c("x"))
asdt_h <- asdt_h %>% left_join(eiss97, by = c("x"))
asdt_h <- asdt_h %>% left_join(rotata, by = c("x"))
asdt_h <- asdt_h %>% left_join(winklevoss, by = c("x"))
qx1_h <- calc_qx_u(asdt_h$qxp1, asdt_h[, c("qxp2", "qxp3", "qxp4")])
qx2_h <- calc_qx_u(asdt_h$qxp2, asdt_h[, c("qxp1", "qxp3", "qxp4")])
qx3_h <- calc_qx_u(asdt_h$qxp3, asdt_h[, c("qxp1", "qxp2", "qxp4")])
qx4_h <- calc_qx_u(asdt_h$qxp4, asdt_h[, c("qxp1", "qxp2", "qxp3")])
qx_df_h <- data.frame(qx1 = qx1_h, qx2 = qx2_h, qx3 = qx3_h, qx4 = qx4_h)
mdt_h <- build_mdt(radix = radix, nd = 4, max_len = nrow(qx_df_h), qx_df = qx_df_h) # nolint

# Create the multiple decrement table for females
asdt_m <- data.frame(x = emssa97m$x)
asdt_m <- asdt_m %>% left_join(emssa97m, by = c("x"))
asdt_m <- asdt_m %>% left_join(eiss97, by = c("x"))
asdt_m <- asdt_m %>% left_join(rotata, by = c("x"))
asdt_m <- asdt_m %>% left_join(winklevoss, by = c("x"))
qx1_m <- calc_qx_u(asdt_m$qxp1, asdt_m[, c("qxp2", "qxp3", "qxp4")])
qx2_m <- calc_qx_u(asdt_m$qxp2, asdt_m[, c("qxp1", "qxp3", "qxp4")])
qx3_m <- calc_qx_u(asdt_m$qxp3, asdt_m[, c("qxp1", "qxp2", "qxp4")])
qx4_m <- calc_qx_u(asdt_m$qxp4, asdt_m[, c("qxp1", "qxp2", "qxp3")])
qx_df_m <- data.frame(qx1 = qx1_m, qx2 = qx2_m, qx3 = qx3_m, qx4 = qx4_m)
mdt_m <- build_mdt(radix = radix, nd = 4, max_len = nrow(qx_df_m), qx_df = qx_df_m) # nolint

# Employees
empl <- read_excel(paste0(path, "/20251231_employees.xlsx"), sheet = "employees")

# Base date
baseDate <- as.Date("12/31/2025", format = "%m/%d/%Y")

# Age of the insured at the base date
empl$EDAD.ACTUAL <- time_length(interval(empl$birthday, baseDate), "years") %>% floor() # nolint
empl$SEXO <- ifelse(empl$gender == "m", 0, 1)
empl$EDAD.DE.ENTRADA <- time_length(interval(empl$birthday, empl$start_date), "years") %>% floor() # nolint
# Identificar las combinaciones distintas de edad y sexo, sin los identificadores de los empleados #nolint
ages_sex_nt <- unique(empl[, c("EDAD.ACTUAL", "SEXO")]) # nolint
# Identificar las combinaciones distintas de edad actual, sexo y edad de entrada, sin los identificadores de los empleados #nolint
ca_sex_ea <- unique(empl[, c("EDAD.ACTUAL", "SEXO", "EDAD.DE.ENTRADA")]) # nolint

cols_ids <- c("id_employee","EDAD.ACTUAL", "SEXO")
ages_sex_id <- empl[, cols_ids] # nolint

# Hombres
# Combinaciones únicas de hombres y edades actuales
ages_sex_nt_h <- ages_sex_nt[ages_sex_nt$SEXO == 0, ]
minmax_ages_sex_h <- c(min(ages_sex_nt_h$EDAD.ACTUAL), max(ages_sex_nt_h$EDAD.ACTUAL)) # nolint
# Combinaciones únicas de hombres, edades actuales y edades de entrada
un_ca_ea_h <- ca_sex_ea[ca_sex_ea$SEXO == 0, c("EDAD.ACTUAL", "EDAD.DE.ENTRADA")] # nolint
un_ca_ea_h <- un_ca_ea_h[order(un_ca_ea_h$EDAD.ACTUAL, un_ca_ea_h$EDAD.DE.ENTRADA),] # nolint
minmax_ee_h <- c(min(un_ca_ea_h$EDAD.DE.ENTRADA),max(un_ca_ea_h$EDAD.DE.ENTRADA)) # nolint

# Mujeres
# Combinaciones únicas de hombres y edades actuales
ages_sex_nt_m <- ages_sex_nt[ages_sex_nt$SEXO == 1, ]
minmax_ages_sex_m <- c(min(ages_sex_nt_m$EDAD.ACTUAL), max(ages_sex_nt_m$EDAD.ACTUAL)) # nolint
# Combinaciones únicas de hombres, edades actuales y edades de entrada
un_ca_ea_m <- ca_sex_ea[ca_sex_ea$SEXO == 1, c("EDAD.ACTUAL", "EDAD.DE.ENTRADA")] # nolint
un_ca_ea_m <- un_ca_ea_m[order(un_ca_ea_m$EDAD.ACTUAL, un_ca_ea_m$EDAD.DE.ENTRADA),] # nolint
minmax_ee_m <- c(min(un_ca_ea_m$EDAD.DE.ENTRADA),max(un_ca_ea_m$EDAD.DE.ENTRADA)) # nolint

# Matrices de edades proyectadas
vector <- seq(0, 45, by = 1)
proy_age_h <- outer(ages_sex_nt_h$EDAD.ACTUAL, vector, FUN = "+")
proy_age_m <- outer(ages_sex_nt_m$EDAD.ACTUAL, vector, FUN = "+")

# Annual probabilities of decrement (men)
qx1_h <- sapply(vector, function(t) qxt(mdt_h, ages_sex_nt_h$EDAD.ACTUAL + t, 1, fractional = "linear", "d1")) # nolint
qx2_h <- sapply(vector, function(t) qxt(mdt_h, ages_sex_nt_h$EDAD.ACTUAL + t, 1, fractional = "linear", "d2")) # nolint
qx3_h <- sapply(vector, function(t) qxt(mdt_h, ages_sex_nt_h$EDAD.ACTUAL + t, 1, fractional = "linear", "d3")) # nolint
qx4_h <- sapply(vector, function(t) qxt(mdt_h, ages_sex_nt_h$EDAD.ACTUAL + t, 1, fractional = "linear", "d4")) # nolint
qx1_h_df <- cbind(ages_sex_nt_h, as.data.frame(qx1_h))
qx2_h_df <- cbind(ages_sex_nt_h, as.data.frame(qx2_h))
qx3_h_df <- cbind(ages_sex_nt_h, as.data.frame(qx3_h))
qx4_h_df <- cbind(ages_sex_nt_h, as.data.frame(qx4_h))

# Annual probabilities of decrement (women)
qx1_m <- sapply(vector, function(t) qxt(mdt_m, ages_sex_nt_m$EDAD.ACTUAL + t, 1, fractional = "linear", "d1")) # nolint
qx2_m <- sapply(vector, function(t) qxt(mdt_m, ages_sex_nt_m$EDAD.ACTUAL + t, 1, fractional = "linear", "d2")) # nolint
qx3_m <- sapply(vector, function(t) qxt(mdt_m, ages_sex_nt_m$EDAD.ACTUAL + t, 1, fractional = "linear", "d3")) # nolint
qx4_m <- sapply(vector, function(t) qxt(mdt_m, ages_sex_nt_m$EDAD.ACTUAL + t, 1, fractional = "linear", "d4")) # nolint
qx1_m_df <- cbind(ages_sex_nt_m, as.data.frame(qx1_m))
qx2_m_df <- cbind(ages_sex_nt_m, as.data.frame(qx2_m))
qx3_m_df <- cbind(ages_sex_nt_m, as.data.frame(qx3_m))
qx4_m_df <- cbind(ages_sex_nt_m, as.data.frame(qx4_m))


# Survival probabilities (men)
pxt_h <- sapply(vector, function(t) pxt(mdt_h, ages_sex_nt_h$EDAD.ACTUAL, t, fractional = "linear")) # nolint
pxt_h_df <- cbind(ages_sex_nt_h, as.data.frame(pxt_h))
# Survival probabilities (women)
pxt_m <- sapply(vector, function(t) pxt(mdt_m, ages_sex_nt_m$EDAD.ACTUAL, t, fractional = "linear")) # nolint
pxt_m_df <- cbind(ages_sex_nt_m, as.data.frame(pxt_m))

# Appending the data frames
qx1_df <- dplyr::bind_rows(qx1_h_df, qx1_m_df)
qx2_df <- dplyr::bind_rows(qx2_h_df, qx2_m_df)
qx3_df <- dplyr::bind_rows(qx3_h_df, qx3_m_df)
qx4_df <- dplyr::bind_rows(qx4_h_df, qx4_m_df)
pxt_df <- dplyr::bind_rows(pxt_h_df, pxt_m_df)

# Left join
ages_sex_id_qx1 <- ages_sex_id |> left_join(qx1_df, by = c("EDAD.ACTUAL", "SEXO")) # nolint
ages_sex_id_qx2 <- ages_sex_id |> left_join(qx2_df, by = c("EDAD.ACTUAL", "SEXO")) # nolint
ages_sex_id_qx3 <- ages_sex_id |> left_join(qx3_df, by = c("EDAD.ACTUAL", "SEXO")) # nolint
ages_sex_id_qx4 <- ages_sex_id |> left_join(qx4_df, by = c("EDAD.ACTUAL", "SEXO")) # nolint
ages_sex_id_pxt <- ages_sex_id |> left_join(pxt_df, by = c("EDAD.ACTUAL", "SEXO")) # nolint




# Projected minimum wage
jsm <- 0.05
smd2026 <- 315.04
smd_proj <- smd2026 * (1 + jsm)^vector
smd_matrix <- matrix(
  rep(smd_proj, times = nrow(empl)),
  nrow = nrow(empl),
  byrow = TRUE
)

# Projected monthly salary
jsal <- 0.06
sal_id <- empl[, c("id_employee", "monthly_salary")]
factors <- (1 + jsal)^vector
# salary_proj <- cbind(id_employee=empl$id_employee, as.data.frame(outer(sal_id$monthly_salary/30, factors, `*`))) # nolint
salary_proj <- outer(sal_id$monthly_salary/30, factors, `*`) # nolint

# Projected seniority
empl$SENIORITY <- empl$EDAD.ACTUAL - empl$EDAD.DE.ENTRADA
# senior_proj <- cbind(id_employee=empl$id_employee, as.data.frame(outer(empl$SENIORITY, vector, `+`))) # nolint
senior_proj <- outer(empl$SENIORITY, vector, `+`)

# Projected seniority premium
sp_sal <- pmin(salary_proj, 2 * smd_matrix)
sp <- 12 * senior_proj * sp_sal
sp_id <- cbind(id_employee=empl$id_employee, as.data.frame(sp))

# Discount factors
i <- 0.097
v <- (1+i)^-vector
v_matrix <- matrix(
  rep(v, times = nrow(empl)),
  nrow = nrow(empl),
  byrow = TRUE
)

# Expected seniority premium
ages_sex_pxt_matrix <- ages_sex_id_pxt |>
  dplyr::select(-id_employee, -EDAD.ACTUAL, -SEXO) |>
  as.matrix()
ages_sex_qx1_matrix <- ages_sex_id_qx1 |> 
  dplyr::select(-id_employee, -EDAD.ACTUAL, -SEXO) |>
  as.matrix()

exp_sp_1 <- sp * ages_sex_pxt_matrix * ages_sex_qx1_matrix
exp_sp_1[is.nan(exp_sp_1)] <- 0

pv_exp_sp_1 <- sum(v_matrix * exp_sp_1)
