
library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)
library(dplyr)
library(gridExtra)
library(tibble)
library(grid)
library(gt)
library(webshot2)

#################################################
# SECTION : FONCTIONS D'EVALUATION DE LA POVERTY
#################################################
#### Fonctions d'analyse de pauvreté ####
FGT <- function(z, y, w, o) {
  fgt <- sum((((z - y) / z)^o) * (w * (y <= z))) / sum(w)
  p <- w / sum(w)
  theta <- ((1 - y / z))^o * (y <= z)
  var <- sum(p * (theta - fgt)^2) / length(y)
  ic <- sqrt(var) * qnorm(0.975)
  return(c(est = fgt, lower = fgt - ic, upper = fgt + ic))
}
Watts_index <- function(z, y, w) {
  poor <- y[y < z]
  if (is.null(w)) {
    if (length(poor) == 0) return(0)
    return(c(est = mean(log(z / poor)), lower = NA, upper = NA))
  } else {
    indicator <- ifelse(y < z, 1, 0)
    total_weight <- sum(w , na.rm = TRUE)
    if (total_weight == 0) return(0)
    watts <- sum(w * indicator * log(z / y), na.rm = TRUE) / total_weight
    p <- w / sum(w)
    theta <- indicator * log(z / y)
    var <- sum(p * (theta - watts)^2) / length(y)
    ic <- sqrt(var) * qnorm(0.975)
    return(c(est = watts, lower = watts - ic, upper = watts + ic))
  }
}
Chakravarty_index <- function(z, y, epsilon = 0.5, w) {
  indicator <- ifelse(y < z, 1, 0)
  if (is.null(w)) {
    poor <- y[y < z]
    if (length(poor) == 0) return(0)
    return(c(est = mean(1 - (poor / z)^epsilon), lower = NA, upper = NA))
  } else {
    total_weight <- sum(w, na.rm = TRUE)
    if (total_weight == 0) return(0)
    chak <- sum(w * indicator * (1 - (y / z)^epsilon), na.rm = TRUE) / total_weight
    p <- w / sum(w)
    theta <- indicator * (1 - (y / z)^epsilon)
    var <- sum(p * (theta - chak)^2) / length(y)
    ic <- sqrt(var) * qnorm(0.975)
    return(c(est = chak, lower = chak - ic, upper = chak + ic))
  }
}
sigma <- function(z, y, w, a) {
  var_part <- (sum(w * ((z - y) / z) * (y <= z), na.rm = TRUE) / sum(w, na.rm = TRUE))^a
  sigma_val <- sqrt(sum(w * (((z - y) / z)^2) * (y <= z), na.rm = TRUE) / sum(w, na.rm = TRUE) - var_part)
  return(sigma_val)
}

##############################
# SECTION : BÉNIN 2018
##############################

setwd("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data")

# Chargement des bases
me_ben2018 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2018_EHCVM_v02_M_Stata/s01_me_ben2018.dta")
welfare_ben2018 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2018_EHCVM_v02_M_Stata/ehcvm_welfare_ben2018.dta")
individu_ben2018 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2018_EHCVM_v02_M_Stata/ehcvm_individu_ben2018.dta")

# Création de l'identifiant ménage
me_ben2018$hh1id <- me_ben2018$vague * 1000000 + me_ben2018$grappe * 1000 + me_ben2018$menage
welfare_ben2018$hh1id <- welfare_ben2018$vague * 1000000 + welfare_ben2018$grappe * 1000 + welfare_ben2018$menage
individu_ben2018$hh1id <- individu_ben2018$vague * 1000000 + individu_ben2018$grappe * 1000 + individu_ben2018$menage

# Sélection et renommage des variables
tri_me_ben2018 <- subset(me_ben2018, select = c("hh1id", "s01q02", "s01q33", "s01q01", "s01q07", "s01q08"))
tri_welfare_ben2018 <- subset(welfare_ben2018, select = c("hhid", "pcexp", "zref", "def_spa", "def_temp", "eqadu1", "dtot", "hhsize", "hhweight"))
tri_individu_ben2018 <- subset(individu_ben2018, select = c("hhid", "lien", "age", "region", "milieu", "sexe", "nation", "mstat"))
names(tri_me_ben2018) <- c("hh1id", "plinkch", "mstapr", "sex_i", "matsit", "livhh")
data_tri_me_ben2018 <- na.omit(tri_me_ben2018)
data_tri_welfare_ben2018 <- na.omit(tri_welfare_ben2018)
data_tri_individu_ben2018 <- na.omit(tri_individu_ben2018)

# Fusion des données
merge_ben2018 <- left_join(data_tri_welfare_ben2018, data_tri_individu_ben2018, by = "hhid")
write_dta(merge_ben2018, "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/merge_ben2018.dta")

### Calcul de la consommation déflatée et individuelle
merge_ben2018$dtotdef_18 <- merge_ben2018$dtot / (merge_ben2018$def_spa * merge_ben2018$def_temp)
merge_ben2018$cons_ind18 <- merge_ben2018$dtotdef_18 / merge_ben2018$hhsize
summary(merge_ben2018$cons_ind18)

## Calcul de la ligne de pauvreté 
mu_ben2018 <- weighted.mean(merge_ben2018$cons_ind18, merge_ben2018$hhweight, na.rm = TRUE)

z_nat <- mean(merge_ben2018$zref)  # en FCFA par an
a <- 0.6
b <- 1/3
z_ben2018 <- max(z_nat, a + b * mu_ben2018)


## Calcul des indices globaux pour Bénin 2018
inc_ben18 <- FGT(z_ben2018, merge_ben2018$cons_ind18, merge_ben2018$hhweight, 0)
prof_ben18 <- FGT(z_ben2018, merge_ben2018$cons_ind18, merge_ben2018$hhweight, 1)
sev_ben18 <- FGT(z_ben2018, merge_ben2018$cons_ind18, merge_ben2018$hhweight, 2)
watts_ben18 <- Watts_index(z_ben2018, merge_ben2018$cons_ind18, merge_ben2018$hhweight)
chak_ben18 <- Chakravarty_index(z_ben2018, merge_ben2018$cons_ind18, 0.5, merge_ben2018$hhweight)
ect_ben18 <- sigma(z_ben2018, merge_ben2018$cons_ind18, merge_ben2018$hhweight, 2)

### Calcul des indices par région
indices_region <- merge_ben2018 %>% 
  group_by(region) %>% 
  summarise(
    z_nat,
    inc_grp = FGT(z_nat, cons_ind18, hhweight, 0)[1],
    prof_grp = FGT(z_nat, cons_ind18, hhweight, 1)[1],
    sev_grp = FGT(z_nat, cons_ind18, hhweight, 2)[1],
    watts_grp = Watts_index(z_nat, cons_ind18, hhweight)[1],
    chak_grp = Chakravarty_index(z_nat, cons_ind18, 0.5, hhweight)[1]
  )
print(indices_region) 


indices_region


### Calcul des indices par milieu
indices_milieu <- merge_ben2018 %>% 
  group_by(milieu) %>% 
  summarise(
    
    inc_grp = FGT(z_nat, cons_ind18, hhweight, 0)[1],
    prof_grp = FGT(z_nat, cons_ind18, hhweight, 1)[1],
    sev_grp = FGT(z_nat, cons_ind18, hhweight, 2)[1],
    watts_grp = Watts_index(z_nat, cons_ind18, hhweight)[1],
    chak_grp = Chakravarty_index(z_nat, cons_ind18, 0.5, hhweight)[1]
  )
print(indices_milieu)

### Calcul des indices par sexe
indices_sexe <- merge_ben2018 %>% 
  group_by(sexe) %>% 
  summarise(
    
    inc_grp = FGT(z_nat, cons_ind18, hhweight, 0)[1],
    prof_grp = FGT(z_nat, cons_ind18, hhweight, 1)[1],
    sev_grp = FGT(z_nat, cons_ind18, hhweight, 2)[1],
    watts_grp = Watts_index(z_nat, cons_ind18, hhweight)[1],
    chak_grp = Chakravarty_index(z_nat, cons_ind18, 0.5, hhweight)[1]
  )
print(indices_sexe)

# Section ajustée par équivalence (si "eqadu1" est présente)
if("eqadu1" %in% names(merge_ben2018)) {
  merge_ben2018$cons_ind_eq <- merge_ben2018$dtotdef_18 / merge_ben2018$eqadu1
  summary(merge_ben2018$cons_ind_eq)
  
  mu_ben18_eq <- mean(merge_ben2018$cons_ind_eq, na.rm = TRUE)
  z_nat_eq <- mean(merge_ben2018$zref, na.rm = TRUE)
  z_ben18_eq <- max(z_nat_eq, a + b * mu_ben18_eq)
  
  inc_ben18_eq <- FGT(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight, 0)
  prof_ben18_eq <- FGT(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight, 1)
  sev_ben18_eq <- FGT(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight, 2)
  watts_ben18_eq <- Watts_index(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight)
  chak_ben18_eq <- Chakravarty_index(z_ben18_eq, merge_ben2018$cons_ind_eq, 0.5, merge_ben2018$hhweight)
  
  cat("Indices ajustés (avec équivalence) pour Bénin 2018 :\n")
  print(c(incidence = inc_ben18_eq[1], profondeur = prof_ben18_eq[1],
          severite = sev_ben18_eq[1], Watts = watts_ben18_eq[1], Chakravarty = chak_ben18_eq[1]))
} else {
  message("La variable 'eqadu1' n'est pas présente dans la base Bénin 2018.")
}

#########################
# SECTION : BÉNIN 2021
#########################

setwd("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data")

# Chargement des bases pour Bénin 2021
me_ben2021 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2021_EHCVM-2_v01_M_STATA14/s01_me_ben2021.dta")
welfare_ben2021 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2021_EHCVM-2_v01_M_STATA14/ehcvm_welfare_ben2021.dta")
individu_ben2021 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2021_EHCVM-2_v01_M_STATA14/ehcvm_individu_ben2021.dta")

me_ben2021$hh1id <- me_ben2021$vague * 1000000 + me_ben2021$grappe * 1000 + me_ben2021$menage
welfare_ben2021$hh1id <- welfare_ben2021$vague * 1000000 + welfare_ben2021$grappe * 1000 + welfare_ben2021$menage
individu_ben2021$hh1id <- individu_ben2021$vague * 1000000 + individu_ben2021$grappe * 1000 + individu_ben2021$menage

tri_me_ben2021 <- subset(me_ben2021, select = c("hh1id", "s01q02", "s01q33", "s01q01", "s01q07", "s01q08"))
tri_welfare_ben2021 <- subset(welfare_ben2021, select = c("hhid", "pcexp", "zref", "def_spa", "def_temp", "eqadu1", "dtot", "hhsize", "hhweight"))
tri_individu_ben2021 <- subset(individu_ben2021, select = c("hhid", "lien", "age", "departement",  "milieu", "sexe", "nation", "mstat"))
names(tri_me_ben2021) <- c("hh1id", "plinkch", "mstapr", "sex_i", "matsit", "livhh")
data_tri_me_ben2021 <- na.omit(tri_me_ben2021)
data_tri_welfare_ben2021 <- na.omit(tri_welfare_ben2021)
data_tri_individu_ben2021 <- na.omit(tri_individu_ben2021)

merge_ben2021 <- left_join(data_tri_welfare_ben2021, data_tri_individu_ben2021, by = "hhid")
write_dta(merge_ben2021, "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/merge_ben2021.dta")

merge_ben2021$dtotdef_21 <- merge_ben2021$dtot / (merge_ben2021$def_spa * merge_ben2021$def_temp)
merge_ben2021$cons_ind21 <- merge_ben2021$dtotdef_21 / merge_ben2021$hhsize
summary(merge_ben2021$cons_ind21)

mu_ben2021 <- weighted.mean(merge_ben2021$cons_ind21, merge_ben2021$hhweight, na.rm = TRUE)

z_nat_21 <- mean(merge_ben2021$zref)
z_ben2021 <- max(z_nat_21, a + b * mu_ben2021)

inc_ben2021 <- FGT(z_ben2021, merge_ben2021$cons_ind21, merge_ben2021$hhweight, 0)
prof_ben2021 <- FGT(z_ben2021, merge_ben2021$cons_ind21, merge_ben2021$hhweight, 1)
sev_ben2021 <- FGT(z_ben2021, merge_ben2021$cons_ind21, merge_ben2021$hhweight, 2)
watts_ben2021 <- Watts_index(z_ben2021, merge_ben2021$cons_ind21, merge_ben2021$hhweight)
chak_ben2021 <- Chakravarty_index(z_ben2021, merge_ben2021$cons_ind21, 0.5, merge_ben2021$hhweight)

### Indices par région (Bénin 2021)
indices_region_ben21 <- merge_ben2021 %>% 
  group_by(departement) %>% 
  summarise(
    
    z_nat_21,
    inc_grp = FGT(z_nat_21, cons_ind21, hhweight, 0)[1],
    prof_grp = FGT(z_nat_21, cons_ind21, hhweight, 1)[1],
    sev_grp = FGT(z_nat_21, cons_ind21, hhweight, 2)[1],
    watts_grp = Watts_index(z_nat_21, cons_ind21, hhweight)[1],
    chak_grp = Chakravarty_index(z_nat_21, cons_ind21, 0.5, hhweight)[1]
  )
print(indices_region_ben21)


### Indices par milieu (Bénin 2021)
indices_milieu_ben21 <- merge_ben2021 %>% 
  group_by(milieu) %>% 
  summarise(
    
    z_nat_21,
    inc_grp = FGT(z_nat_21, cons_ind21, hhweight, 0)[1],
    prof_grp = FGT(z_nat_21, cons_ind21, hhweight, 1)[1],
    sev_grp = FGT(z_nat_21, cons_ind21, hhweight, 2)[1],
    watts_grp = Watts_index(z_nat_21, cons_ind21, hhweight)[1],
    chak_grp = Chakravarty_index(z_nat_21, cons_ind21, 0.5, hhweight)[1]
  )
print(indices_milieu_ben21)

### Indices par sexe (Bénin 2021)
indices_sexe_ben21 <- merge_ben2021 %>% 
  group_by(sexe) %>% 
  summarise(
    
    z_nat_21,
    inc_grp = FGT(z_nat_21, cons_ind21, hhweight, 0)[1],
    prof_grp = FGT(z_nat_21, cons_ind21, hhweight, 1)[1],
    sev_grp = FGT(z_nat_21, cons_ind21, hhweight, 2)[1],
    watts_grp = Watts_index(z_nat_21, cons_ind21, hhweight)[1],
    chak_grp = Chakravarty_index(z_nat_21, cons_ind21, 0.5, hhweight)[1]
  )
print(indices_sexe_ben21)

### Section ajustée par équivalence (Bénin 2021)
if("eqadu1" %in% names(merge_ben2021)) {
  merge_ben2021$cons_ind_eq <- merge_ben2021$dtotdef_21 / merge_ben2021$eqadu1
  mu_ben2021_eq <- mean(merge_ben2021$cons_ind_eq, na.rm = TRUE)
  z_nat_eq_21 <- mean(merge_ben2021$zref, na.rm = TRUE)
  z_ben2021_eq <- max(z_nat_eq_21, a + b * mu_ben2021_eq)
  
  inc_ben2021_eq <- FGT(z_ben2021_eq, merge_ben2021$cons_ind_eq, merge_ben2021$hhweight, 0)
  prof_ben2021_eq <- FGT(z_ben2021_eq, merge_ben2021$cons_ind_eq, merge_ben2021$hhweight, 1)
  sev_ben2021_eq <- FGT(z_ben2021_eq, merge_ben2021$cons_ind_eq, merge_ben2021$hhweight, 2)
  watts_ben2021_eq <- Watts_index(z_ben2021_eq, merge_ben2021$cons_ind_eq, merge_ben2021$hhweight)
  chak_ben2021_eq <- Chakravarty_index(z_ben2021_eq, merge_ben2021$cons_ind_eq, 0.5, merge_ben2021$hhweight)
  
  cat("Indices ajustés (avec équivalence) pour Bénin 2021 :\n")
  print(c(incidence = inc_ben2021_eq[1], profondeur = prof_ben2021_eq[1],
          severite = sev_ben2021_eq[1], Watts = watts_ben2021_eq[1], Chakravarty = chak_ben2021_eq[1]))
} else {
  message("La variable 'eqadu1' n'est pas présente dans la base Bénin 2021.")
}

#########################
# SECTION : TOGO 2018
#########################

setwd("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data")

me_tog2018 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/TGO_2018_EHCVM_v02_M_Stata/s01_me_tgo2018.dta")
welfare_tog2018 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/TGO_2018_EHCVM_v02_M_Stata/ehcvm_welfare_tgo2018.dta")
individu_tog2018 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/TGO_2018_EHCVM_v02_M_Stata/ehcvm_individu_tgo2018.dta")

me_tog2018$hh1id <- me_tog2018$vague * 1000000 + me_tog2018$grappe * 1000 + me_tog2018$menage
welfare_tog2018$hh1id <- welfare_tog2018$vague * 1000000 + welfare_tog2018$grappe * 1000 + welfare_tog2018$menage
individu_tog2018$hh1id <- individu_tog2018$vague * 1000000 + individu_tog2018$grappe * 1000 + individu_tog2018$menage

tri_me_tog2018 <- subset(me_tog2018, select = c("hh1id", "s01q02", "s01q33", "s01q01", "s01q07", "s01q08"))
tri_welfare_tog2018 <- subset(welfare_tog2018, select = c("hhid", "pcexp", "zref", "def_spa", "def_temp", "eqadu1", "dtot", "hhsize", "hhweight"))
tri_individu_tog2018 <- subset(individu_tog2018, select = c("hhid", "lien", "age", "region", "milieu", "sexe", "nation", "mstat"))
names(tri_me_tog2018) <- c("hh1id", "plinkch", "mstapr", "sex_i", "matsit", "livhh")
data_tri_me_tog2018 <- na.omit(tri_me_tog2018)
data_tri_welfare_tog2018 <- na.omit(tri_welfare_tog2018)
data_tri_individu_tog2018 <- na.omit(tri_individu_tog2018)

merge_tog2018 <- left_join(data_tri_welfare_tog2018, data_tri_individu_tog2018, by = "hhid")
write_dta(merge_tog2018, "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/merge_tog2018.dta")

merge_tog2018$dtotdef_18 <- merge_tog2018$dtot / (merge_tog2018$def_spa * merge_tog2018$def_temp)
merge_tog2018$cons_ind18 <- merge_tog2018$dtotdef_18 / merge_tog2018$hhsize
summary(merge_tog2018$cons_ind18)

mu_tog2018 <- weighted.mean(merge_tog2018$cons_ind18, merge_tog2018$hhweight, na.rm = TRUE)
z_nat_tog18 <- mean(merge_tog2018$zref)
z_tog2018 <- max(z_nat_tog18, a + b * mu_tog2018)

inc_tog2018 <- FGT(z_tog2018, merge_tog2018$cons_ind18, merge_tog2018$hhweight, 0)
prof_tog2018 <- FGT(z_tog2018, merge_tog2018$cons_ind18, merge_tog2018$hhweight, 1)
sev_tog2018 <- FGT(z_tog2018, merge_tog2018$cons_ind18, merge_tog2018$hhweight, 2)
watts_tog2018 <- Watts_index(z_tog2018, merge_tog2018$cons_ind18, merge_tog2018$hhweight)
chak_tog2018 <- Chakravarty_index(z_tog2018, merge_tog2018$cons_ind18, 0.5, merge_tog2018$hhweight)

### Indices par région (Togo 2018)
indices_region_tog18 <- merge_tog2018 %>% 
  group_by(region) %>% 
  summarise(
    
    z_tog2018,
    inc_grp = FGT(z_tog2018, cons_ind18, hhweight, 0)[1],
    prof_grp = FGT(z_tog2018, cons_ind18, hhweight, 1)[1],
    sev_grp = FGT(z_tog2018, cons_ind18, hhweight, 2)[1],
    watts_grp = Watts_index(z_tog2018, cons_ind18, hhweight)[1],
    chak_grp = Chakravarty_index(z_tog2018, cons_ind18, 0.5, hhweight)[1]
  )
print(indices_region_tog18)

### Indices par milieu (Togo 2018)
indices_milieu_tog18 <- merge_tog2018 %>% 
  group_by(milieu) %>% 
  summarise(
    
    z_tog2018,
    inc_grp = FGT(z_tog2018, cons_ind18, hhweight, 0)[1],
    prof_grp = FGT(z_tog2018, cons_ind18, hhweight, 1)[1],
    sev_grp = FGT(z_tog2018, cons_ind18, hhweight, 2)[1],
    watts_grp = Watts_index(z_tog2018, cons_ind18, hhweight)[1],
    chak_grp = Chakravarty_index(z_tog2018, cons_ind18, 0.5, hhweight)[1]
  )
print(indices_milieu_tog18)

### Indices par sexe (Togo 2018)
indices_sexe_tog18 <- merge_tog2018 %>% 
  group_by(sexe) %>% 
  summarise(
    
    z_tog2018,
    inc_grp = FGT(z_tog2018, cons_ind18, hhweight, 0)[1],
    prof_grp = FGT(z_tog2018, cons_ind18, hhweight, 1)[1],
    sev_grp = FGT(z_tog2018, cons_ind18, hhweight, 2)[1],
    watts_grp = Watts_index(z_tog2018, cons_ind18, hhweight)[1],
    chak_grp = Chakravarty_index(z_tog2018, cons_ind18, 0.5, hhweight)[1]
  )
print(indices_sexe_tog18)

### Section ajustée par équivalence (Togo 2018)
if("eqadu1" %in% names(merge_tog2018)) {
  merge_tog2018$cons_ind_eq <- merge_tog2018$dtotdef_18 / merge_tog2018$eqadu1
  mu_tog2018_eq <- mean(merge_tog2018$cons_ind_eq, na.rm = TRUE)
  z_nat_eq_tog18 <- mean(merge_tog2018$zref, na.rm = TRUE)
  z_tog2018_eq <- max(z_nat_eq_tog18, a + b * mu_tog2018_eq)
  
  inc_tog2018_eq <- FGT(z_tog2018_eq, merge_tog2018$cons_ind_eq, merge_tog2018$hhweight, 0)
  prof_tog2018_eq <- FGT(z_tog2018_eq, merge_tog2018$cons_ind_eq, merge_tog2018$hhweight, 1)
  sev_tog2018_eq <- FGT(z_tog2018_eq, merge_tog2018$cons_ind_eq, merge_tog2018$hhweight, 2)
  watts_tog2018_eq <- Watts_index(z_tog2018_eq, merge_tog2018$cons_ind_eq, merge_tog2018$hhweight)
  chak_tog2018_eq <- Chakravarty_index(z_tog2018_eq, merge_tog2018$cons_ind_eq, 0.5, merge_tog2018$hhweight)
  
  cat("Indices ajustés (avec équivalence) pour Togo 2018 :\n")
  print(c(incidence = inc_tog2018_eq[1], profondeur = prof_tog2018_eq[1],
          severite = sev_tog2018_eq[1], Watts = watts_tog2018_eq[1], Chakravarty = chak_tog2018_eq[1]))
} else {
  message("La variable 'eqadu1' n'est pas présente dans la base Togo 2018.")
}

#########################
# SECTION : TOGO 2021
#########################

setwd("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data")

me_tog2021 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/TGO_2021_EHCVM-2_v01_M_STATA14/s01_me_tgo2021.dta")
welfare_tog2021 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/TGO_2021_EHCVM-2_v01_M_STATA14/ehcvm_welfare_tgo2021.dta")
individu_tog2021 <- read_dta("C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/TGO_2021_EHCVM-2_v01_M_STATA14/ehcvm_individu_tgo2021.dta")

me_tog2021$hh1id <- me_tog2021$vague * 1000000 + me_tog2021$grappe * 1000 + me_tog2021$menage
welfare_tog2021$hh1id <- welfare_tog2021$vague * 1000000 + welfare_tog2021$grappe * 1000 + welfare_tog2021$menage
individu_tog2021$hh1id <- individu_tog2021$vague * 1000000 + individu_tog2021$grappe * 1000 + individu_tog2021$menage

tri_me_tog2021 <- subset(me_tog2021, select = c("hh1id", "s01q02", "s01q33", "s01q01", "s01q07", "s01q08"))
tri_welfare_tog2021 <- subset(welfare_tog2021, select = c("hhid", "pcexp", "zref", "def_spa", "def_temp", "eqadu1", "dtot", "hhsize", "hhweight"))
tri_individu_tog2021 <- subset(individu_tog2021, select = c("hhid", "lien", "age", "region", "milieu", "sexe", "nation", "mstat"))
names(tri_me_tog2021) <- c("hh1id", "plinkch", "mstapr", "sex_i", "matsit", "livhh")
data_tri_me_tog2021 <- na.omit(tri_me_tog2021)
data_tri_welfare_tog2021 <- na.omit(tri_welfare_tog2021)
data_tri_individu_tog2021 <- na.omit(tri_individu_tog2021)

merge_tog2021 <- left_join(data_tri_welfare_tog2021, data_tri_individu_tog2021, by = "hhid")
write_dta(merge_tog2021, "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/projet R/data/merge_tog2021.dta")

merge_tog2021$dtotdef_21 <- merge_tog2021$dtot / (merge_tog2021$def_spa * merge_tog2021$def_temp)
merge_tog2021$cons_ind21 <- merge_tog2021$dtotdef_21 / merge_tog2021$hhsize
summary(merge_tog2021$cons_ind21)

mu_tog2021 <- weighted.mean(merge_tog2021$cons_ind21, merge_tog2021$hhweight, na.rm = TRUE)
z_nat_tog21 <- mean(merge_tog2021$zref)
z_tog2021 <- max(z_nat_tog21, a + b * mu_tog2021)

inc_tog2021 <- FGT(z_tog2021, merge_tog2021$cons_ind21, merge_tog2021$hhweight, 0)
prof_tog2021 <- FGT(z_tog2021, merge_tog2021$cons_ind21, merge_tog2021$hhweight, 1)
sev_tog2021 <- FGT(z_tog2021, merge_tog2021$cons_ind21, merge_tog2021$hhweight, 2)
watts_tog2021 <- Watts_index(z_tog2021, merge_tog2021$cons_ind21, merge_tog2021$hhweight)
chak_tog2021 <- Chakravarty_index(z_tog2021, merge_tog2021$cons_ind21, 0.5, merge_tog2021$hhweight)

### Indices par région (Togo 2021)
indices_region_tog21 <- merge_tog2021 %>% 
  group_by(region) %>% 
  summarise(
    
    z_tog2021,
    inc_grp = FGT(z_tog2021, cons_ind21, hhweight, 0)[1],
    prof_grp = FGT(z_tog2021, cons_ind21, hhweight, 1)[1],
    sev_grp = FGT(z_tog2021, cons_ind21, hhweight, 2)[1],
    watts_grp = Watts_index(z_tog2021, cons_ind21, hhweight)[1],
    chak_grp = Chakravarty_index(z_tog2021, cons_ind21, 0.5, hhweight)[1]
  )
indices_region_tog21

### Indices par milieu (Togo 2021)
indices_milieu_tog21 <- merge_tog2021 %>% 
  group_by(milieu) %>% 
  summarise(
    
    z_tog2021,
    inc_grp = FGT(z_tog2021, cons_ind21, hhweight, 0)[1],
    prof_grp = FGT(z_tog2021, cons_ind21, hhweight, 1)[1],
    sev_grp = FGT(z_tog2021, cons_ind21, hhweight, 2)[1],
    watts_grp = Watts_index(z_tog2021, cons_ind21, hhweight)[1],
    chak_grp = Chakravarty_index(z_tog2021, cons_ind21, 0.5, hhweight)[1]
  )
print(indices_milieu_tog21)

### Indices par sexe (Togo 2021)
indices_sexe_tog21 <- merge_tog2021 %>% 
  group_by(sexe) %>% 
  summarise(
    
    z_tog2021,
    inc_grp = FGT(z_tog2021, cons_ind21, hhweight, 0)[1],
    prof_grp = FGT(z_tog2021, cons_ind21, hhweight, 1)[1],
    sev_grp = FGT(z_tog2021, cons_ind21, hhweight, 2)[1],
    watts_grp = Watts_index(z_tog2021, cons_ind21, hhweight)[1],
    chak_grp = Chakravarty_index(z_tog2021, cons_ind21, 0.5, hhweight)[1]
  )
print(indices_sexe_tog21)

### Section ajustée par équivalence (Togo 2021)
if("eqadu1" %in% names(merge_tog2021)) {
  merge_tog2021$cons_ind_eq <- merge_tog2021$dtotdef_21 / merge_tog2021$eqadu1
  mu_tog2021_eq <- mean(merge_tog2021$cons_ind_eq, na.rm = TRUE)
  z_nat_eq_tog21 <- mean(merge_tog2021$zref, na.rm = TRUE)
  z_tog2021_eq <- max(z_nat_eq_tog21, a + b * mu_tog2021_eq)
  
  inc_tog2021_eq <- FGT(z_tog2021_eq, merge_tog2021$cons_ind_eq, merge_tog2021$hhweight, 0)
  prof_tog2021_eq <- FGT(z_tog2021_eq, merge_tog2021$cons_ind_eq, merge_tog2021$hhweight, 1)
  sev_tog2021_eq <- FGT(z_tog2021_eq, merge_tog2021$cons_ind_eq, merge_tog2021$hhweight, 2)
  watts_tog2021_eq <- Watts_index(z_tog2021_eq, merge_tog2021$cons_ind_eq, merge_tog2021$hhweight)
  chak_tog2021_eq <- Chakravarty_index(z_tog2021_eq, merge_tog2021$cons_ind_eq, 0.5, merge_tog2021$hhweight)
  
  cat("Indices ajustés (avec équivalence) pour Togo 2021 :\n")
  print(c(incidence = inc_tog2021_eq[1], profondeur = prof_tog2021_eq[1],
          severite = sev_tog2021_eq[1], Watts = watts_tog2021_eq[1], Chakravarty = chak_tog2021_eq[1]))
} else {
  message("La variable 'eqadu1' n'est pas présente dans la base Togo 2021.")
}

inc_ben18_eq <- FGT(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight, 0)
prof_ben18_eq <- FGT(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight, 1)
sev_ben18_eq <- FGT(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight, 2)
watts_ben18_eq <- Watts_index(z_ben18_eq, merge_ben2018$cons_ind_eq, merge_ben2018$hhweight)
chak_ben18_eq <- Chakravarty_index(z_ben18_eq, merge_ben2018$cons_ind_eq, 0.5, merge_ben2018$hhweight)

global_indices <- tibble(
  Country = c("Bénin", "Bénin", "Togo", "Togo"),
  Year = c(2018, 2021, 2018, 2021),
  Incidence = c(inc_ben18[1], inc_ben2021[1], inc_tog2018[1], inc_tog2021[1]),
  Incidence_lower = c(inc_ben18[2], inc_ben2021[2], inc_tog2018[2], inc_tog2021[2]),
  Incidence_upper = c(inc_ben18[3], inc_ben2021[3], inc_tog2018[3], inc_tog2021[3]),
  prof = c(prof_ben18[1], prof_ben2021[1], prof_tog2018[1], prof_tog2021[1]),
  prof_lower = c(prof_ben18[2], prof_ben2021[2], prof_tog2018[2], prof_tog2021[2]),
  prof_upper = c(prof_ben18[3], prof_ben2021[3], prof_tog2018[3], prof_tog2021[3]),
  Severity = c(sev_ben18[1], sev_ben2021[1], sev_tog2018[1], sev_tog2021[1]),
  Severity_lower = c(sev_ben18[2], sev_ben2021[2], sev_tog2018[2], sev_tog2021[2]),
  Severity_upper = c(sev_ben18[3], sev_ben2021[3], sev_tog2018[3], sev_tog2021[3]),
  Watts = c(watts_ben18[1], watts_ben2021[1], watts_tog2018[1], watts_tog2021[1]),
  Watts_lower = c(watts_ben18[2], watts_ben2021[2], watts_tog2018[2], watts_tog2021[2]),
  Watts_upper = c(watts_ben18[3], watts_ben2021[3], watts_tog2018[3], watts_tog2021[3]),
  Chakravarty = c(chak_ben18[1], chak_ben2021[1], chak_tog2018[1], chak_tog2021[1]),
  Chakravarty_lower = c(chak_ben18[2], chak_ben2021[2], chak_tog2018[2], chak_tog2021[2]),
  Chakravarty_upper = c(chak_ben18[3], chak_ben2021[3], chak_tog2018[3], chak_tog2021[3])
)

View(global_indices)

global_indices_eq <- tibble(
  Country = c("Bénin", "Bénin", "Togo", "Togo"),
  Year = c(2018, 2021, 2018, 2021),
  Incidence = c(inc_ben18_eq[1], inc_ben2021_eq[1], inc_tog2018_eq[1], inc_tog2021_eq[1]),
  Incidence_lower = c(inc_ben18_eq[2], inc_ben2021_eq[2], inc_tog2018_eq[2], inc_tog2021_eq[2]),
  Incidence_upper = c(inc_ben18_eq[3], inc_ben2021_eq[3], inc_tog2018_eq[3], inc_tog2021_eq[3]),
  prof     = c(prof_ben18_eq[1], prof_ben2021_eq[1], prof_tog2018_eq[1], prof_tog2021_eq[1]),
  prof_lower = c(prof_ben18_eq[2], prof_ben2021_eq[2], prof_tog2018_eq[2], prof_tog2021_eq[2]),
  prof_upper  = c(prof_ben18_eq[3], prof_ben2021_eq[3], prof_tog2018_eq[3], prof_tog2021_eq[3]),
  Severity  = c(sev_ben18_eq[1], sev_ben2021_eq[1], sev_tog2018_eq[1], sev_tog2021_eq[1]),
  Severity_lower  = c(sev_ben18_eq[2], sev_ben2021_eq[2], sev_tog2018_eq[2], sev_tog2021_eq[2]),
  Severity_upper = c(sev_ben18_eq[3], sev_ben2021_eq[3], sev_tog2018_eq[3], sev_tog2021_eq[3]),
  Watts     = c(watts_ben18_eq[1], watts_ben2021_eq[1], watts_tog2018_eq[1], watts_tog2021_eq[1]),
  Watts_lower = c(watts_ben18_eq[2], watts_ben2021_eq[2], watts_tog2018_eq[2], watts_tog2021_eq[2]),
  Watts_upper = c(watts_ben18_eq[3], watts_ben2021_eq[3], watts_tog2018_eq[3], watts_tog2021_eq[3]),
  Chakravarty = c(chak_ben18_eq[1], chak_ben2021_eq[1], chak_tog2018_eq[1], chak_tog2021_eq[1]),
  Chakravarty_lower = c(chak_ben18_eq[2], chak_ben2021_eq[2], chak_tog2018_eq[2], chak_tog2021_eq[2]),
  Chakravarty_upper = c(chak_ben18_eq[3], chak_ben2021_eq[3], chak_tog2018_eq[3], chak_tog2021_eq[3])
)

# Transformation en format long pour les indicateurs globaux et representation graphique
global_long <- global_indices %>% 
  pivot_longer(
    cols = c("Incidence", "prof", "Severity", "Watts", "Chakravarty"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  left_join(
    global_indices %>% 
      pivot_longer(
        cols = c("Incidence_lower", "prof_lower", "Severity_lower", "Watts_lower", "Chakravarty_lower"),
        names_to = "Indicator_lower",
        values_to = "Lower"
      ) %>% 
      mutate(Indicator = case_when(
        Indicator_lower == "Incidence_lower" ~ "Incidence",
        Indicator_lower == "prof_lower" ~ "prof",
        Indicator_lower == "Severity_lower" ~ "Severity",
        Indicator_lower == "Watts_lower" ~ "Watts",
        Indicator_lower == "Chakravarty_lower" ~ "Chakravarty"
      )),
    by = c("Country", "Year", "Indicator")
  ) %>% 
  left_join(
    global_indices %>% 
      pivot_longer(
        cols = c("Incidence_upper", "prof_upper", "Severity_upper", "Watts_upper", "Chakravarty_upper"),
        names_to = "Indicator_upper",
        values_to = "Upper"
      ) %>% 
      mutate(Indicator = case_when(
        Indicator_upper == "Incidence_upper" ~ "Incidence",
        Indicator_upper == "prof_upper" ~ "prof",
        Indicator_upper == "Severity_upper" ~ "Severity",
        Indicator_upper == "Watts_upper" ~ "Watts",
        Indicator_upper == "Chakravarty_upper" ~ "Chakravarty"
      )),
    by = c("Country", "Year", "Indicator")
  )

ggplot(global_long, aes(x = Indicator, y = Estimate, fill = Country)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), 
                position = position_dodge(width = 0.9), width = 0.2) +
  facet_wrap(~ Year, ncol = 1) +
  labs(title = "Comparaison des indices globaux de pauvreté par pays et par année",
       x = "Indicateur",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

######Evolution entre 2018 et 2021 (ponctuel)
ggplot(global_long, aes(x = factor(Year), y = Estimate, group = Country, color = Country)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2) +
  facet_wrap(~ Indicator, scales = "free_y") +
  labs(title = "Évolution des indices globaux de pauvreté (2018-2021)",
       x = "Année",
       y = "Valeur de l'indice") +
  theme_minimal()

####### index with eq

global_long_eq <- global_indices_eq %>% 
  pivot_longer(
    cols = c("Incidence", "prof", "Severity", "Watts", "Chakravarty"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  left_join(
    global_indices_eq %>% 
      pivot_longer(
        cols = c("Incidence_lower", "prof_lower", "Severity_lower", "Watts_lower", "Chakravarty_lower"),
        names_to = "Indicator_lower",
        values_to = "Lower"
      ) %>% 
      mutate(Indicator = case_when(
        Indicator_lower == "Incidence_lower" ~ "Incidence",
        Indicator_lower == "prof_lower" ~ "prof",
        Indicator_lower == "Severity_lower" ~ "Severity",
        Indicator_lower == "Watts_lower" ~ "Watts",
        Indicator_lower == "Chakravarty_lower" ~ "Chakravarty"
      )),
    by = c("Country", "Year", "Indicator")
  ) %>% 
  left_join(
    global_indices_eq %>% 
      pivot_longer(
        cols = c("Incidence_upper", "prof_upper", "Severity_upper", "Watts_upper", "Chakravarty_upper"),
        names_to = "Indicator_upper",
        values_to = "Upper"
      ) %>% 
      mutate(Indicator = case_when(
        Indicator_upper == "Incidence_upper" ~ "Incidence",
        Indicator_upper == "prof_upper" ~ "prof",
        Indicator_upper == "Severity_upper" ~ "Severity",
        Indicator_upper == "Watts_upper" ~ "Watts",
        Indicator_upper == "Chakravarty_upper" ~ "Chakravarty"
      )),
    by = c("Country", "Year", "Indicator")
  )

ggplot(global_long_eq, aes(x = Indicator, y = Estimate, fill = Country)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), 
                position = position_dodge(width = 0.9), width = 0.2) +
  facet_wrap(~ Year, ncol = 1) +
  labs(title = "Comparaison des indices globaux de pauvreté (ajuste avec equivalence) par pays et par année",
       x = "Indicateur",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
######Evolution entre 2018 et 2021 (ponctuel) avec eq

ggplot(global_long_eq, aes(x = factor(Year), y = Estimate, group = Country, color = Country)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2) +
  facet_wrap(~ Indicator, scales = "free_y") +
  labs(title = "Évolution des indices globaux de pauvreté (ajuste avec equivalence) 2018-2021",
       x = "Année",
       y = "Valeur de l'indice") +
  theme_minimal()

# 5. Indices par région
###############################

#Benin 2018
indices_region_long <- indices_region %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Value"
  ) %>%
  mutate(Country = "Bénin", Year = 2018)

region_labels <- setNames(indices_region$region, indices_region$region)
region_labels

ggplot(indices_region_long, aes(x = factor(region, levels = unique(region)), y = Value, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) + 
  geom_text(aes(label = round(Value, 2)), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par région (Bénin 2018)",
       x = "Région",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  facet_grid(Country ~ Year) + 
  scale_x_discrete(labels = region_labels)

#Benin 2021
indices_region_ben2021_long <- indices_region_ben21 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Bénin", Year = 2021)

region_labels_ben21 <- setNames(indices_region_ben21$departement, indices_region_ben21$departement)

graph_region_ben2021 <- ggplot(indices_region_ben2021_long, 
                               aes(x = factor(departement, levels = unique(departement)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par région (Bénin 2021)",
       x = "Région",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  facet_grid(Country ~ Year) +
  scale_x_discrete(labels = region_labels_ben21)
graph_region_ben2021

#togo 2018
indices_region_tog2018_long <- indices_region_tog18 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Togo", Year = 2018)

region_labels_tog2018 <- setNames(indices_region_tog18$region, indices_region_tog18$region)

graph_region_tog2018 <- ggplot(indices_region_tog2018_long, 
                               aes(x = factor(region, levels = unique(region)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par région (Togo 2018)",
       x = "Région",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  facet_grid(Country ~ Year) +
  scale_x_discrete(labels = region_labels_tog2018)
graph_region_tog2018

#Togo 2021
indices_region_tog2021_long <- indices_region_tog21 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Togo", Year = 2021)

region_labels_tog2021 <- setNames(indices_region_tog21$region, indices_region_tog21$region)

graph_region_tog2021 <- ggplot(indices_region_tog2021_long, 
                               aes(x = factor(region, levels = unique(region)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par région (Togo 2021)",
       x = "Région",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  facet_grid(Country ~ Year) +
  scale_x_discrete(labels = region_labels_tog2021)
graph_region_tog2021



# 6. Indices par milieu
###############################
# Transformer les données en format long
indices_milieu_long <- indices_milieu %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp", "watts_grp", "chak_grp"),  
    names_to = "Indicator",
    values_to = "Value"
  ) %>%
  mutate(Country = "Bénin", Year = 2018)

# Créer le graphique
graph <- ggplot(indices_milieu_long, aes(x = milieu, y = Value, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Value, 2)), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par milieu (Bénin 2018)",
       x = "Milieu",
       y = "Valeur de l'indice") +
  theme_minimal() +
  facet_grid(Country ~ Year)
graph 

#milieu benin 2021

indices_milieu_long <- indices_milieu_ben21 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp", "watts_grp", "chak_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Bénin", Year = 2021)

graph_milieu_ben21 <- ggplot(indices_milieu_long, aes(x = factor(milieu, levels = unique(milieu)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par milieu (Bénin 21)",
       x = "Milieu",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  facet_grid(Country ~ Year)
graph_milieu_ben21

#milieu Togo 2018

indices_milieu_long <- indices_milieu_tog18 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp", "watts_grp", "chak_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Togo", Year = 2018)

graph_milieu_tog18 <- ggplot(indices_milieu_long, aes(x = factor(milieu, levels = unique(milieu)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par milieu (Togo 2018)",
       x = "Milieu",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  facet_grid(Country ~ Year)

graph_milieu_tog18

#milieu Togo 2021

indices_milieu_long <- indices_milieu_tog21 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp", "watts_grp", "chak_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Togo", Year = 2021)

graph_milieu_tog21 <- ggplot(indices_milieu_long, aes(x = factor(milieu, levels = unique(milieu)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par milieu (Togo 2021)",
       x = "Milieu",
       y = "Valeur de l'indice") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  facet_grid(Country ~ Year)
graph_milieu_tog21

# 7. Indices par sexe
###############################
# Le tableau indices_sexe doit contenir : Country, Year, sexe, inc_grp, prof_grp, sev_grp
indices_sexe_long <- indices_sexe %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Value"
  ) %>%
  mutate(Country = "Bénin", Year = 2018)

ggplot(indices_sexe_long, aes(x = factor(sexe, levels = unique(sexe)), y = Value, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Value, 2)), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par sexe (Bénin 2018)",
       x = "Sexe",
       y = "Valeur de l'indice") +
  theme_minimal() +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  facet_grid(Country ~ Year) + scale_x_discrete(labels = c("1" = "Masculin", "2" = "Femminin"))

#sexe benin 2021

indices_sexe_long <- indices_sexe_ben21 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Bénin", Year = 2021)

# Définir les labels pour les sexes
sexe_labels <- c("1" = "Masculin", "2" = "Féminin")

graph_sexe_ben2021 <- ggplot(indices_sexe_long, aes(x = factor(sexe, levels = unique(sexe)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par sexe (Bénin 2021)",
       x = "Sexe",
       y = "Valeur de l'indice") +
  scale_x_discrete(labels = sexe_labels) +
  theme_minimal() +
  facet_grid(Country ~ Year)
graph_sexe_ben2021

#sexe togo 2018

indices_sexe_long <- indices_sexe_tog18 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Togo", Year = 2018)

# Définir les labels pour les sexes
sexe_labels <- c("1" = "Masculin", "2" = "Féminin")

graph_sexe_tog18 <- ggplot(indices_sexe_long, aes(x = factor(sexe, levels = unique(sexe)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par sexe (Togo 2018)",
       x = "Sexe",
       y = "Valeur de l'indice") +
  scale_x_discrete(labels = sexe_labels) +
  theme_minimal() +
  facet_grid(Country ~ Year)
graph_sexe_tog18

#sexe togo 2021

indices_sexe_long <- indices_sexe_tog21 %>% 
  pivot_longer(
    cols = c("inc_grp", "prof_grp", "sev_grp"),
    names_to = "Indicator",
    values_to = "Estimate"
  ) %>% 
  mutate(Country = "Togo", Year = 2021)

# Définir les labels pour les sexes
sexe_labels <- c("1" = "Masculin", "2" = "Féminin")

graph_sexe_tog21 <- ggplot(indices_sexe_long, aes(x = factor(sexe, levels = unique(sexe)), y = Estimate, fill = Indicator)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Estimate, 2)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3) +
  labs(title = "Indices de pauvreté par sexe (Togo 2021)",
       x = "Sexe",
       y = "Valeur de l'indice") +
  scale_x_discrete(labels = sexe_labels) +
  theme_minimal() +
  facet_grid(Country ~ Year)
graph_sexe_tog21







##############################
# DOMINANCE STOCHASTIQUE PAR GROUPE
##############################


# Fonction de dominance stochastique d'ordre 1
dominance_premier_ordre <- function(data, groupe_var, z_sequence, pays, annee) {
  
  groupes <- unique(data[[groupe_var]])
  results <- list()
  
  for(i in 1:(length(groupes)-1)) {
    for(j in (i+1):length(groupes)) {
      groupe1 <- data[data[[groupe_var]] == groupes[i], ]
      groupe2 <- data[data[[groupe_var]] == groupes[j], ]
      
      fgt1 <- sapply(z_sequence, function(z) FGT(z, groupe1$y, groupe1$w, 0)["est"])
      fgt2 <- sapply(z_sequence, function(z) FGT(z, groupe2$y, groupe2$w, 0)["est"])
      
      dominance <- if(all(fgt1 <= fgt2)) {
        paste(groupes[j], "domine", groupes[i])
      } else if(all(fgt2 <= fgt1)) {
        paste(groupes[i], "domine", groupes[j])
      } else {
        "Dominance indéterminée"
      }
      # Visualisation
      plot_data <- data.frame(
        z = z_sequence,
        Groupe1 = fgt1,
        Groupe2 = fgt2
      )
      
      p <- ggplot(plot_data, aes(x = z)) +
        geom_line(aes(y = Groupe1, color = groupes[i])) +
        geom_line(aes(y = Groupe2, color = groupes[j])) +
        labs(
          title = paste("DOMINANCE STOCHASTIQUE -", pays, annee),
          subtitle = paste("1er ordre:", dominance, "\nVariable:", groupe_var),
             x = "Seuil de pauvreté",
             y = "Incidence de pauvreté") +
        theme_minimal()
      
      results[[paste(groupes[i], "vs", groupes[j])]] <- list(
        dominance = dominance,
        plot = p
      )
    }
  }
  return(results)
}

# Fonction de dominance stochastique d'ordre 2
dominance_second_ordre <- function(data, groupe_var, z_sequence, pays, annee) {
  
  groupes <- unique(data[[groupe_var]])
  results <- list()
  
  for(i in 1:(length(groupes)-1)) {
    for(j in (i+1):length(groupes)) {
      groupe1 <- data[data[[groupe_var]] == groupes[i], ]
      groupe2 <- data[data[[groupe_var]] == groupes[j], ]
      
      # Calcul de l'aire sous la courbe FGT0
      fgt1 <- sapply(z_sequence, function(z) FGT(z, groupe1$y, groupe1$w, 0)["est"])
      fgt2 <- sapply(z_sequence, function(z) FGT(z, groupe2$y, groupe2$w, 0)["est"])
      
      # Intégration numérique
      integrale1 <- cumsum(fgt1) * diff(z_sequence)[1]
      integrale2 <- cumsum(fgt2) * diff(z_sequence)[1]
      
      dominance <- if(all(integrale1 <= integrale2)) {
        paste(groupes[j], "domine", groupes[i])
      } else if(all(integrale2 <= integrale1)) {
        paste(groupes[i], "domine", groupes[j])
      } else {
        "Dominance indéterminée"
      }
      
      # Visualisation
      plot_data <- data.frame(
        z = z_sequence,
        Groupe1 = integrale1,
        Groupe2 = integrale2
      )
      
      p <- ggplot(plot_data, aes(x = z)) +
        geom_line(aes(y = Groupe1, color = groupes[i])) +
        geom_line(aes(y = Groupe2, color = groupes[j])) +
        labs(
          title = paste("DOMINANCE STOCHASTIQUE -", pays, annee),
          subtitle = paste("2nd ordre:", dominance, "\nVariable:", groupe_var),
             x = "Seuil de pauvreté",
             y = "Profondeur cumulative") +
        theme_minimal()
      
      results[[paste(groupes[i], "vs", groupes[j])]] <- list(
        dominance = dominance,
        plot = p
      )
    }
  }
  return(results)
}


##############################
# APPLICATION AUX DONNÉES
##############################

# Préparation des données Ben2018
donnees_analyse_ben18 <- merge_ben2018 %>%
  mutate(
    y = cons_ind18,
    w = hhweight,
    Sexe = ifelse(sexe == 1, "Homme", "Femme"),
    Milieu = ifelse(milieu == 1, "Urbain", "Rural"),
    Region = as.factor(region)
  )
# Préparation des données Ben2021
donnees_analyse_ben21 <- merge_ben2021 %>% 
  mutate(
    y = cons_ind21,
    w = hhweight,
    Sexe = ifelse(sexe == 1, "Homme", "Femme"),
    Milieu = ifelse(milieu == 1, "Urbain", "Rural"),
    Region = as.factor(departement)
  )
# Préparation des données Tog2018
donnees_analyse_tog18 <- merge_tog2018 %>%
  mutate(
    y = cons_ind18,
    w = hhweight,
    Sexe = ifelse(sexe == 1, "Homme", "Femme"),
    Milieu = ifelse(milieu == 1, "Urbain", "Rural"),
    Region = as.factor(region)
  )
# Préparation des données Tog2021
donnees_analyse_tog21 <- merge_tog2021 %>%
  mutate(
    y = cons_ind21,
    w = hhweight,
    Sexe = ifelse(sexe == 1, "Homme", "Femme"),
    Milieu = ifelse(milieu == 1, "Urbain", "Rural"),
    Region = as.factor(region)
  )


# Séquence de seuils de pauvreté ben 2018
z_seq_ben18 <- seq(0, 2.5 * z_ben2018, length.out = 100)

# Analyse par sexe ben 2018
resultats_sexe_ordre1_ben18 <- dominance_premier_ordre(donnees_analyse_ben18, "Sexe", z_seq_ben18, pays = "BÉNIN", annee = 2018)
resultats_sexe_ordre2_ben18 <- dominance_second_ordre(donnees_analyse_ben18, "Sexe", z_seq_ben18,pays = "BÉNIN", annee = 2018)
resultats_sexe_ordre1_ben18
# Analyse par milieu ben 2018
resultats_milieu_ordre1_ben18 <- dominance_premier_ordre(donnees_analyse_ben18, "Milieu", z_seq_ben18, pays = "BÉNIN", annee = 2018)
resultats_milieu_ordre2_ben18 <- dominance_second_ordre(donnees_analyse_ben18, "Milieu", z_seq_ben18, pays = "BÉNIN", annee = 2018)

# Analyse par région ben 2018
resultats_region_ordre1_ben18 <- dominance_premier_ordre(donnees_analyse_ben18, "Region", z_seq_ben18, pays = "BÉNIN", annee = 2018)
resultats_region_ordre2_ben18 <- dominance_second_ordre(donnees_analyse_ben18, "Region", z_seq_ben18, pays = "BÉNIN", annee = 2018)

# Séquence de seuils de pauvreté ben 2021
z_seq_ben21 <- seq(0, 2.5 * z_ben2021, length.out = 100)

# Analyse par sexe ben 2021
resultats_sexe_ordre1_ben21 <- dominance_premier_ordre(donnees_analyse_ben21, "Sexe", z_seq_ben21, pays = "BÉNIN", annee = 2021)
resultats_sexe_ordre2_ben21 <- dominance_second_ordre(donnees_analyse_ben21, "Sexe", z_seq_ben21, pays = "BÉNIN", annee = 2021)

# Analyse par milieu ben 2021
resultats_milieu_ordre1_ben21 <- dominance_premier_ordre(donnees_analyse_ben21, "Milieu", z_seq_ben21, pays = "BÉNIN", annee = 2021)
resultats_milieu_ordre2_ben21 <- dominance_second_ordre(donnees_analyse_ben21, "Milieu", z_seq_ben21, pays = "BÉNIN", annee = 2021)

# Analyse par région ben 2021
resultats_region_ordre1_ben21 <- dominance_premier_ordre(donnees_analyse_ben21, "Region", z_seq_ben21, pays = "BÉNIN", annee = 2021)
resultats_region_ordre2_ben21 <- dominance_second_ordre(donnees_analyse_ben21, "Region", z_seq_ben21, pays = "BÉNIN", annee = 2021)



# Séquence de seuils de pauvreté togo 2018
z_seq_tog18 <- seq(0, 2.5 * z_tog2018, length.out = 100)

# Analyse par sexe tog 2018
resultats_sexe_ordre1_tog18 <- dominance_premier_ordre(donnees_analyse_tog18, "Sexe", z_seq_tog18, pays = "TOGO", annee = 2018)
resultats_sexe_ordre2_tog18 <- dominance_second_ordre(donnees_analyse_tog18, "Sexe", z_seq_tog18, pays = "TOGO", annee = 2018)

# Analyse par milieu tog 2018
resultats_milieu_ordre1_tog18 <- dominance_premier_ordre(donnees_analyse_tog18, "Milieu", z_seq_tog18, pays = "TOGO", annee = 2018)
resultats_milieu_ordre2_tog18 <- dominance_second_ordre(donnees_analyse_tog18, "Milieu", z_seq_tog18, pays = "TOGO", annee = 2018)

# Analyse par région tog 2018
resultats_region_ordre1_tog18 <- dominance_premier_ordre(donnees_analyse_tog18, "Region", z_seq_tog18,  pays = "TOGO", annee = 2018)
resultats_region_ordre2_tog18 <- dominance_second_ordre(donnees_analyse_tog18, "Region", z_seq_tog18,  pays = "TOGO", annee = 2018)

# Séquence de seuils de pauvreté togo 2021
z_seq_tog21 <- seq(0, 2.5 * z_tog2021, length.out = 100)

# Analyse par sexe tog 2021
resultats_sexe_ordre1_tog21 <- dominance_premier_ordre(donnees_analyse_tog21, "Sexe", z_seq_tog21, pays = "TOGO", annee = 2021)
resultats_sexe_ordre2_tog21 <- dominance_second_ordre(donnees_analyse_tog21, "Sexe", z_seq_tog21, pays = "TOGO", annee = 2021)

# Analyse par milieu tog 2021
resultats_milieu_ordre1_tog21 <- dominance_premier_ordre(donnees_analyse_tog21, "Milieu", z_seq_tog21, pays = "TOGO", annee = 2021)
resultats_milieu_ordre2_tog21 <- dominance_second_ordre(donnees_analyse_tog21, "Milieu", z_seq_tog21, pays = "TOGO", annee = 2021)

# Analyse par région tog 2021
resultats_region_ordre1_tog21 <- dominance_premier_ordre(donnees_analyse_tog21, "Region", z_seq_tog21,  pays = "TOGO", annee = 2021)
resultats_region_ordre2_tog21 <- dominance_second_ordre(donnees_analyse_tog21, "Region", z_seq_tog21,  pays = "TOGO", annee = 2021)

##############################
# VISUALISATION DES RÉSULTATS
##############################

### Benin 2018 #####

# pour le milieu

grid.arrange(
  resultats_milieu_ordre1_ben18[[1]]$plot,
  resultats_milieu_ordre2_ben18[[1]]$plot,
  ncol = 2
)

# Pour le sexe
grid.arrange(
  resultats_sexe_ordre1_ben18[[1]]$plot,
  resultats_sexe_ordre2_ben18[[1]]$plot,
  ncol = 2
)

### Benin 2021 #####

# pour le milieu

grid.arrange(
  resultats_milieu_ordre1_ben21[[1]]$plot,
  resultats_milieu_ordre2_ben21[[1]]$plot,
  ncol = 2
)

# Pour le sexe
grid.arrange(
  resultats_sexe_ordre1_ben21[[1]]$plot,
  resultats_sexe_ordre2_ben21[[1]]$plot,
  ncol = 2
)


###  Togo 2018 #####

# pour le milieu

grid.arrange(
  resultats_milieu_ordre1_tog18[[1]]$plot,
  resultats_milieu_ordre2_tog18[[1]]$plot,
  ncol = 2
)

# Pour le sexe
grid.arrange(
  resultats_sexe_ordre1_tog18[[1]]$plot,
  resultats_sexe_ordre2_tog18[[1]]$plot,
  ncol = 2
)

###  Togo 2021 #####

# pour le milieu

grid.arrange(
  resultats_milieu_ordre1_tog21[[1]]$plot,
  resultats_milieu_ordre2_tog21[[1]]$plot,
  ncol = 2
)

# Pour le sexe
grid.arrange(
  resultats_sexe_ordre1_tog21[[1]]$plot,
  resultats_sexe_ordre2_tog21[[1]]$plot,
  ncol = 2
)


# Pour les regions

##############################
# FONCTIONS AMÉLIORÉES POUR VISUALISATION
##############################

# 1) Fonction qui calcule les relations de dominance
create_dominance_data <- function(data, group_var, z_sequence, ordre, pays, annee) {
  data[[group_var]] <- as.factor(data[[group_var]])
  groupes <- levels(data[[group_var]])
  n <- length(groupes)
  results <- tibble()
  
  for (i in seq_len(n - 1)) {
    for (j in (i + 1L):n) {
      g1 <- filter(data, .data[[group_var]] == groupes[i])
      g2 <- filter(data, .data[[group_var]] == groupes[j])
      if (nrow(g1) == 0 || nrow(g2) == 0) next
      
      # FGT0 ou FGT1 selon l'ordre
      if (ordre == 1) {
        f1 <- sapply(z_sequence, function(z) FGT(z, g1$y, g1$w, 0)["est"])
        f2 <- sapply(z_sequence, function(z) FGT(z, g2$y, g2$w, 0)["est"])
      } else {
        f1 <- cumsum(sapply(z_sequence, function(z) FGT(z, g1$y, g1$w, 0)["est"])) * diff(z_sequence)[1]
        f2 <- cumsum(sapply(z_sequence, function(z) FGT(z, g2$y, g2$w, 0)["est"])) * diff(z_sequence)[1]
      }
      
      # Remplacer les NA par 0  
      f1[is.na(f1)] <- 0
      f2[is.na(f2)] <- 0
      
      # Test de dominance
      relation <-
        if (all(f1 <= f2 + 1e-6))      "Dominé"       else
          if (all(f2 <= f1 + 1e-6))      "Domine"       else
            "Indéterminé"
      
      results <- bind_rows(results, tibble(
        Pays     = pays,
        Année    = annee,
        Ordre    = paste0("Ordre ", ordre),
        Group1   = groupes[i],
        Group2   = groupes[j],
        Relation = relation
      ))
    }
  }
  return(results)
}

# 2) Génération de l’ensemble des données de dominance
dominance_data <- bind_rows(
  create_dominance_data(donnees_analyse_ben18, "Region", z_seq_ben18, 1, "Bénin", 2018),
  create_dominance_data(donnees_analyse_ben18, "Region", z_seq_ben18, 2, "Bénin", 2018),
  create_dominance_data(donnees_analyse_ben21, "Region", z_seq_ben21, 1, "Bénin", 2021),
  create_dominance_data(donnees_analyse_ben21, "Region", z_seq_ben21, 2, "Bénin", 2021),
  create_dominance_data(donnees_analyse_tog18, "Region", z_seq_tog18, 1, "Togo", 2018),
  create_dominance_data(donnees_analyse_tog18, "Region", z_seq_tog18, 2, "Togo", 2018),
  create_dominance_data(donnees_analyse_tog21, "Region", z_seq_tog21, 1, "Togo", 2021),
  create_dominance_data(donnees_analyse_tog21, "Region", z_seq_tog21, 2, "Togo", 2021)
) %>%
  mutate(
    Relation = factor(Relation, levels = c("Domine", "Dominé", "Indéterminé")),
    Ordre    = factor(Ordre,    levels = c("Ordre 1", "Ordre 2")),
    Label    = case_when(
      Relation == "Domine"      ~ "→",
      Relation == "Dominé"      ~ "←",
      TRUE                      ~ "?"
    )
  )

# 3) Fonction de tracé triant numériquement les groupes
plot_dominance_matrix <- function(data, pays, annee) {
  df <- filter(data, Pays == pays, Année == annee)
  
  # tous les niveaux, triés numériquement
  all_levels <- unique(c(df$Group1, df$Group2))
  levs_order <- as.character(sort(as.numeric(all_levels)))
  
  df <- df %>%
    mutate(
      Group1 = factor(Group1, levels = levs_order),
      Group2 = factor(Group2, levels = levs_order)
    )
  
  ggplot(df, aes(x = Group1, y = Group2, fill = Relation)) +
    geom_tile(color = "black", alpha = 0.8) +
    geom_text(aes(label = Label), size = 5) +
    scale_fill_manual(values = c("Domine"="#1b9e77","Dominé"="#d95f02","Indéterminé"="grey70"),
                      drop = FALSE) +
    facet_grid(~ Ordre) +
    labs(
      title = paste("Dominance stochastique – Région –", pays, annee),
      x     = "Région de référence",
      y     = "Région comparée"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.x     = element_text(angle = 45, hjust = 1),
      panel.grid      = element_blank(),
      legend.position = "bottom",
      plot.title      = element_text(hjust = 0.5, face = "bold")
    ) +
    coord_fixed()
}

# 4) Affichage pour chaque pays/année
print(plot_dominance_matrix(dominance_data, "Bénin", 2018))
print(plot_dominance_matrix(dominance_data, "Bénin", 2021))
print(plot_dominance_matrix(dominance_data, "Togo", 2018))
print(plot_dominance_matrix(dominance_data, "Togo", 2021))

################################################################################################################################################################
################################################################################################################################################################
####################################### PARTIE II ############################################################################

# ── 0. Bibliothèques ─────────────────────────────────────────────────────────────
library(haven)       # read_dta, write_dta
library(dplyr)       # manipulation
library(tidyr)       # pivot_wider
library(ggplot2)     # graphes
library(gridExtra)   # grid.arrange
library(corrplot)
# ── 1. Chemin vers les données ─────────────────────────────────────────────────
data_path_ben18 <- "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2018_EHCVM_v02_M_Stata"
data_path_ben21 <- "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/BEN_2021_EHCVM-2_v01_M_STATA14"
data_path_tgo18 <- "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/TGO_2018_EHCVM_v02_M_Stata"
data_path_tgo21 <- "C:/Users/ok/Desktop/Mag1/eco dev/S2/Pauvrete_De_Bresson/Rapport/data/TGO_2021_EHCVM-2_v01_M_STATA14"

# ── 2. Lecture des fichiers DDI (sans to_factor !) ──────────────────────────────
s01_ben18 <- read_dta(file.path(data_path_ben18, "s01_me_ben2018.dta"))
s02_ben18 <- read_dta(file.path(data_path_ben18, "s02_me_ben2018.dta"))
s13_ben18 <- read_dta(file.path(data_path_ben18, "s13a_1_me_ben2018.dta"))
s15_ben18 <- read_dta(file.path(data_path_ben18, "s15_me_ben2018.dta"))

# ── 3. Création d'un identifiant ménage unique (hh1id) ───────────────────────────
make_hh1id_ben18 <- function(df){
  df %>%
    mutate(
      vague = as.integer(vague),
      grappe = as.integer(grappe),
      menage = as.integer(menage),
      hh1id = vague*1e6 + grappe*1e3 + menage
    )
}
s01_ben18 <- make_hh1id_ben18(s01_ben18)
s02_ben18 <- make_hh1id_ben18(s02_ben18)
s13_ben18 <- make_hh1id_ben18(s13_ben18)
s15_ben18 <- make_hh1id_ben18(s15_ben18)

##############################################################

# ── Q6 

# 1) ID + rôle dans s01_ben18
s01_ben18_membres <- s01_ben18 %>%
  transmute(
    hh1id,
    person = as.integer(s01q00a),
    lien   = as.integer(s01q02)
  )

# 2) Éducation max dans s02, une ligne par personne
s02_educ_ben18 <- s02_ben18 %>%
  transmute(
    hh1id,
    person = as.integer(s01q00a),
    educ   = as.integer(s02q29)
  ) %>%
  group_by(hh1id, person) %>%
  summarise(educ = first(educ), .groups = "drop")

# 3) On ne garde que chef & conjoint, on joint sur hh1id+person
couples <- s01_ben18_membres %>%
  filter(lien %in% c(1,2)) %>%
  inner_join(s02_educ_ben18, by = c("hh1id","person")) %>%
  transmute(
    hh1id,
    role = ifelse(lien == 1, "chef", "conjoint"),
    educ
  ) %>%
  # 4) pivot_wider avec values_fn pour éviter list-col
  pivot_wider(
    id_cols     = hh1id,
    names_from  = role,
    values_from = educ,
    values_fn   = list(educ = ~ .[1])
  ) %>%
  filter(!is.na(chef), !is.na(conjoint))

# 5) Les colonnes sont maintenant pures integer (une valeur par cellule)
str(couples) 

# 6) Corrélation de spearman
cor_edu <- cor(couples$chef, couples$conjoint, method="spearman")
message("Corrélation éducation époux = ", round(cor_edu,3))

### 7) Graphique

#  Préparation des labels courts pour l'éducation
edu_labels <- c("Mat", "Pri", "S1G", "S1T", "S2G", "S2T", "Post", "Sup")

#  Nouveau plot
p1 <- ggplot(couples, aes(x = chef, y = conjoint)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.5, color = "steelblue") +
  geom_smooth(
    method  = "lm",
    formula = y ~ x,
    se      = FALSE,
    color   = "darkred"
  ) +
  #  Annotation du coefficient
  annotate(
    "text",
    x     = min(couples$chef),
    y     = max(couples$conjoint),
    label = paste0("r = ", round(cor_edu, 3)),
    hjust = 0, vjust = 1,
    size  = 5
  ) +
  #  Axes en éducation abrégée
  scale_x_continuous(breaks = 1:8, labels = edu_labels) +
  scale_y_continuous(breaks = 1:8, labels = edu_labels) +
  labs(
    title = "Q6 – Assortative matching sur l'éducation Benin 2018",
    x     = "Éducation du chef",
    y     = "Éducation du conjoint"
  ) +
  theme_minimal(base_size = 14)
p1


# ── 5. Q19 – Transferts informels vs formels ────────────────────────────────────
informel <- s13_ben18 %>%
  transmute(hh1id, informel = (s13aq04==1))

formel <- s15_ben18 %>%
  transmute(hh1id, formel = (s15q02==1 & s15q03 == 1))

transf <- inner_join(informel, formel, by="hh1id")

# Tableau croisé et proportions
tab <- transf %>% count(informel, formel) %>%
  group_by(informel) %>%
  mutate(pct = n / sum(n) * 100)

# Barplot côte-à-côte
p2 <- ggplot(tab, aes(x = factor(informel, labels = c("Non", "Oui")),
                      y = pct,
                      fill = factor(formel, labels = c("Non", "Oui")))) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.7),
            vjust = -0.5, size = 4, color = "black") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Q19 – Transferts informels vs formels-Benin 2018",
    x = "Reçoit transfert informel ?",
    y = "Pourcentage de ménages",
    fill = "Reçoit transfert formel ?"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "top"
  )

print(p2)


#  Corrélation de Pearson entre les deux variables binaires 
cor_trans <- cor(transf$informel, transf$formel, method = "spearman")

message("Corrélation (Pearson) entre transferts informels et formels-Benin 2018 : ", round(cor_trans, 4))

# Test du chi² + Phi (corrélation des variables binaires)
tab_chi <- table(transf$informel, transf$formel)
test <- chisq.test(tab_chi, correct = FALSE)
phi <- sqrt(test$statistic / sum(tab_chi))

print(tab_chi)
print(test)
message("Phi (corrélation binaire)-Benin 2018 = ", round(phi, 4))

# Matrice de corrélation
corr_matrix <- transf %>%
  select(informel, formel) %>%
  cor(method = "spearman")

# Heatmap corrplot
corrplot(corr_matrix, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 1.2,
         col = colorRampPalette(c("#d73027", "white", "#1a9850"))(200),
         title = "Corrélation entre transferts formels et informels-Benin 2018",
         mar = c(0,0,1,0))



# ── 6. Q20 – Ménages pluri-générationnels & transferts publics ────────────────
mg <- s01_ben18 %>%
  select(hh1id, lien=s01q02) %>%
  group_by(hh1id) %>%
  summarise(
    has_child  = any(lien==3),
    has_gp     = any(lien==4),
    has_ggp     = any(lien==6),
    pluri      = (has_child & has_gp ) | (has_child & has_ggp) | (has_gp & has_ggp) | (has_child & has_gp & has_ggp)
  )

transf2 <- left_join(mg, formel, by="hh1id") %>% filter(!is.na(formel))

# Pourcentage global
pct_pluri_global <- mean(transf2$pluri)*100

# Par groupe formel / non-formel
by_formel <- transf2 %>%
  group_by(formel) %>%
  summarise(pct_pluri = mean(pluri)*100)

print(paste0("Pluri-générationnels (global)-Benin 2018 = ", round(pct_pluri_global,3),"%"))
print(by_formel)

# Barplot
p3 <- ggplot(by_formel, aes(x = factor(formel, labels = c("Non", "Oui")),
                            y = pct_pluri,
                            fill = factor(formel))) +
  geom_col(width = 0.6, color = "black", show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_pluri, 2), "%")),
            vjust = -0.5, size = 5, fontface = "bold") +
  geom_hline(yintercept = pct_pluri_global, 
             linetype = "dashed", 
             color = "#E15759", 
             linewidth = 1.2) +
  scale_fill_manual(values = c("Non" = "#d73027", "Oui" = "#4575b4")) +
  labs(
    title = "Q20 – Part des ménages pluri-générationnels-Benin 2018 ",
    subtitle = paste0("Proportion globale : ", round(pct_pluri_global, 3), "%"),
    x = "Le ménage reçoit-il une aide publique ?",
    y = "Pourcentage de ménages pluri-générationnels"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 13, margin = margin(b = 10)),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    panel.grid.major.y = element_line(color = "gray80", linetype = "dashed"),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(by_formel$pct_pluri, na.rm = TRUE) + 10)

print(p3)




#################################################################################
# Benin 2021


# ── 2. Lecture des fichiers DDI (sans to_factor !) ──────────────────────────────
s01_ben21 <- read_dta(file.path(data_path_ben21, "s01_me_ben2021.dta"))
s02_ben21 <- read_dta(file.path(data_path_ben21, "s02_me_ben2021.dta"))
s13_ben21 <- read_dta(file.path(data_path_ben21, "s13_1_me_ben2021.dta"))
s15_ben21 <- read_dta(file.path(data_path_ben21, "s15_me_ben2021.dta"))

# ── 3. Création d'un identifiant ménage unique (hh1id) ───────────────────────────
make_hh1id_ben21 <- function(df){
  df %>%
    mutate(
      vague = as.integer(vague),
      grappe = as.integer(grappe),
      menage = as.integer(menage),
      hh1id = vague*1e6 + grappe*1e3 + menage
    )
}
s01_ben21 <- make_hh1id_ben21(s01_ben21)
s02_ben21 <- make_hh1id_ben21(s02_ben21)
s13_ben21 <- make_hh1id_ben21(s13_ben21)
s15_ben21 <- make_hh1id_ben21(s15_ben21)

##############################################################

# ── Q6 

# 1) ID + rôle dans s01_ben18
s01_ben21_membres <- s01_ben21 %>%
  transmute(
    hh1id,
    person = as.integer(s01q00_0),
    lien   = as.integer(s01q02)
  )

# 2) Éducation max dans s02, une ligne par personne
s02_educ_ben21 <- s02_ben21 %>%
  transmute(
    hh1id,
    person = as.integer(membres__id),
    educ   = as.integer(s02q29)
  ) %>%
  group_by(hh1id, person) %>%
  summarise(educ = first(educ), .groups = "drop")

# 3) On ne garde que chef & conjoint, on joint sur hh1id+person
couples_ben21 <- s01_ben21_membres %>%
  filter(lien %in% c(1,2)) %>%
  inner_join(s02_educ_ben21, by = c("hh1id","person")) %>%
  transmute(
    hh1id,
    role = ifelse(lien == 1, "chef", "conjoint"),
    educ
  ) %>%
  # 4) pivot_wider avec values_fn pour éviter list-col
  pivot_wider(
    id_cols     = hh1id,
    names_from  = role,
    values_from = educ,
    values_fn   = list(educ = ~ .[1])
  ) %>%
  filter(!is.na(chef), !is.na(conjoint))

# 5) Les colonnes sont maintenant pures integer (une valeur par cellule)
str(couples_ben21)  

# 6) Corrélation de Pearson
cor_edu_ben21 <- cor(couples_ben21$chef, couples_ben21$conjoint, method="spearman")
message("Corrélation éducation époux = ", round(cor_edu_ben21,3))

### 7) Graphique

#  Préparation des labels courts pour l'éducation
edu_labels_ben21 <- c("Mat", "Pri", "S1G", "S1T", "S2G", "S2T", "Post", "Sup")

#  Nouveau plot
p1_ben21 <- ggplot(couples_ben21, aes(x = chef, y = conjoint)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.5, color = "steelblue") +
  geom_smooth(
    method  = "lm",
    formula = y ~ x,
    se      = FALSE,
    color   = "darkred"
  ) +
  #  Annotation du coefficient
  annotate(
    "text",
    x     = min(couples_ben21$chef),
    y     = max(couples_ben21$conjoint),
    label = paste0("r = ", round(cor_edu_ben21, 3)),
    hjust = 0, vjust = 1,
    size  = 5
  ) +
  #  Axes en éducation abrégée
  scale_x_continuous(breaks = 1:8, labels = edu_labels) +
  scale_y_continuous(breaks = 1:8, labels = edu_labels) +
  labs(
    title = "Q6 – Assortative matching sur l'éducation Benin 2021",
    x     = "Éducation du chef",
    y     = "Éducation du conjoint"
  ) +
  theme_minimal(base_size = 14)
p1_ben21




# ── 5. Q19 – Transferts informels vs formels ────────────────────────────────────
informel_ben21 <- s13_ben21 %>%
  transmute(hh1id, informel = (s13q09==1))

informel_ben21 <- na.omit(informel_ben21)

formel_ben21 <- s15_ben21 %>%
  transmute(hh1id, formel = (s15q05==1 & s15q07== 1))

formel_ben21 <- na.omit(formel_ben21)

transf_ben21 <- inner_join(informel_ben21, formel_ben21, by="hh1id")

# Tableau croisé et proportions
tab_ben21 <- transf_ben21 %>% count(informel, formel) %>%
  group_by(informel) %>%
  mutate(pct = n / sum(n) * 100)

# Barplot côte-à-côte
p2_ben21 <- ggplot(na.omit(tab_ben21), aes(x = factor(informel, labels = c("Non", "Oui")),
                                           y = pct,
                                           fill = factor(formel, labels = c("Non", "Oui")))) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.7),
            vjust = -0.5, size = 4, color = "black") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Q19 – Transferts informels vs formels Benin 2021",
    x = "Reçoit transfert informel ?",
    y = "Pourcentage de ménages",
    fill = "Reçoit transfert formel ?"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "top"
  )

print(p2_ben21)


#  Corrélation de spearman entre les deux variables binaires 
cor_trans_ben21 <- cor(transf_ben21$informel, transf_ben21$formel, method = "spearman")

message("Corrélation (spearman) entre transferts informels et formels Benin 2021 : ", round(cor_trans_ben21, 4))

# Test du chi² + Phi (corrélation des variables binaires)
tab_chi_ben21 <- table(transf_ben21$informel, transf_ben21$formel)
test_ben21 <- chisq.test(tab_chi_ben21, correct = FALSE)
phi_ben21 <- sqrt(test_ben21$statistic / sum(tab_chi_ben21))

print(tab_chi_ben21)
print(test_ben21)
message("Phi (corrélation binaire) Benin 2021 = ", round(phi_ben21, 4))

# Matrice de corrélation
corr_matrix_ben21 <- transf_ben21 %>%
  select(informel, formel,) %>%
  cor(method = "spearman")

# Heatmap corrplot
corrplot(corr_matrix_ben21, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 1.2,
         col = colorRampPalette(c("#d73027", "white", "#1a9850"))(200),
         title = "Corrélation entre transferts formels et informels Benin 2021",
         mar = c(0,0,1,0))



# ── 6. Q20 – Ménages pluri-générationnels & transferts publics ────────────────
mg_ben21 <- s01_ben21 %>%
  select(hh1id, lien=s01q02) %>%
  group_by(hh1id) %>%
  summarise(
    has_child  = any(lien==3),
    has_gp     = any(lien==4),
    has_ggp     = any(lien==6),
    pluri      = (has_child & has_gp ) | (has_child & has_ggp) | (has_gp & has_ggp) | (has_child & has_gp & has_ggp)
  )

transf2_ben21 <- left_join(mg_ben21, formel_ben21, by="hh1id") %>% filter(!is.na(formel))

# Pourcentage global
pct_pluri_global_ben21 <- mean(transf2_ben21$pluri, na.rm = TRUE )*100

# Par groupe formel / non-formel
by_formel_ben21 <- transf2_ben21 %>%
  group_by(formel) %>%
  summarise(pct_pluri = mean(pluri, na.rm = TRUE)*100)

print(paste0("Pluri-générationnels (global)  Benin 2021= ", round(pct_pluri_global_ben21,2),"%"))
print(by_formel_ben21)

# Barplot


p3_ben21 <- ggplot(by_formel_ben21, aes(x = factor(formel, labels = c("Non", "Oui")),
                                        y = pct_pluri,
                                        fill = factor(formel))) +
  geom_col(width = 0.6, color = "black", show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_pluri, 2), "%")),
            vjust = -0.5, size = 5, fontface = "bold") +
  geom_hline(yintercept = pct_pluri_global_ben21, 
             linetype = "dashed", 
             color = "#E15759", 
             linewidth = 1.2) +
  scale_fill_manual(values = c("Non" = "#d73027", "Oui" = "#4575b4")) +
  labs(
    title = "Q20 – Part des ménages pluri-générationnels-Benin 2021",
    subtitle = paste0("Proportion globale : ", round(pct_pluri_global_ben21, 2), "%"),
    x = "Le ménage reçoit-il une aide publique ?",
    y = "Pourcentage de ménages pluri-générationnels"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 13, margin = margin(b = 10)),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    panel.grid.major.y = element_line(color = "gray80", linetype = "dashed"),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(by_formel$pct_pluri, na.rm = TRUE) + 10)

print(p3_ben21)



################################################################################################




################################################################################################
#Togo 2018
##############################

#Togo 2018




# ── 2. Lecture des fichiers DDI (sans to_factor !) ──────────────────────────────
s01_tgo18 <- read_dta(file.path(data_path_tgo18, "s01_me_tgo2018.dta"))
s02_tgo18 <- read_dta(file.path(data_path_tgo18, "s02_me_tgo2018.dta"))
s13_tgo18 <- read_dta(file.path(data_path_tgo18, "s13a_1_me_tgo2018.dta"))
s15_tgo18 <- read_dta(file.path(data_path_tgo18, "s15_me_tgo2018.dta"))

# ── 3. Création d'un identifiant ménage unique (hh1id) ───────────────────────────
make_hh1id_tgo18 <- function(df){
  df %>%
    mutate(
      vague = as.integer(vague),
      grappe = as.integer(grappe),
      menage = as.integer(menage),
      hh1id = vague*1e6 + grappe*1e3 + menage
    )
}

s01_tgo18 <- make_hh1id_tgo18(s01_tgo18)
s02_tgo18 <- make_hh1id_tgo18(s02_tgo18)
s13_tgo18 <- make_hh1id_tgo18(s13_tgo18)
s15_tgo18 <- make_hh1id_tgo18(s15_tgo18)

##############################################################

# ── Q6 

# 1) ID + rôle dans s01_ben18
s01_tgo18_membres <- s01_tgo18 %>%
  transmute(
    hh1id,
    person = as.integer(s01q00a),
    lien   = as.integer(s01q02)
  )

# 2) Éducation max dans s02, une ligne par personne
s02_educ_tgo18 <- s02_tgo18 %>%
  transmute(
    hh1id,
    person = as.integer(s01q00a),
    educ   = as.integer(s02q29)
  ) %>%
  group_by(hh1id, person) %>%
  summarise(educ = first(educ), .groups = "drop")

# 3) On ne garde que chef & conjoint, on joint sur hh1id+person
couples_tgo18 <- s01_tgo18_membres %>%
  filter(lien %in% c(1,2)) %>%
  inner_join(s02_educ_tgo18, by = c("hh1id","person")) %>%
  transmute(
    hh1id,
    role = ifelse(lien == 1, "chef", "conjoint"),
    educ
  ) %>%
  # 4) pivot_wider avec values_fn pour éviter list-col
  pivot_wider(
    id_cols     = hh1id,
    names_from  = role,
    values_from = educ,
    values_fn   = list(educ = ~ .[1])
  ) %>%
  filter(!is.na(chef), !is.na(conjoint))

# 5) Les colonnes sont maintenant pures integer (une valeur par cellule)
str(couples_tgo18)  # vérifiez que chef et conjoint sont integer

# 6) Corrélation 
cor_edu_tgo18 <- cor(couples_tgo18$chef, couples_tgo18$conjoint, method="spearman")
message("Corrélation éducation époux(Togo 2018) = ", round(cor_edu_tgo18,3))

### 7) Graphique

#  Préparation des labels courts pour l'éducation
edu_labels_tgo18 <- c("Mat", "Pri", "S1G", "S1T", "S2G", "S2T", "Post", "Sup")

#  Nouveau plot
p1_tgo18 <- ggplot(couples_tgo18, aes(x = chef, y = conjoint)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.5, color = "steelblue") +
  geom_smooth(
    method  = "lm",
    formula = y ~ x,
    se      = FALSE,
    color   = "darkred"
  ) +
  #  Annotation du coefficient
  annotate(
    "text",
    x     = min(couples_tgo18$chef),
    y     = max(couples_tgo18$conjoint),
    label = paste0("r = ", round(cor_edu_tgo18, 3)),
    hjust = 0, vjust = 1,
    size  = 5
  ) +
  #  Axes en éducation abrégée
  scale_x_continuous(breaks = 1:8, labels = edu_labels) +
  scale_y_continuous(breaks = 1:8, labels = edu_labels) +
  labs(
    title = "Q6 – Assortative matching sur l'éducation Togo 2018",
    x     = "Éducation du chef",
    y     = "Éducation du conjoint"
  ) +
  theme_minimal(base_size = 14)
p1_tgo18




# ── 5. Q19 – Transferts informels vs formels ────────────────────────────────────
informel_tgo18 <- s13_tgo18 %>%
  transmute(hh1id, informel=(s13aq04==1))

informel_tgo18 <- na.omit(informel_tgo18)

formel_tgo18 <- s15_tgo18 %>%
  transmute(hh1id, formel = (s15q02==1 & s15q03==1))

formel_tgo18 <- na.omit(formel_tgo18)

transf_tgo18 <- inner_join(informel_tgo18, formel_tgo18, by="hh1id")

# Tableau croisé et proportions
tab_tgo18 <- transf_tgo18 %>% count(informel, formel) %>%
  group_by(informel) %>%
  mutate(pct = n / sum(n) * 100)

# Barplot côte-à-côte
p2_tgo18 <- ggplot(na.omit(tab_tgo18), aes(x = factor(informel, labels = c("Non", "Oui")),
                                           y = pct,
                                           fill = factor(formel, labels = c("Non", "Oui")))) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.7),
            vjust = -0.5, size = 4, color = "black") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Q19 – Transferts informels vs formels Togo 2018",
    x = "Reçoit transfert informel ?",
    y = "Pourcentage de ménages",
    fill = "Reçoit transfert formel ?"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "top"
  )

print(p2_tgo18)


#  Corrélation de spearman entre les deux variables binaires 
cor_trans_tgo18 <- cor(transf_tgo18$informel, transf_tgo18$formel, method = "spearman")

message("Corrélation (spearman) entre transferts informels et formels Togo 2018 : ", round(cor_trans_tgo18, 4))

# Test du chi² + Phi (corrélation des variables binaires)
tab_chi_tgo18 <- table(transf_tgo18$informel, transf_tgo18$formel)
test_tgo18 <- chisq.test(tab_chi_tgo18, correct = FALSE)
phi_tgo18 <- sqrt(test_tgo18$statistic / sum(tab_chi_tgo18))

print(tab_chi_tgo18)
print(test_tgo18)
message("Phi (corrélation binaire) Togo 2018 = ", round(phi_tgo18, 4))

# Matrice de corrélation
corr_matrix_tgo18 <- transf_tgo18 %>%
  select(informel, formel,) %>%
  cor(method = "spearman")

# Heatmap corrplot
corrplot(corr_matrix_tgo18, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 1.2,
         col = colorRampPalette(c("#d73027", "white", "#1a9850"))(200),
         title = "Corrélation entre transferts formels et informels Togo 2018",
         mar = c(0,0,1,0))



# ── 6. Q20 – Ménages pluri-générationnels & transferts publics ────────────────
mg_tgo18 <- s01_tgo18 %>%
  select(hh1id, lien=s01q02) %>%
  group_by(hh1id) %>%
  summarise(
    has_child  = any(lien==3),
    has_gp     = any(lien==4),
    has_ggp     = any(lien==6),
    pluri      = (has_child & has_gp ) | (has_child & has_ggp) | (has_gp & has_ggp) | (has_child & has_gp & has_ggp)
  )

transf2_tgo18 <- left_join(mg_tgo18, formel_tgo18, by="hh1id") %>% filter(!is.na(formel))

# Pourcentage global
pct_pluri_global_tgo18 <- mean(transf2_tgo18$pluri, na.rm = TRUE )*100

# Par groupe formel / non-formel
by_formel_tgo18 <- transf2_tgo18 %>%
  group_by(formel) %>%
  summarise(pct_pluri = mean(pluri, na.rm = TRUE)*100)

print(paste0("Pluri-générationnels (global)  Togo 2018= ", round(pct_pluri_global_tgo18,2),"%"))
print(by_formel_tgo18)

# Barplot


p3_tgo18 <- ggplot(by_formel_tgo18, aes(x = factor(formel, labels = c("Non", "Oui")),
                                        y = pct_pluri,
                                        fill = factor(formel))) +
  geom_col(width = 0.6, color = "black", show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_pluri, 2), "%")),
            vjust = -0.5, size = 5, fontface = "bold") +
  geom_hline(yintercept = pct_pluri_global_tgo18, 
             linetype = "dashed", 
             color = "#E15759", 
             linewidth = 1.2) +
  scale_fill_manual(values = c("Non" = "#d73027", "Oui" = "#4575b4")) +
  labs(
    title = "Q20 – Part des ménages pluri-générationnels-Togo 2018",
    subtitle = paste0("Proportion globale : ", round(pct_pluri_global_tgo18, 2), "%"),
    x = "Le ménage reçoit-il une aide publique ?",
    y = "Pourcentage de ménages pluri-générationnels"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 13, margin = margin(b = 10)),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    panel.grid.major.y = element_line(color = "gray80", linetype = "dashed"),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(by_formel$pct_pluri, na.rm = TRUE) + 10)

print(p3_tgo18)

##################################################################################################
#Togo 2021
######################################################################################



# ── 2. Lecture des fichiers DDI (sans to_factor !) ──────────────────────────────
s01_tgo21 <- read_dta(file.path(data_path_tgo21, "s01_me_tgo2021.dta"))
s02_tgo21 <- read_dta(file.path(data_path_tgo21, "s02_me_tgo2021.dta"))
s13_tgo21 <- read_dta(file.path(data_path_tgo21, "s13_1_me_tgo2021.dta"))
s15_tgo21 <- read_dta(file.path(data_path_tgo21, "s15_me_tgo2021.dta"))

# ── 3. Création d'un identifiant ménage unique (hh1id) ───────────────────────────
make_hh1id_tgo21 <- function(df){
  df %>%
    mutate(
      vague = as.integer(vague),
      grappe = as.integer(grappe),
      menage = as.integer(menage),
      hh1id = vague*1e6 + grappe*1e3 + menage
    )
}
s01_tgo21 <- make_hh1id_tgo21(s01_tgo21)
s02_tgo21 <- make_hh1id_tgo21(s02_tgo21)
s13_tgo21 <- make_hh1id_tgo21(s13_tgo21)
s15_tgo21 <- make_hh1id_tgo21(s15_tgo21)

##############################################################

# ── Q6 

# 1) ID + rôle dans s01_ben18
s01_tgo21_membres <- s01_tgo21 %>%
  transmute(
    hh1id,
    person = as.integer(s01q00_0),
    lien   = as.integer(s01q02)
  )

# 2) Éducation max dans s02, une ligne par personne
s02_educ_tgo21 <- s02_tgo21 %>%
  transmute(
    hh1id,
    person = as.integer(membres__id),
    educ   = as.integer(s02q29)
  ) %>%
  group_by(hh1id, person) %>%
  summarise(educ = first(educ), .groups = "drop")

# 3) On ne garde que chef & conjoint, on joint sur hh1id+person
couples_tgo21 <- s01_tgo21_membres %>%
  filter(lien %in% c(1,2)) %>%
  inner_join(s02_educ_tgo21, by = c("hh1id","person")) %>%
  transmute(
    hh1id,
    role = ifelse(lien == 1, "chef", "conjoint"),
    educ
  ) %>%
  # 4) pivot_wider avec values_fn pour éviter list-col
  pivot_wider(
    id_cols     = hh1id,
    names_from  = role,
    values_from = educ,
    values_fn   = list(educ = ~ .[1])
  ) %>%
  filter(!is.na(chef), !is.na(conjoint))

# 5) Les colonnes sont maintenant pures integer (une valeur par cellule)
str(couples_tgo21)  

# 6) Corrélation de Pearson
cor_edu_tgo21 <- cor(couples_tgo21$chef, couples_tgo21$conjoint, method="spearman")
message("Corrélation éducation époux = ", round(cor_edu_tgo21,3))

### 7) Graphique

#  Préparation des labels courts pour l'éducation
edu_labels_tgo21 <- c("Mat", "Pri", "S1G", "S1T", "S2G", "S2T", "Post", "Sup")

#  Nouveau plot
p1_tgo21 <- ggplot(couples_tgo21, aes(x = chef, y = conjoint)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.5, color = "steelblue") +
  geom_smooth(
    method  = "lm",
    formula = y ~ x,
    se      = FALSE,
    color   = "darkred"
  ) +
  #  Annotation du coefficient
  annotate(
    "text",
    x     = min(couples_tgo21$chef),
    y     = max(couples_tgo21$conjoint),
    label = paste0("r = ", round(cor_edu_tgo21, 3)),
    hjust = 0, vjust = 1,
    size  = 5
  ) +
  #  Axes en éducation abrégée
  scale_x_continuous(breaks = 1:8, labels = edu_labels) +
  scale_y_continuous(breaks = 1:8, labels = edu_labels) +
  labs(
    title = "Q6 – Assortative matching sur l'éducation togo 2021",
    x     = "Éducation du chef",
    y     = "Éducation du conjoint"
  ) +
  theme_minimal(base_size = 14)
p1_tgo21




# ── 5. Q19 – Transferts informels vs formels ────────────────────────────────────
informel_tgo21 <- s13_tgo21 %>%
  transmute(hh1id, informel = (s13q09==1))

informel_tgo21 <- na.omit(informel_tgo21)

formel_tgo21 <- s15_tgo21 %>%
  transmute(hh1id, formel = (s15q05==1 & s15q07== 1))

formel_tgo21 <- na.omit(formel_tgo21)

transf_tgo21 <- inner_join(informel_tgo21, formel_tgo21, by="hh1id")

# Tableau croisé et proportions
tab_tgo21 <- transf_tgo21 %>% count(informel, formel) %>%
  group_by(informel) %>%
  mutate(pct = n / sum(n) * 100)

# Barplot côte-à-côte
p2_tgo21 <- ggplot(na.omit(tab_tgo21), aes(x = factor(informel, labels = c("Non", "Oui")),
                                           y = pct,
                                           fill = factor(formel, labels = c("Non", "Oui")))) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.7),
            vjust = -0.5, size = 4, color = "black") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Q19 – Transferts informels vs formels togo 2021",
    x = "Reçoit transfert informel ?",
    y = "Pourcentage de ménages",
    fill = "Reçoit transfert formel ?"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "top"
  )

print(p2_tgo21)


#  Corrélation de spearman entre les deux variables binaires 
cor_trans_tgo21 <- cor(transf_tgo21$informel, transf_tgo21$formel, method = "spearman")

message("Corrélation (spearman) entre transferts informels et formels togo 2021 : ", round(cor_trans_tgo21, 4))

# Test du chi² + Phi (corrélation des variables binaires)
tab_chi_tgo21 <- table(transf_tgo21$informel, transf_tgo21$formel)
test_tgo21 <- chisq.test(tab_chi_tgo21, correct = FALSE)
phi_tgo21 <- sqrt(test_tgo21$statistic / sum(tab_chi_tgo21))

print(tab_chi_tgo21)
print(test_tgo21)
message("Phi (corrélation binaire) togo 2021 = ", round(phi_tgo21, 4))

# Matrice de corrélation
corr_matrix_tgo21 <- transf_tgo21 %>%
  select(informel, formel,) %>%
  cor(method = "spearman")

# Heatmap corrplot
corrplot(corr_matrix_tgo21, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 1.2,
         col = colorRampPalette(c("#d73027", "white", "#1a9850"))(200),
         title = "Corrélation entre transferts formels et informels togo 2021",
         mar = c(0,0,1,0))



# ── 6. Q20 – Ménages pluri-générationnels & transferts publics ────────────────
mg_tgo21 <- s01_tgo21 %>%
  select(hh1id, lien=s01q02) %>%
  group_by(hh1id) %>%
  summarise(
    has_child  = any(lien==3),
    has_gp     = any(lien==4),
    has_ggp     = any(lien==6),
    pluri      = (has_child & has_gp ) | (has_child & has_ggp) | (has_gp & has_ggp) | (has_child & has_gp & has_ggp)
  )

transf2_tgo21 <- left_join(mg_tgo21, formel_tgo21, by="hh1id") %>% filter(!is.na(formel))

# Pourcentage global
pct_pluri_global_tgo21 <- mean(transf2_tgo21$pluri, na.rm = TRUE )*100

# Par groupe formel / non-formel
by_formel_tgo21 <- transf2_tgo21 %>%
  group_by(formel) %>%
  summarise(pct_pluri = mean(pluri, na.rm = TRUE)*100)

print(paste0("Pluri-générationnels (global)  togo 2021= ", round(pct_pluri_global_tgo21,2),"%"))
print(by_formel_tgo21)

# Barplot


p3_tgo21 <- ggplot(by_formel_tgo21, aes(x = factor(formel, labels = c("Non", "Oui")),
                                        y = pct_pluri,
                                        fill = factor(formel))) +
  geom_col(width = 0.6, color = "black", show.legend = FALSE) +
  geom_text(aes(label = paste0(round(pct_pluri, 2), "%")),
            vjust = -0.5, size = 5, fontface = "bold") +
  geom_hline(yintercept = pct_pluri_global_tgo21, 
             linetype = "dashed", 
             color = "#E15759", 
             linewidth = 1.2) +
  scale_fill_manual(values = c("Non" = "#d73027", "Oui" = "#4575b4")) +
  labs(
    title = "Q20 – Part des ménages pluri-générationnels-togo 2021",
    subtitle = paste0("Proportion globale : ", round(pct_pluri_global_tgo21, 2), "%"),
    x = "Le ménage reçoit-il une aide publique ?",
    y = "Pourcentage de ménages pluri-générationnels"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 13, margin = margin(b = 10)),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    panel.grid.major.y = element_line(color = "gray80", linetype = "dashed"),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(by_formel$pct_pluri, na.rm = TRUE) + 10)

print(p3_tgo21)
















