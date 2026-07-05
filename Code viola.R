# Library à charger ----

library(readxl)
library(FactoMineR)
library(factoextra)
library(writexl)

# Jeu de données à charger ----

# Première fois
#jeu_donnees_viola <- read_excel("C:/Users/mathi/Documents/Cours/Master/S2/Floralab/Rapport/Données_viola.xlsx")

# Les fois suivantes
jeu_donnees_viola <- read_excel("C:/Users/mathi/Documents/Cours/Master/S2/Floralab/Rapport/jeu_donnees_viola_final.xlsx")

jeu_donnees_2_sites <- read_excel("C:/Users/mathi/Documents/Cours/Master/S2/Floralab/Rapport/Données_viola_2_sites.xlsx")

jeu_donnees_viola_pourcentage_ss_viola <- jeu_donnees_viola[-2]
for(i in 1:length(jeu_donnees_viola_pourcentage_ss_viola$n_quadrat)){
  somme <- sum(jeu_donnees_viola_pourcentage_ss_viola[i,2:6])
  for(j in 2:6){
    jeu_donnees_viola_pourcentage_ss_viola[i,j]<-jeu_donnees_viola_pourcentage_ss_viola[i,j]*100/somme
  }
}

jeu_donnees_2_sites_pourcentage_ss_viola <- jeu_donnees_2_sites[-2]
for(i in 1:length(jeu_donnees_2_sites_pourcentage_ss_viola$n_quadrat)){
  somme <- sum(jeu_donnees_2_sites_pourcentage_ss_viola[i,2:6])
  for(j in 2:6){
    jeu_donnees_2_sites_pourcentage_ss_viola[i,j]<-jeu_donnees_2_sites_pourcentage_ss_viola[i,j]*100/somme
  }
}

jeu_donnees_viola$presence <- factor(jeu_donnees_viola$presence, levels = c("oui", "non"))
jeu_donnees_viola_pourcentage_ss_viola$presence <- factor(jeu_donnees_viola_pourcentage_ss_viola$presence, levels = c("oui", "non"))

# Création de nouvelles variables ----

  ## Présence de viola ----
jeu_donnees_viola$presence <- NA
for(i in 1:length(jeu_donnees_viola$n_quadrat)){
  if(jeu_donnees_viola$viola[i]==0){
    jeu_donnees_viola$presence[i]<-"non"
  } else {
    jeu_donnees_viola$presence[i]<-"oui"
  }
}
# Export du nouveau jeu de données
write_xlsx(jeu_donnees_viola, "C:/Users/mathi/Documents/Cours/Master/S2/Floralab/Rapport/jeu_donnees_viola_final.xlsx")

###################################
# ANALYSES SUR LE SITE DE EYNE ####
###################################
# ACP ----

data_acp <- jeu_donnees_viola_pourcentage_ss_viola
for(i in 1:length(data_acp$n_quadrat)){
  for(j in 2:6){
    data_acp[i,j]<-data_acp[i,j]/100
  }
}
data_acp <- as.data.frame(data_acp)
rownames(data_acp) <- data_acp[,1]
data_acp <- data_acp[,-1]

 ## Simple ----

PCA(data_acp[, c("sol","roche","lit","veg_herb","veg_arb")], scale.unit = TRUE)

 ## Avec coloration en fonction de la présence ----

data_acp$presence <- as.factor(data_acp$presence)

# Chargement de l'ACP
acp_sans_graphe <- PCA(data_acp[, c("sol","roche","lit","veg_herb","veg_arb")], scale.unit = TRUE, graph = FALSE)

# Coloration selon la présence
fviz_pca_ind(acp_sans_graphe, habillage = data_acp$presence, palette = c("red", "#418E4D"))

# Comparaison de moyennes ----

  ## Étape préalable ----

# Test de la taille des échantillons afin de déterminer le test de normalité à employer

length(jeu_donnees_viola_pourcentage_ss_viola$sol[jeu_donnees_viola_pourcentage_ss_viola$presence=="oui"])
length(jeu_donnees_viola_pourcentage_ss_viola$sol[jeu_donnees_viola_pourcentage_ss_viola$presence=="non"])

  ## Représentation des 5 boxplots ----

layout(matrix(c(
  1, 1, 2, 2, 3, 3,
  0, 4, 4, 5, 5, 0
), nrow = 2, byrow = TRUE))

# Sol
boxplot(jeu_donnees_viola_pourcentage_ss_viola$sol~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Sol nu", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20),las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

# Roche
boxplot(jeu_donnees_viola_pourcentage_ss_viola$roche~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Roche", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

# Litière
boxplot(jeu_donnees_viola_pourcentage_ss_viola$lit~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Litière", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

# Végétation herbacée
boxplot(jeu_donnees_viola_pourcentage_ss_viola$veg_herb~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Végétation herbacée", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

# Végétation arbustive
boxplot(jeu_donnees_viola_pourcentage_ss_viola$veg_arb~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Végétation arbustive", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

layout(1)

  ## Sol ----

boxplot(jeu_donnees_viola_pourcentage_ss_viola$sol~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Sol nu", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20),las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

  ### Test de la normalité ----

shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$sol[jeu_donnees_viola_pourcentage_ss_viola$presence=="oui"])
shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$sol[jeu_donnees_viola_pourcentage_ss_viola$presence=="non"])
# Pas de normalité

  ### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_viola_pourcentage_ss_viola$sol~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Homoscédasticité respectée

  ### Comparaison de moyennes ----

wilcox.test(jeu_donnees_viola_pourcentage_ss_viola$sol~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Pas de différence significative

  ## Roche ----

boxplot(jeu_donnees_viola_pourcentage_ss_viola$roche~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Roche", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

### Test de la normalité ----

shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$roche[jeu_donnees_viola_pourcentage_ss_viola$presence=="oui"])
shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$roche[jeu_donnees_viola_pourcentage_ss_viola$presence=="non"])
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_viola_pourcentage_ss_viola$roche~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Homoscédasticité respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_viola_pourcentage_ss_viola$roche~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Différence significative

  ## Litière ----

boxplot(jeu_donnees_viola_pourcentage_ss_viola$lit~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Litière", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

### Test de la normalité ----

shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$lit[jeu_donnees_viola_pourcentage_ss_viola$presence=="oui"])
shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$lit[jeu_donnees_viola_pourcentage_ss_viola$presence=="non"])
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_viola_pourcentage_ss_viola$lit~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Homoscédasticité non respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_viola_pourcentage_ss_viola$lit~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Différence significative

  ## Végétation herbacée ----

boxplot(jeu_donnees_viola_pourcentage_ss_viola$veg_herb~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Végétation herbacée", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

### Test de la normalité ----

shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$veg_herb[jeu_donnees_viola_pourcentage_ss_viola$presence=="oui"])
# Pas de normalité
shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$veg_herb[jeu_donnees_viola_pourcentage_ss_viola$presence=="non"])
# Normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_viola_pourcentage_ss_viola$veg_herb~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Homoscédasticité respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_viola_pourcentage_ss_viola$veg_herb~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Pas de différence significative

  ## Végétation arbustive ----

boxplot(jeu_donnees_viola_pourcentage_ss_viola$veg_arb~jeu_donnees_viola_pourcentage_ss_viola$presence, ylim = c(0,100), xlab="Présence", ylab="Pourcentage (%)", main="Végétation arbustive", col = adjustcolor(c("#418E4D", "red"), alpha.f = 0.2), border = c("#418E4D", "red"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Oui", "Non"), col = c("#418E4D", "red"), xpd = TRUE)

### Test de la normalité ----

shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$veg_arb[jeu_donnees_viola_pourcentage_ss_viola$presence=="oui"])
shapiro.test(jeu_donnees_viola_pourcentage_ss_viola$veg_arb[jeu_donnees_viola_pourcentage_ss_viola$presence=="non"])
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_viola_pourcentage_ss_viola$veg_arb~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Homoscédasticité respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_viola_pourcentage_ss_viola$veg_arb~jeu_donnees_viola_pourcentage_ss_viola$presence)
# Pas de différence significative
# Chi 2 ----
  ## Création du tableau de contingence ----

viola_pres_genet_pres <- 0
viola_abs_genet_pres <- 0
viola_pres_genet_abs <- 0
viola_abs_genet_abs <- 0

for(i in 1:length(jeu_donnees_viola$n_quadrat)){
  if(jeu_donnees_viola$presence[i]=="oui"){
    if(jeu_donnees_viola$veg_arb[i]==0){
      viola_pres_genet_abs <- viola_pres_genet_abs+1
    } else {
      viola_pres_genet_pres <- viola_pres_genet_pres+1
    }
  } else {
    if(jeu_donnees_viola$veg_arb[i]==0){
      viola_abs_genet_abs <- viola_abs_genet_abs+1
    } else {
      viola_abs_genet_pres <- viola_abs_genet_pres+1
    }
  }
}

tableau_chi2 <- matrix(c(viola_pres_genet_pres, viola_pres_genet_abs, viola_abs_genet_pres, viola_abs_genet_abs), nrow = 2, byrow = TRUE)
rownames(tableau_chi2) <- c("Viola présente", "Viola absente")
colnames(tableau_chi2) <- c("Genêt présent", "Genêt absent")
tableau_chi2

  ## Vérification des effectifs théoriques ----

chisq.test(tableau_chi2)$expected
# Effectif théorique de la case viola_abs_genet_pres inférieur à 5 (4.26)

  ## Application du test de Fisher

fisher.test(tableau_chi2)
# Pas d'effet significatif
#####################################################
# COMPARAISON ENTRE LE SITE DE EYNE ET DE JUJOLS ####
#####################################################
# Comparaison de moyennes ----

## Étape préalable ----

# Test de la taille des échantillons afin de déterminer le test de normalité à employer

length(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"])
length(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"])

## Représentation des 5 boxplots ----

layout(matrix(c(
  1, 1, 2, 2, 3, 3,
  0, 4, 4, 5, 5, 0
), nrow = 2, byrow = TRUE))

# Sol
boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$sol~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Sol nu", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20),las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("Eyne", "Jujols"), col = c("blue", "orange"), xpd = TRUE)

# Roche
boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$roche~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Roche", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

# Litière
boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$lit~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Litière", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

# Végétation herbacée
boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Végétation herbacée", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

# Végétation arbustive
boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Végétation arbustive", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

layout(1)

## Sol ----

boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$sol~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Sol nu", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20),las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

### Test de la normalité ----

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"], y)

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$sol[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"], y)
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_2_sites_pourcentage_ss_viola$sol~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Homoscédasticité non-respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_2_sites_pourcentage_ss_viola$sol~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Pas de différence significative

## Roche ----

boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$roche~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Roche", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

### Test de la normalité ----

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$roche[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$roche[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$roche[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"], y)
# Normalité respectée

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$roche[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$roche[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$roche[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"], y)
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_2_sites_pourcentage_ss_viola$roche~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Homoscédasticité non-respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_2_sites_pourcentage_ss_viola$roche~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Différence significative

## Litière ----

boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$lit~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Litière", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

### Test de la normalité ----

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$lit[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$lit[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$lit[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"], y)

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$lit[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$lit[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$lit[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"], y)
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_2_sites_pourcentage_ss_viola$lit~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Homoscédasticité respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_2_sites_pourcentage_ss_viola$lit~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Différence significative

## Végétation herbacée ----

boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Végétation herbacée", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

### Test de la normalité ----

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"], y)

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"], y)
# Normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Homoscédasticité non-respectée

### Comparaison de moyennes ----

t.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_herb~jeu_donnees_2_sites_pourcentage_ss_viola$site, var.equal=F)
# Différence significative

## Végétation arbustive ----

boxplot(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb~jeu_donnees_2_sites_pourcentage_ss_viola$site, ylim = c(0,100), xlab="Site", ylab="Pourcentage (%)", main="Végétation arbustive", col = adjustcolor(c("blue", "orange"), alpha.f = 0.2), border = c("blue", "orange"), names = c("", ""), yaxt = "n")
axis(2, at = seq(0, 100, by = 20), las = 1)
text(x = 1:2, y = par("usr")[3] - 9, labels = c("eyne", "jujols"), col = c("blue", "orange"), xpd = TRUE)

### Test de la normalité ----

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="eyne"], y)

y <- rnorm(1000, mean(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]), sd(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"]))
ks.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb[jeu_donnees_2_sites_pourcentage_ss_viola$site=="jujols"], y)
# Pas de normalité

### Test de l'homoscédasticité ----

fligner.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Homoscédasticité non-respectée

### Comparaison de moyennes ----

wilcox.test(jeu_donnees_2_sites_pourcentage_ss_viola$veg_arb~jeu_donnees_2_sites_pourcentage_ss_viola$site)
# Différence significative

