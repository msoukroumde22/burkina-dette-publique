# Dette du Burkina Faso : Kaboré / Traoré
# packages : ggplot2, jsonlite

library(ggplot2)
library(jsonlite)
dir.create("resultats", showWarnings = FALSE)


# banque mondiale (WDI)
wdi <- function(code) {
  x <- fromJSON(paste0("https://api.worldbank.org/v2/country/BFA/indicator/", code,
                       "?format=json&per_page=100"))[[2]]
  x$value[match(2015:2025, x$date)]
}

# banque mondiale, base sur la dette extérieure, en millions de dollars
ids <- function(code) {
  x <- fromJSON(paste0("https://api.worldbank.org/v2/sources/6/country/BFA/series/", code,
                       "/counterpart-area/WLD/time/all/data?format=json&per_page=500"))$source$data
  an <- sapply(x$variable, function(v) v$value[v$concept == "Time"])
  x$value[match(2015:2025, an)] / 1e6
}

# FMI
fmi <- function(code) {
  x <- fromJSON(paste0("https://www.imf.org/external/datamapper/api/v1/", code, "/BFA"))
  unlist(x$values[[code]]$BFA)[as.character(2015:2025)]
}

d <- data.frame(annee = 2015:2025)
d$pib <- wdi("NY.GDP.MKTP.CN") / 1e9
d$prix <- wdi("FP.CPI.TOTL")
d$militaire <- wdi("MS.MIL.XPND.GD.ZS")
d$prets_signes <- ids("DT.COM.DPPG.CD")
d$prets_recus <- ids("DT.DIS.DPPG.CD")
d$dette_ext_bm <- ids("DT.DOD.DPPG.CD")
d$ratio_fmi <- fmi("GGXWDG_NGDP")

# bulletins du trésor, saisis à la main
# attention, la dette FMI passe en dette intérieure à partir de 2019
fichier <- "data/tresor.csv"
if (!file.exists(fichier)) {
  fichier <- "https://raw.githubusercontent.com/msoukroumde22/burkina-dette-publique/main/data/tresor.csv"
}
tresor <- read.csv(fichier, encoding = "UTF-8")
d <- merge(d, tresor, all.x = TRUE)

d$dette <- d$dette_ext + d$dette_int
# pas de chiffre du trésor pour 2015, on prend le ratio du FMI
d$dette[1] <- d$ratio_fmi[1] / 100 * d$pib[1]

d$hausse <- c(NA, diff(d$dette))
d$ratio <- 100 * d$dette / d$pib
d$part_int <- 100 * d$dette_int / d$dette
d$defl <- d$prix / d$prix[d$annee == 2025]

write.csv(d, "resultats/base_dette_burkina.csv", row.names = FALSE, fileEncoding = "UTF-8")


# moyennes par année de pouvoir
# 2022 : 24 jours pour Kaboré, 92 pour Traoré, le reste c'est Damiba
duree_K <- as.numeric(as.Date("2022-01-24") - as.Date("2015-12-29")) / 365.25
duree_T <- as.numeric(as.Date("2025-12-31") - as.Date("2022-09-30")) / 365.25

par_an <- function(x) {
  K <- sum(x[d$annee %in% 2016:2021]) + x[d$annee == 2022] * 24 / 365
  Tr <- sum(x[d$annee %in% 2023:2025]) + x[d$annee == 2022] * 92 / 365
  round(c(K / duree_K, Tr / duree_T), 1)
}

tab <- rbind(
  par_an(d$tirages),
  par_an(d$tirages / d$defl),
  par_an(100 * d$tirages / d$pib),
  par_an(d$prets_signes),
  par_an(d$hausse),
  par_an(d$hausse / d$defl),
  par_an(100 * d$hausse / d$pib)
)
tab <- data.frame(
  mesure = c("Emprunts bruts (milliards FCFA)", "Emprunts bruts (milliards FCFA de 2025)",
             "Emprunts bruts (% du PIB)", "Prêts extérieurs signés (millions USD)",
             "Hausse nette de la dette (milliards FCFA)", "Hausse nette (milliards FCFA de 2025)",
             "Hausse nette (% du PIB)"),
  kabore = tab[, 1], traore = tab[, 2])
print(tab)
write.csv(tab, "resultats/comparaison.csv", row.names = FALSE, fileEncoding = "UTF-8")

# si on prend seulement les 3 dernières années pleines de chacun
K3 <- d$annee %in% 2019:2021
Tr3 <- d$annee %in% 2023:2025
trois <- data.frame(
  mesure = c("Emprunts bruts (milliards FCFA)", "Emprunts bruts (% du PIB)", "Hausse nette (milliards FCFA)"),
  kabore_2019_2021 = c(mean(d$tirages[K3]), mean(100 * d$tirages[K3] / d$pib[K3]), mean(d$hausse[K3])),
  traore_2023_2025 = c(mean(d$tirages[Tr3]), mean(100 * d$tirages[Tr3] / d$pib[Tr3]), mean(d$hausse[Tr3])))
trois[, 2:3] <- round(trois[, 2:3], 1)
print(trois)
write.csv(trois, "resultats/trois_dernieres_annees.csv", row.names = FALSE, fileEncoding = "UTF-8")

# est-ce que les sources disent la même chose ?
verif <- data.frame(annee = d$annee, tresor = d$ratio, fmi = d$ratio_fmi, ecart = d$ratio_fmi - d$ratio,
                    ext_tresor = d$dette_ext * 1000 / d$taux_fin, ext_bm = d$dette_ext_bm)
verif <- round(verif[verif$annee > 2015, ], 1)
print(verif)
write.csv(verif, "resultats/controle_sources.csv", row.names = FALSE)


# graphiques
theme_set(theme_minimal(base_size = 13) +
            theme(legend.position = "top", legend.title = element_blank(),
                  panel.grid.minor = element_blank(), plot.title = element_text(face = "bold")))

d$periode <- "Ibrahim Traoré"
d$periode[d$annee <= 2021] <- "Roch Kaboré"
d$periode[d$annee == 2022] <- "Transition"
d$periode <- factor(d$periode, levels = c("Roch Kaboré", "Transition", "Ibrahim Traoré"))
d16 <- d[d$annee > 2015, ]

g1 <- ggplot(d16, aes(annee, prets_signes, fill = periode)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = round(prets_signes)), vjust = -0.5, size = 3.6) +
  scale_fill_manual(values = c("#1f5a94", "#b5b5b5", "#d9722e")) +
  scale_x_continuous(breaks = 2016:2025) +
  scale_y_continuous(expand = expansion(c(0.05, 0.1))) +
  labs(title = "Prêts extérieurs signés chaque année", subtitle = "Millions de dollars courants",
       x = NULL, y = NULL, caption = "Source : Banque mondiale, International Debt Statistics")
print(g1)
ggsave("resultats/prets_signes.png", g1, width = 9, height = 5.2, dpi = 150, bg = "white")

compo <- rbind(data.frame(annee = d16$annee, type = "Dette extérieure", val = d16$dette_ext),
               data.frame(annee = d16$annee, type = "Dette intérieure", val = d16$dette_int))
g2 <- ggplot(compo, aes(annee, val, fill = type)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = c("#1f5a94", "#d9722e")) +
  scale_x_continuous(breaks = 2016:2025) +
  labs(title = "Encours de la dette, en milliards de FCFA", x = NULL, y = NULL,
       caption = "Source : Trésor du Burkina Faso.\nDette envers le FMI classée en extérieure jusqu'en 2018, en intérieure ensuite.")
print(g2)
ggsave("resultats/encours.png", g2, width = 9, height = 5.2, dpi = 150, bg = "white")

g3 <- ggplot(d, aes(annee)) +
  annotate("rect", xmin = 2021.5, xmax = 2022.5, ymin = -Inf, ymax = Inf, alpha = 0.12) +
  annotate("text", x = c(2018, 2022, 2024), y = 66, label = c("Roch Kaboré", "Transition", "Ibrahim Traoré"), size = 3.8) +
  geom_line(aes(y = ratio_fmi, colour = "FMI"), linewidth = 1.1) +
  geom_point(aes(y = ratio_fmi, colour = "FMI"), size = 2.4) +
  geom_line(data = d16, aes(y = ratio, colour = "Trésor et Banque mondiale"), linewidth = 1.1) +
  geom_point(data = d16, aes(y = ratio, colour = "Trésor et Banque mondiale"), size = 2.4) +
  scale_colour_manual(values = c("#1f7a5c", "#d9722e")) +
  scale_x_continuous(breaks = 2015:2025) +
  ylim(0, 68) +
  labs(title = "Dette publique en % du PIB : deux sources qui concordent", x = NULL, y = NULL,
       caption = "Sources : FMI ; bulletins du Trésor burkinabè rapportés au PIB de la Banque mondiale")
print(g3)
ggsave("resultats/dette_pib.png", g3, width = 9, height = 5.2, dpi = 150, bg = "white")

# courbe d'évolution, les points sont placés en fin d'année (fin 2015 = 2016 sur l'axe)
evol <- rbind(data.frame(x = d$annee + 1, val = d$dette, mesure = "Encours (milliards de FCFA)"),
              data.frame(x = d$annee + 1, val = d$ratio_fmi, mesure = "Dette en % du PIB (FMI)"))
evol$mesure <- factor(evol$mesure, levels = unique(evol$mesure))
evol$lab <- ifelse(evol$val > 100, format(round(evol$val), big.mark = " ", trim = TRUE),
                   sub(".", ",", sprintf("%.1f", evol$val), fixed = TRUE))
pouvoir <- data.frame(debut = c(2016, 2022.07, 2022.75), fin = c(2022.07, 2022.75, 2026),
                      nom = factor(1:3, labels = c("Roch Kaboré", "P.-H. Damiba", "Ibrahim Traoré")))

g4 <- ggplot(evol, aes(x, val)) +
  geom_rect(data = pouvoir, aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf, fill = nom),
            inherit.aes = FALSE, alpha = 0.16) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.8) +
  geom_point(data = evol[1, ], shape = 21, size = 2.8, fill = "white") +
  geom_text(data = evol[evol$x %in% c(2016, 2019, 2022, 2023, 2026), ], aes(label = lab), vjust = -1.1, size = 3.7) +
  facet_wrap(~mesure, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#1f5a94", "#808080", "#d9722e")) +
  scale_x_continuous(breaks = 2016:2026, labels = paste("fin", 2015:2025)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, 0.25))) +
  labs(title = "Évolution de la dette publique du Burkina Faso", x = NULL, y = NULL,
       caption = "Sources : Trésor du Burkina Faso, FMI.\nPoint blanc : encours de 2015 estimé à partir du ratio du FMI.") +
  theme(strip.text = element_text(face = "bold", hjust = 0), axis.text.x = element_text(size = 9))
print(g4)
ggsave("resultats/evolution_dette.png", g4, width = 9, height = 7.2, dpi = 150, bg = "white")

# les images sont aussi enregistrées ici
cat("Graphiques enregistrés dans", normalizePath("resultats"), "\n")
