paquets <- c("ggplot2", "dplyr", "tidyr", "jsonlite")
manquants <- setdiff(paquets, rownames(installed.packages()))
if (length(manquants)) install.packages(manquants, repos = "https://cloud.r-project.org")
library(ggplot2)
library(dplyr)
library(tidyr)
library(jsonlite)

dir.create("resultats", showWarnings = FALSE)
options(timeout = 120, digits = 6)
debut <- 2015
fin <- 2025

# Banque mondiale, indicateurs généraux
bm <- function(code, nom) {
  url <- paste0("https://api.worldbank.org/v2/country/BFA/indicator/", code, "?format=json&per_page=100")
  x <- fromJSON(url)[[2]]
  data.frame(annee = as.integer(x$date), serie = nom, valeur = as.numeric(x$value))
}

# Banque mondiale, International Debt Statistics (les années après 2025 sont des échéances prévues)
ids <- function(code, nom) {
  url <- paste0("https://api.worldbank.org/v2/sources/6/country/BFA/series/", code,
                "/counterpart-area/WLD/time/all/data?format=json&per_page=500")
  x <- fromJSON(url, simplifyVector = FALSE)$source$data
  annee <- sapply(x, function(r) Filter(function(v) v$concept == "Time", r$variable)[[1]]$value)
  valeur <- sapply(x, function(r) if (is.null(r$value)) NA_real_ else as.numeric(r$value))
  data.frame(annee = as.integer(annee), serie = nom, valeur = valeur / 1e6)
}

# FMI, World Economic Outlook et Fiscal Monitor
fmi <- function(code, nom) {
  x <- fromJSON(paste0("https://www.imf.org/external/datamapper/api/v1/", code, "/BFA"))$values[[code]]$BFA
  data.frame(annee = as.integer(names(x)), serie = nom, valeur = as.numeric(unlist(x)))
}

international <- bind_rows(
  bm("NY.GDP.MKTP.CN", "pib_fcfa"),
  bm("FP.CPI.TOTL", "prix"),
  bm("PA.NUS.FCRF", "fcfa_par_dollar"),
  bm("SP.POP.TOTL", "population"),
  bm("MS.MIL.XPND.GD.ZS", "depenses_militaires_pib"),
  ids("DT.COM.DPPG.CD", "prets_signes_musd"),
  ids("DT.DIS.DPPG.CD", "prets_recus_musd"),
  ids("DT.AMT.DPPG.CD", "principal_rembourse_musd"),
  ids("DT.INT.DPPG.CD", "interets_musd"),
  ids("DT.DOD.DPPG.CD", "dette_ext_publique_musd"),
  ids("DT.DOD.DIMF.CD", "dette_fmi_musd"),
  fmi("GGXWDG_NGDP", "dette_pib_fmi"),
  fmi("GGXCNL_NGDP", "solde_pib_fmi"),
  fmi("GGR_G01_GDP_PT", "recettes_pib_fmi")
) |>
  filter(annee >= debut, annee <= fin) |>
  pivot_wider(names_from = serie, values_from = valeur) |>
  arrange(annee)

# Trésor du Burkina Faso, milliards de FCFA, fin d'année
# À partir de 2019, la dette envers le FMI est classée en dette intérieure (via la BCEAO)
# tirages : emprunts bruts de l'année, bons du Trésor compris ; 2024 : 1474,96 intérieurs, soit 79,9 % du total
# taux_fin : FCFA pour un dollar en fin d'année, déduit des montants en dollars des bulletins
tresor <- read.csv(text = "annee,dette_ext,dette_int,tirages,taux_fin,source
2016,1728.50,730.97,335.67,NA,Bulletin 1-2022
2017,1711.56,1024.20,467.15,NA,Bulletin 1-2022
2018,1870.19,1456.39,561.37,NA,Bulletin 1-2022
2019,2039.36,1912.92,1128.40,NA,Bulletin 3-2024
2020,2240.32,2525.13,1739.45,NA,Bulletin 3-2024 ; tirages révisés 1-2025 (extrait)
2021,2629.54,3356.64,2222.75,576.89,Bulletin 3-2024
2022,2858.79,3876.87,1666.96,NA,Bulletin 3-2024
2023,2966.68,3979.84,1243.47,NA,Bulletin 3-2024
2024,3252.08,4777.51,1846.01,633.74,Bulletin 1-2025 (extrait)
2025,3496.65,5196.02,2078.46,559.01,Bulletin 1-2026 (extrait et presse)")

base <- international |>
  left_join(tresor, by = "annee") |>
  mutate(
    periode = case_when(annee == 2015 ~ "Avant Kaboré", annee <= 2021 ~ "Roch Kaboré",
                        annee == 2022 ~ "Transition", TRUE ~ "Ibrahim Traoré"),
    dette = dette_ext + dette_int,
    dette_pib_tresor = 100 * dette * 1e9 / pib_fcfa,
    dette_reelle_2025 = dette * prix[annee == fin] / prix,
    dette_par_habitant = dette * 1e9 / population,
    part_interieure = 100 * dette_int / dette,
    ecart_fmi_tresor = dette_pib_fmi - dette_pib_tresor,
    ext_tresor_musd = dette_ext * 1000 / taux_fin
  )
base <- base |>
  mutate(
    encours = coalesce(dette, dette_pib_fmi / 100 * pib_fcfa / 1e9),
    hausse = encours - lag(encours),
    deflateur = prix / prix[annee == fin],
    pib = pib_fcfa / 1e9
  )

write.csv(base, "resultats/base_dette_burkina.csv", row.names = FALSE, fileEncoding = "UTF-8")

# Moyenne par année de pouvoir ; 2022 est répartie au nombre de jours, sans la part de P.-H. Damiba
duree_k <- as.numeric(as.Date("2022-01-24") - as.Date("2015-12-29")) / 365.25
duree_t <- as.numeric(as.Date("2025-12-31") - as.Date("2022-09-30")) / 365.25
par_an <- function(x) {
  names(x) <- base$annee
  c(kabore = (sum(x[as.character(2016:2021)]) + 24 / 365 * x[["2022"]]) / duree_k,
    traore = (sum(x[as.character(2023:2025)]) + 92 / 365 * x[["2022"]]) / duree_t)
}
comparaison <- with(base, rbind(
  "Emprunts bruts (milliards FCFA)" = par_an(tirages),
  "Emprunts bruts (milliards FCFA de 2025)" = par_an(tirages / deflateur),
  "Emprunts bruts (% du PIB)" = par_an(100 * tirages / pib),
  "Prêts extérieurs signés (millions USD)" = par_an(prets_signes_musd),
  "Hausse nette de la dette (milliards FCFA)" = par_an(hausse),
  "Hausse nette (milliards FCFA de 2025)" = par_an(hausse / deflateur),
  "Hausse nette (% du PIB)" = par_an(100 * hausse / pib)
))
comparaison <- data.frame(mesure = rownames(comparaison), round(comparaison, 1), row.names = NULL)
write.csv(comparaison, "resultats/comparaison.csv", row.names = FALSE, fileEncoding = "UTF-8")

moyenne <- function(x, ans) mean(x[base$annee %in% ans])
trois_ans <- with(base, data.frame(
  mesure = c("Emprunts bruts (milliards FCFA)", "Emprunts bruts (% du PIB)", "Hausse nette (milliards FCFA)"),
  kabore_2019_2021 = c(moyenne(tirages, 2019:2021), moyenne(100 * tirages / pib, 2019:2021), moyenne(hausse, 2019:2021)),
  traore_2023_2025 = c(moyenne(tirages, 2023:2025), moyenne(100 * tirages / pib, 2023:2025), moyenne(hausse, 2023:2025))))
trois_ans[, 2:3] <- round(trois_ans[, 2:3], 1)
write.csv(trois_ans, "resultats/trois_dernieres_annees.csv", row.names = FALSE, fileEncoding = "UTF-8")

controle <- base |>
  filter(annee >= 2016) |>
  transmute(annee, dette_pib_tresor, dette_pib_fmi, ecart_fmi_tresor, ext_tresor_musd,
            ext_banque_mondiale_musd = dette_ext_publique_musd) |>
  mutate(across(-annee, \(x) round(x, 1)))
write.csv(controle, "resultats/controle_sources.csv", row.names = FALSE)

couleurs <- c("Avant Kaboré" = "#b5b5b5", "Roch Kaboré" = "#1f5a94", "Transition" = "#b5b5b5", "Ibrahim Traoré" = "#d9722e")
theme_set(theme_minimal(base_size = 13) + theme(
  legend.position = "top", legend.title = element_blank(), panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(), plot.title = element_text(face = "bold")))
enregistrer <- function(p, nom) ggsave(paste0("resultats/", nom, ".png"), p, width = 9, height = 5.2, dpi = 150, bg = "white")

g1 <- ggplot(filter(base, annee >= 2016), aes(annee, prets_signes_musd, fill = periode)) +
  geom_col(width = .7) +
  geom_text(aes(label = round(prets_signes_musd)), vjust = -.5, size = 3.6) +
  scale_fill_manual(values = couleurs, breaks = names(couleurs)[2:4]) +
  scale_x_continuous(breaks = 2016:2025) +
  labs(title = "Prêts extérieurs signés chaque année", subtitle = "Millions de dollars courants",
       x = NULL, y = NULL, caption = "Source : Banque mondiale, International Debt Statistics")
enregistrer(g1, "prets_signes")

g2 <- base |>
  select(annee, FMI = dette_pib_fmi, "Trésor et Banque mondiale" = dette_pib_tresor) |>
  pivot_longer(-annee) |>
  filter(!is.na(value)) |>
  ggplot(aes(annee, value, colour = name)) +
  annotate("rect", xmin = 2021.5, xmax = 2022.5, ymin = -Inf, ymax = Inf, alpha = .12) +
  annotate("text", x = c(2018, 2022, 2024), y = 66, label = c("Roch Kaboré", "Transition", "Ibrahim Traoré"), size = 3.8) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.4) +
  scale_colour_manual(values = c("#1f7a5c", "#d9722e")) +
  scale_x_continuous(breaks = 2015:2025) +
  expand_limits(y = 0) +
  labs(title = "Dette publique en % du PIB : deux sources qui concordent", x = NULL, y = NULL,
       caption = "Sources : FMI ; bulletins du Trésor burkinabè rapportés au PIB de la Banque mondiale")
enregistrer(g2, "dette_pib")

g3 <- base |>
  filter(annee >= 2016) |>
  select(annee, "Dette intérieure" = dette_int, "Dette extérieure" = dette_ext) |>
  pivot_longer(-annee) |>
  ggplot(aes(annee, value, fill = name)) +
  geom_col(width = .7) +
  scale_fill_manual(values = c("Dette intérieure" = "#d9722e", "Dette extérieure" = "#1f5a94")) +
  scale_x_continuous(breaks = 2016:2025) +
  labs(title = "Encours de la dette, en milliards de FCFA", x = NULL, y = NULL,
       caption = "Source : Trésor du Burkina Faso. Dette envers le FMI classée en extérieure jusqu'en 2018, en intérieure ensuite.")
enregistrer(g3, "encours")

evolution <- base |>
  mutate(estime = annee == 2015) |>
  select(annee, estime, "Encours (milliards de FCFA)" = encours, "Dette en % du PIB (FMI)" = dette_pib_fmi) |>
  pivot_longer(-c(annee, estime), names_to = "mesure") |>
  mutate(estime = estime & grepl("Encours", mesure), mesure = factor(mesure, unique(mesure)),
         etiquette = ifelse(annee %in% c(2015, 2018, 2021, 2022, 2025),
                            ifelse(value > 100, format(round(value), big.mark = " ", trim = TRUE),
                                   format(round(value, 1), decimal.mark = ",", trim = TRUE)), NA))
bandes <- data.frame(debut = c(2016, 2022.07, 2022.75), fin = c(2022.07, 2022.75, 2026),
                     pouvoir = factor(c("Roch Kaboré", "P.-H. Damiba", "Ibrahim Traoré"),
                                      c("Roch Kaboré", "P.-H. Damiba", "Ibrahim Traoré")))
g4 <- ggplot(evolution) +
  geom_rect(data = bandes, aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf, fill = pouvoir), alpha = .16) +
  geom_line(aes(annee + 1, value), linewidth = 1.2, colour = "#222222") +
  geom_point(aes(annee + 1, value, shape = estime), size = 2.8, fill = "white", colour = "#222222", show.legend = FALSE) +
  geom_text(aes(annee + 1, value, label = etiquette), vjust = -1.1, size = 3.7, na.rm = TRUE) +
  facet_wrap(~mesure, ncol = 1, scales = "free_y") +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 21)) +
  scale_fill_manual(values = c("#1f5a94", "#808080", "#d9722e")) +
  scale_x_continuous(breaks = 2016:2026, labels = paste("fin", 2015:2025), expand = expansion(c(.04, .04))) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, .16))) +
  labs(title = "Évolution de la dette publique du Burkina Faso", x = NULL, y = NULL,
       caption = "Sources : Trésor du Burkina Faso, FMI. Point blanc : encours de 2015 estimé à partir du ratio du FMI.") +
  theme(strip.text = element_text(face = "bold", hjust = 0), axis.text.x = element_text(size = 9))
ggsave("resultats/evolution_dette.png", g4, width = 9, height = 7.2, dpi = 150, bg = "white")

print(comparaison, row.names = FALSE)
print(trois_ans, row.names = FALSE)
print(as.data.frame(controle), row.names = FALSE)
