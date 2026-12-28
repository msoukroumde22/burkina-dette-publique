# Dette publique du Burkina Faso, 2015 à 2025

Combien l'État a-t-il emprunté sous Roch Kaboré et sous Ibrahim Traoré, par année de pouvoir ?

![Évolution de la dette](resultats/evolution_dette.png)

| Moyenne par année de pouvoir | Roch Kaboré | Ibrahim Traoré |
|---|---:|---:|
| Emprunts bruts (milliards FCFA) | 1 081 | 1 718 |
| Emprunts bruts (% du PIB) | 11,0 | 12,3 |
| Hausse nette de la dette (milliards FCFA) | 633 | 660 |
| Hausse nette (% du PIB) | 6,6 | 4,7 |

Les emprunts bruts sont plus élevés sous Ibrahim Traoré. La dette a plus augmenté par rapport au PIB sous Roch Kaboré.

![Dette en % du PIB selon deux sources](resultats/dette_pib.png)

![Dette intérieure et extérieure](resultats/encours.png)

![Prêts extérieurs signés](resultats/prets_signes.png)

**Données.** Trésor du Burkina Faso, FMI, Banque mondiale. Le script télécharge les deux dernières, les chiffres du Trésor sont dans `data/tresor.csv`. Les chiffres du Trésor pour 2024 et 2025 viennent d'extraits des bulletins et de la presse, et restent à confirmer.

**Limite.** Ces moyennes décrivent deux périodes. Elles ne mesurent pas l'effet propre de chaque président.

```
Rscript dette_burkina.R
```

Le rapport complet est dans [`rapport/`](rapport/rapport_dette_burkina.pdf).
