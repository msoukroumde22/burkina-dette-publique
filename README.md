# Dette publique du Burkina Faso, 2015 à 2025

Combien l'État a-t-il emprunté sous Roch Kaboré et sous Ibrahim Traoré, par année de pouvoir ?

![Évolution de la dette](resultats/evolution_dette.png)

La dette passe d'environ 2 190 à 8 693 milliards de FCFA en dix ans : elle est multipliée par quatre. La hausse est lente jusqu'en 2017, puis s'accélère. L'année 2021 est la plus forte, avec 1 221 milliards de plus. En part du PIB, l'histoire change après 2022 : le ratio recule de 59,2 % à 53,2 %. La dette n'a pourtant pas baissé. C'est le PIB en valeur qui a augmenté plus vite qu'elle.

| Moyenne par année de pouvoir | Roch Kaboré | Ibrahim Traoré |
|---|---:|---:|
| Emprunts bruts (milliards FCFA) | 1 081 | 1 718 |
| Emprunts bruts (% du PIB) | 11,0 | 12,3 |
| Hausse nette de la dette (milliards FCFA) | 633 | 660 |
| Hausse nette (% du PIB) | 6,6 | 4,7 |

Les emprunts bruts sont plus élevés sous Ibrahim Traoré. La dette a plus augmenté par rapport au PIB sous Roch Kaboré.

![Dette en % du PIB selon deux sources](resultats/dette_pib.png)

Les deux courbes se suivent de très près, alors que leurs sources sont différentes. L'écart le plus grand est de 1,7 point, en 2020. Cela rend le niveau de la dette crédible, et je peux m'appuyer sur ce ratio pour comparer les deux périodes.

![Dette intérieure et extérieure](resultats/encours.png)

La dette intérieure est multipliée par sept entre 2016 et 2025, la dette extérieure par deux. L'État s'est donc tourné vers le marché régional. Ce choix a un prix : ces emprunts coûtent environ 5 % par an et se remboursent en 3 ans en moyenne, contre 1 % et près de 13 ans à l'extérieur. Environ 30 % du saut de 2019 vient du reclassement de la dette envers le FMI.

![Prêts extérieurs signés](resultats/prets_signes.png)

Les engagements envers l'extérieur montent presque sans arrêt de 2016 à 2021, de 494 à 1 276 millions de dollars. Ils s'effondrent en 2022, année de deux coups d'État, puis retrouvent dès 2023 leur niveau d'avant. L'idée que le pays aurait cessé d'emprunter à l'étranger ne tient donc pas. Ces montants varient beaucoup d'une année à l'autre, car quelques gros prêts suffisent à changer le total.

**Données.** Trésor du Burkina Faso, FMI, Banque mondiale. Le script télécharge les deux dernières, les chiffres du Trésor sont dans `data/tresor.csv`. Les chiffres du Trésor pour 2024 et 2025 viennent d'extraits des bulletins et de la presse, et restent à confirmer.

**Limite.** Ces moyennes décrivent deux périodes. Elles ne mesurent pas l'effet propre de chaque président.

```
Rscript dette_burkina.R
```

Le rapport complet est dans [`rapport/`](rapport/rapport_dette_burkina.pdf).
