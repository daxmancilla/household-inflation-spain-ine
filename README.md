# Household inflation in Spain, 2021-2025: who faced the largest price increases?

Consumer prices in Spain rose 22.1% between 2020 and 2025, with a peak of 8.4% in 2022. That figure describes the average basket, but each household buys a different one. This study computes the cumulative inflation of each of the 19,407 households in the 2024 Household Budget Survey (Encuesta de Presupuestos Familiares, EPF) of the Spanish National Statistics Institute (INE), by combining what each household spends on 382 products with the price change of each product in the Consumer Price Index (IPC). It then compares households by spending level, age, housing tenure, heating fuel, urbanisation and region, and checks the result against the indexation of pensions.

The report (20 pages, in Spanish) is [`informe/Informe_Inflacion_Hogares_EPF_Dax_Mancilla.pdf`](informe/Informe_Inflacion_Hogares_EPF_Dax_Mancilla.pdf). Code comments and figure labels are also in Spanish.

## Main results

- Household inflation varied widely. The median household accumulated 22.2% between 2020 and 2025, the 10% with the least inflation less than 16.3% and the 10% with the most, over 28.3%.
- The 20% of households with the lowest spending per adult equivalent accumulated 23.3%, against 21.2% for the top 20%. Most of the gap opened in 2022 (8.6% against 7.1%), because food and home energy, which rose more than the average, take a larger share of their budget: 26.4% and 9.6% of spending in the bottom quintile, 15.6% and 3.1% in the top one.
- The largest differences are not about spending level. Cumulative inflation was 24.3% for households headed by someone aged 75 or over and 19.7% for those under 35, 24.9% in sparsely populated areas and 21.3% in densely populated ones, and 25.8% for households heated with heating oil against 21.1% for those on natural gas.
- Tenants paying market rent had the lowest measured inflation (18.1%), because rent is 28.4% of their spending and the IPC rent index rose only 8.9%. That index follows all current contracts, not new ones, and the IPC excludes mortgage payments, so this result does not describe the housing costs of people who moved in those years.
- The general indexation of contributory pensions added up to 21.7% over the period, while households living mainly on a retirement pension faced 24.0% inflation. In 2022 pensions rose 2.5% and the prices paid by these households, 8.6%. For 68.6% of them, cumulative inflation exceeded the indexation.
- In a regression with all characteristics, the gap between the bottom and the top spending quintile halves, from 2.0 to 1.0 points. Housing tenure and heating fuel explain more of the variation across households than spending level, and receiving a pension has no effect of its own once age, area, tenure and heating are controlled for.

![Cumulative inflation 2021-2025 by spending decile and contribution of each component](resultados/figuras/F2_acumulada_decil_contribuciones.png)

![Cumulative inflation 2021-2025 by household characteristics](resultados/figuras/F4_acumulada_caracteristicas.png)

## Data

- INE, Encuesta de Presupuestos Familiares 2024, public microdata: expenditure by household and product (COICOP 2018) and household characteristics. The 2023 survey is used as a robustness check.
- INE, Índice de Precios de Consumo, base 2025: annual averages for 2020-2025 by group, subgroup, class and subclass. Since January 2026 the IPC uses the ECOICOP version 2 classification and INE has recalculated the whole series with it. The JSON files from the INE API are included in `datos_originales/ipc/`.
- INE, correspondence table between COICOP 2018 and ECOICOP version 1, used to bring the 2023 basket into the new classification.

The EPF microdata (about 370 MB for both years) are not included. `codigo/00_descargar_datos.R` downloads them from the [INE microdata server](https://www.ine.es/dyngs/INEbase/es/operacion.htm?c=Estadistica_C&cid=1254736176806&menu=resultados&idp=1254735976608) and extracts the text files.

The EPF and the IPC share 4-digit classes, but the fifth digit does not always refer to the same product (code 01124 is poultry in the EPF and offal in the IPC). Each EPF product is therefore matched to an IPC index by name, with a hand-checked table for classes that the IPC splits into several subclasses. 57.4% of monetary spending is priced with subclass indices, 40.8% with class indices and less than 2% with higher levels. The full table is in [`resultados/correspondencia_epf2024_ipc.csv`](resultados/correspondencia_epf2024_ipc.csv).

## Method

Let $s_{hi}$ be the share of product $i$ in the 2024 monetary spending of household $h$, and $P_{it}$ the annual average price index of that product. Household inflation in year $t$ and cumulative inflation are

$$\pi_{ht} = \sum_i s_{hi}\left(\frac{P_{it}}{P_{i,t-1}} - 1\right), \qquad \Pi_h = \prod_{t=2021}^{2025} (1 + \pi_{ht}) - 1$$

which is the approach of Basso, Dimakou and Pidkuyko (2023) for Spain. Imputed rent and other non-monetary spending are excluded, as in the IPC. Cumulative inflation is split exactly into the contributions of food, home energy, motor fuel, rent, restaurants and the rest.

Weighting each household by its spending (the plutocratic aggregate, as in the IPC) gives 21.8% cumulative inflation, against 22.1% in the official IPC.

To separate overlapping characteristics, household cumulative inflation is regressed on spending quintile, age, tenure, urbanisation, household type, heating fuel, main income source, country of birth, education and region, by weighted least squares with heteroskedasticity-robust standard errors. The same model is estimated by quantile regression at the 10th, 50th and 90th percentiles (Koenker and Bassett, 1978). Working-Leser Engel curves relate the budget share of each component to log spending per adult equivalent: the spending elasticity is 0.77 for food, 0.29 for home energy and 1.43 for restaurants and accommodation.

## Robustness

| Difference in cumulative inflation (points) | Main | Lowe index | 2023 basket | 13 IPC groups only | Income quintiles |
|---|---|---|---|---|---|
| Bottom vs top spending quintile | +2.0 | +0.8 | +3.3 | +1.6 | +1.2 |
| Aged 75+ vs under 35 | +4.6 | +3.8 | +4.4 | +1.0 | |
| Sparsely vs densely populated area | +3.7 | +3.0 | +3.5 | +0.5 | |
| Outright owners vs market tenants | +5.7 | +5.1 | +5.3 | -0.8 | |
| Heating oil vs natural gas | +4.7 | +3.4 | +4.4 | +0.5 | |

The gaps keep their sign and size with a Lowe index and with the 2023 basket. The gap between spending quintiles is always positive, but its size depends on the index formula. With only the 13 IPC groups, most differences disappear because rent, electricity, gas and heating oil are in the same group and their prices moved very differently, so measuring household inflation requires product detail.

## Limitations

The basket is fixed at 2024 and prices are national, so the study does not capture substitution, regional price differences or differences between shops and brands. The IPC rent index follows current contracts and the IPC excludes mortgage payments. The public EPF file does not identify strata or primary sampling units, so standard errors do not reflect the survey design. Regression coefficients describe associations, not causal effects.

## How to run

```r
install.packages(c("data.table", "jsonlite", "ggplot2", "sandwich", "lmtest", "quantreg", "readxl"))
```

Then, from the `codigo/` folder:

```
Rscript ejecutar_todo.R
```

The first run downloads the EPF microdata from INE. Figures are saved in `resultados/figuras/` and the LaTeX tables in `informe/tablas/`. The report compiles with `pdflatex` from the `informe/` folder.

## Repository structure

```
household-inflation-spain-ine/
├── codigo/
│   ├── ejecutar_todo.R            # runs the whole pipeline in order
│   ├── 00_config.R                # paths, parameters, sources and helper functions
│   ├── 00_descargar_datos.R       # downloads and extracts the EPF microdata
│   ├── 01_preparar_ipc.R          # IPC annual averages by group, subgroup, class and subclass
│   ├── 02_correspondencia.R       # matches each EPF product to an IPC index
│   ├── 03_preparar_epf.R          # households, characteristics and budget shares
│   ├── 04_inflacion_hogares.R     # household inflation, contributions and validation
│   ├── 05_descriptivos.R          # inflation by group, pensions and figures
│   ├── 06_modelos.R               # weighted and quantile regressions, Engel curves
│   ├── 07_robustez.R              # Lowe index, 2023 basket, group level, income quintiles
│   └── 08_tablas_latex.R          # tables and figures cited in the report
├── datos_originales/ipc/          # IPC series from the INE API
├── resultados/                    # figures and product correspondence table
└── informe/                       # report: LaTeX source, tables and PDF
```

## References

- Basso, H. S., Dimakou, O. and Pidkuyko, M. (2023). How inflation varies across Spanish households. *Documentos Ocasionales* 2307, Banco de España.
- Jaravel, X. (2021). Inflation inequality: Measurement, causes, and policy implications. *Annual Review of Economics*, 13, 599-629.
- Kaplan, G. and Schulhofer-Wohl, S. (2017). Inflation at the household level. *Journal of Monetary Economics*, 91, 19-38.
- Koenker, R. and Bassett, G. (1978). Regression quantiles. *Econometrica*, 46(1), 33-50.
- Prais, S. J. (1959). Whose cost of living? *The Review of Economic Studies*, 26(2), 126-134.

The report cites the full list.

## Author

Dax Mancilla, economist. [github.com/daxmancilla](https://github.com/daxmancilla)
