# People & HR Analytics: Determinanti del Turnover ed Equità Retributiva

Analisi econometrica end-to-end sviluppata in **R** sul dataset pubblico *IBM HR Analytics Employee Attrition & Performance* (1.470 dipendenti). Il progetto individua i fattori associati alle dimissioni volontarie, verifica l'assenza di differenziali retributivi di genere a parità di inquadramento e stima l'impatto economico di una riduzione degli straordinari.

---

## Risultati principali

| Ambito | Metrica / Modello | Risultato | Evidenza operativa |
| :--- | :--- | :--- | :--- |
| **Driver Turnover** | Regressione Logistica (GLM) | **OR Straordinari = 5,18** ($p < 0,001$) | Gli straordinari quintuplicano l'odds di dimissione a parità di ruolo, livello e soddisfazione |
| **Equità Retributiva** | OLS log-lineare ($\text{Adj. } R^2 = 0,89$) | **$p = 0,7028$** (HC3: **$0,6968$**) | Nessun gap salariale sistematico di genere; il *Compa-Ratio* isola i singoli profili sotto il 90% |
| **Costo Turnover** | Valutazione economica (75% RAL) | **96,1%** su R&D e Sales | Sales registra il tasso di uscita più alto (**20,6%**), R&D il maggior costo assoluto |
| **Simulazione What-If** | Monte Carlo (1.000 iterazioni) | **1.192.098\$** risparmiati | Ridurre del 30% il ricorso agli straordinari genera un risparmio medio di 1,19M\$ (IC 95%: 1,06M\$–1,33M\$) |

---

## Anteprima delle visualizzazioni

### 1. Determinanti delle dimissioni volontarie (Odds Ratio, IC 95%)
![Forest Plot Odds Ratio](output/charts/01_forest_plot_odds_ratio.png)

### 2. Audit retributivo: distribuzione del Compa-Ratio per livello e genere
![Pay Equity Compa-Ratio](output/charts/02_pay_equity_comparatio.png)

### 3. Impatto economico annuo del turnover per dipartimento
![Turnover Cost by Department](output/charts/03_turnover_cost_dept.png)

---

## Metodologia e struttura della pipeline

1. **Data Quality Audit & Feature Engineering:** controllo integrità su 1.470 record (0 missing, 0 duplicati, rimozione variabili a varianza zero) e costruzione di metriche HR (*Compa-Ratio* per gruppo di pari Ruolo $\times$ Livello, indice di stagnazione carrieristica, costo stimato di sostituzione).
2. **Modelli Econometrici & Diagnostica:**
   - **GLM Binomiale:** stima degli Odds Ratio di uscita con controllo della multicollinearità tramite GVIF corretto (tutti i valori inferiori a 2).
   - **OLS Log-Lineare:** stima del differenziale retributivo di genere con correzione degli errori standard robusti all'eteroschedasticità (White HC3).
3. **Simulazione Monte Carlo:** 1.000 replicazioni casuali su un taglio del 30% degli straordinari per quantificare la distribuzione del risparmio atteso.
4. **Riconciliazione automatica:** controlli integrati a fine script per verificare l'integrità dei file esportati e la coerenza numerica con il report PDF.

---

## Come riprodurre l'analisi

1. Clona la repository e apri la cartella principale come working directory in RStudio.
2. Verifica di avere installati i pacchetti `dplyr`, `tidyr`, `readr`, `ggplot2`, `broom`, `car`, `scales`.
3. Esegui lo script completo:
   ```r
   source("scripts/hr_attrition_pay_equity.R")
