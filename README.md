# savepexa

The **SAVE score** (survival after veno-arterial ECMO) for adults receiving VA-ECMO for refractory cardiogenic shock, packaged as a ModelsCloud service. It returns an **integer score (−35 to 17)**, the risk class, and the hospital survival **observed in that class** in the derivation cohort. That survival is not an individual probability.

**Source**
- Schmidt M, Burrell A, Roberts L, et al. Predicting survival after ECMO for refractory cardiogenic shock: the survival after veno-arterial-ECMO (SAVE)-score. *Eur Heart J* 2015;36:2246–2256. [doi:10.1093/eurheartj/ehv194](https://doi.org/10.1093/eurheartj/ehv194).
- Derivation: 3,846 patients in the ELSO registry, 2003–2013. ECMO started during CPR was excluded. External validation: 161 patients at the Alfred Hospital, Melbourne (AUROC 0.90).

## Score (Table 4)

| Item | Points |
|---|---|
| Diagnosis (one or more): myocarditis / refractory VT or VF / post heart or lung transplant | +3 / +2 / +3 |
| Congenital heart disease | −3 |
| Other diagnoses | 0 |
| Age 18–38 / 39–52 / 53–62 / ≥63 years | +7 / +4 / +3 / 0 |
| Weight <65 / 65–89 / ≥90 kg | +1 / +2 / 0 |
| Acute pre-ECMO liver failure / CNS dysfunction / acute renal failure | −3 each |
| Chronic renal failure | −6 |
| Intubation before ECMO ≤10 / 11–29 / ≥30 h | 0 / −2 / −4 |
| Peak inspiratory pressure ≤20 cmH2O | +3 |
| Cardiac arrest before ECMO | −2 |
| Diastolic BP ≥40 mmHg | +3 |
| Pulse pressure ≤20 mmHg | −2 |
| HCO3 ≤15 mmol/L | −3 |
| Constant | −6 |

| Score | Class | Observed hospital survival | Patients (derivation) |
|---|---|---|---|
| 6 to 17 | I | 75% | 151 |
| 1 to 5 | II | 58% | 812 |
| −4 to 0 | III | 42% | 1,626 |
| −9 to −5 | IV | 30% | 997 |
| −35 to −10 | V | 18% | 260 |

- **Definitions** (Table 4 footnotes):
  - Liver failure: bilirubin ≥33 µmol/L or ALT or AST >70 IU/L.
  - Acute renal failure: e.g. creatinine >1.5 mg/dL, with or without renal replacement therapy.
  - Chronic renal failure: kidney damage or GFR <60 mL/min/1.73 m² for ≥3 months.
  - CNS dysfunction: neurotrauma, stroke, encephalopathy, cerebral embolism, or seizure and epileptic syndromes.
  - Blood pressures and HCO3: the worst values within 6 h before cannulation.
- **Boundary choices:**
  - Table 4 lists 65 kg in both the "≤65" and "65–89" bands. This service follows the authors' calculator, which labels the bands "<65", "65–89" and "≥90" kg, so 65 kg scores +2.
  - Ages are in completed years.
  - Intubation above 10 h and below 30 h scores −2.
- **Class I** is ">5" in Table 4 and Table 5. The Results text says "≥5", but the tables are followed here, so a score of 5 is class II.
- **All inputs are required.** The derivation used a "missing" category for physiological variables, but Table 4 gives no rule for missing values.

## Validation

| Check | Result |
|---|---|
| 484 cases computed independently (Python) from Table 4: each band on both sides of its boundary, all diagnosis and organ-failure combinations, both extremes (−35 and 17), 400 random patients | 484 / 484 identical score, class and survival |
| Reference calculator | not run: ELSO's terms forbid automated use, and the archived authors' site was not used |
| Published worked cases | none found. The CRAN `cliot` documentation's SAVE examples omit the −6 constant and add diagnosis weights that Table 4 does not have, so they were not used |

This is validation against the published table only, which is weaker than the usual comparison with a reference calculator.

## Service

`model_run()` takes the following inputs:
- `age`, `weight` (kg)
- `myocarditis`, `vt_vf`, `heart_lung_transplant`, `congenital_heart_disease`
- `liver_failure`, `cns_dysfunction`, `acute_renal_failure`, `chronic_renal_failure`
- `intubation_hours`, `pip` (cmH2O), `cardiac_arrest`
- `diastolic_bp`, `pulse_pressure` (mmHg), `hco3` (mmol/L)

The diagnosis and organ-failure inputs are true/false.

```r
model_run(age = 32, weight = 68, myocarditis = TRUE, vt_vf = FALSE, heart_lung_transplant = FALSE,
          congenital_heart_disease = FALSE, liver_failure = FALSE, cns_dysfunction = FALSE,
          acute_renal_failure = FALSE, chronic_renal_failure = FALSE, intubation_hours = 6,
          pip = 18, cardiac_arrest = FALSE, diastolic_bp = 48, pulse_pressure = 25, hco3 = 21)
# score 12, class I; observed hospital survival 75%
```

The score is a published fact, reimplemented here with citation; no calculator code was copied. The authors advise against using it to decide individual management or futility. This service is for research and education and is not endorsed by the authors.
