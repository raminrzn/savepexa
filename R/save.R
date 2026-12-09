# SAVE score (Schmidt et al., Eur Heart J 2015;36:2246-2256, Table 4 "The survival
# after veno-arterial-extracorporeal membrane oxygenation-score"):
#   Acute cardiogenic shock diagnosis group (select one or more):
#     myocarditis +3, refractory VT/VF +2, post heart or lung transplantation +3,
#     congenital heart disease -3, other diagnoses 0
#   Age 18-38 +7, 39-52 +4, 53-62 +3, >=63 0
#   Weight <=65 +1, 65-89 +2, >=90 0 (65 appears in both bands; see .sv_weight_points)
#   Acute pre-ECMO organ failures: liver -3, CNS dysfunction -3, renal -3
#   Chronic renal failure -6
#   Intubation before ECMO <=10 h 0, 11-29 h -2, >=30 h -4
#   Peak inspiratory pressure <=20 cmH2O +3
#   Pre-ECMO cardiac arrest -2
#   Diastolic blood pressure >=40 mmHg +3; pulse pressure <=20 mmHg -2;
#   HCO3 <=15 mmol/L -3 (worst values within 6 h before cannulation)
#   Constant added to all scores -6. Total -35 to 17.
# Hospital survival by risk class (Table 4; class sizes from Figure 2A):
#   >5 I 75% (n 151), 1-5 II 58% (812), -4 to 0 III 42% (1626),
#   -9 to -5 IV 30% (997), <=-10 V 18% (260).

.sv_classes <- list(
  I = list(scores = "6 to 17 (above 5)", survival = 75, n = 151),
  II = list(scores = "1 to 5", survival = 58, n = 812),
  III = list(scores = "-4 to 0", survival = 42, n = 1626),
  IV = list(scores = "-9 to -5", survival = 30, n = 997),
  V = list(scores = "-35 to -10", survival = 18, n = 260))

.sv_number <- function(x, name, lo, hi, hint = "") {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L) stop(name, " must be a single number.", call. = FALSE)
  if (is.character(x)) {
    v <- suppressWarnings(as.numeric(trimws(x)))
    if (is.na(v)) stop(name, " must be a number (use '.' as the decimal mark); got '", x, "'.",
                       call. = FALSE)
    x <- v
  }
  if (is.logical(x) || !is.numeric(x) || is.na(x) || !is.finite(x))
    stop(name, " must be a finite number.", call. = FALSE)
  if (x < lo || x > hi)
    stop(name, " must be between ", lo, " and ", hi, "; got ", x, ".", hint, call. = FALSE)
  as.numeric(x)
}

.sv_flag <- function(x, name) {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L) stop(name, " must be a single true/false value.", call. = FALSE)
  if (is.logical(x) && !is.na(x)) return(x)
  if (is.numeric(x) && x %in% c(0, 1)) return(x == 1)
  if (is.character(x)) {
    s <- tolower(trimws(x))
    if (s %in% c("true", "yes", "y", "1")) return(TRUE)
    if (s %in% c("false", "no", "n", "0")) return(FALSE)
  }
  stop(name, " must be true or false; got '", format(x), "'.", call. = FALSE)
}

# Ages are banded in completed years (18-38, 39-52, 53-62, >=63).
.sv_age_points <- function(age) {
  a <- floor(age)
  if (a <= 38) 7 else if (a <= 52) 4 else if (a <= 62) 3 else 0
}

# Table 4 lists 65 kg in both "<=65" and "65-89". The authors' calculator labels
# the bands "<65", "65-89" and ">=90", so 65 kg scores +2; weights between 89
# and 90 stay in the middle band.
.sv_weight_points <- function(weight) {
  if (weight < 65) 1 else if (weight < 90) 2 else 0
}

# "<=10", "11-29", ">=30" h: fractional hours above 10 and below 30 score -2.
.sv_intubation_points <- function(hours) {
  if (hours <= 10) 0 else if (hours < 30) -2 else -4
}

#' SAVE score (survival after veno-arterial ECMO)
#'
#' Integer score for hospital survival in adults receiving veno-arterial ECMO
#' for refractory cardiogenic shock (Schmidt et al., Eur Heart J 2015,
#' Table 4), with the risk class and the hospital survival observed in that
#' class in the derivation cohort (3,846 patients in the ELSO registry,
#' 2003-2013). The survival is an observed class rate, not an individual
#' probability.
#'
#' Physiological values are the worst within 6 hours before cannulation.
#'
#' @param age Age, years (18 or over).
#' @param weight Weight, kg.
#' @param myocarditis,vt_vf,heart_lung_transplant,congenital_heart_disease
#'   Diagnoses leading to the cardiogenic shock (true/false; more than one can
#'   be true). Refractory ventricular tachycardia or fibrillation is `vt_vf`;
#'   post heart or lung transplantation is `heart_lung_transplant`. All false
#'   means another diagnosis (0 points).
#' @param liver_failure Acute pre-ECMO liver failure: bilirubin at least
#'   33 micromol/L or ALT or AST above 70 IU/L.
#' @param cns_dysfunction Acute pre-ECMO central nervous system dysfunction:
#'   neurotrauma, stroke, encephalopathy, cerebral embolism, seizure or
#'   epileptic syndromes.
#' @param acute_renal_failure Acute renal insufficiency (e.g. creatinine above
#'   1.5 mg/dL), with or without renal replacement therapy.
#' @param chronic_renal_failure Kidney damage or GFR below 60 mL/min/1.73 m2
#'   for 3 months or more.
#' @param intubation_hours Hours of intubation before ECMO (0 if none).
#' @param pip Peak inspiratory pressure, cmH2O.
#' @param cardiac_arrest Cardiac arrest before ECMO (true/false).
#' @param diastolic_bp Diastolic blood pressure, mmHg.
#' @param pulse_pressure Pulse pressure, mmHg.
#' @param hco3 Serum bicarbonate, mmol/L.
#' @return A list with `score` (-35 to 17), `points`, `risk_class` and the
#'   class's observed hospital survival.
#' @export
save_score <- function(age, weight, myocarditis, vt_vf, heart_lung_transplant,
                       congenital_heart_disease, liver_failure, cns_dysfunction,
                       acute_renal_failure, chronic_renal_failure, intubation_hours, pip,
                       cardiac_arrest, diastolic_bp, pulse_pressure, hco3) {
  age <- .sv_number(age, "age", 18, 110,
                    " The SAVE score was developed in adults (18 or over).")
  weight <- .sv_number(weight, "weight", 20, 400, " Give weight in kg.")
  myocarditis <- .sv_flag(myocarditis, "myocarditis")
  vt_vf <- .sv_flag(vt_vf, "vt_vf")
  heart_lung_transplant <- .sv_flag(heart_lung_transplant, "heart_lung_transplant")
  congenital_heart_disease <- .sv_flag(congenital_heart_disease, "congenital_heart_disease")
  liver_failure <- .sv_flag(liver_failure, "liver_failure")
  cns_dysfunction <- .sv_flag(cns_dysfunction, "cns_dysfunction")
  acute_renal_failure <- .sv_flag(acute_renal_failure, "acute_renal_failure")
  chronic_renal_failure <- .sv_flag(chronic_renal_failure, "chronic_renal_failure")
  intubation_hours <- .sv_number(intubation_hours, "intubation_hours", 0, 8760,
                                 " Give hours (2 days = 48); use 0 if not intubated before ECMO.")
  pip <- .sv_number(pip, "pip", 1, 100, " Give peak inspiratory pressure in cmH2O.")
  cardiac_arrest <- .sv_flag(cardiac_arrest, "cardiac_arrest")
  diastolic_bp <- .sv_number(diastolic_bp, "diastolic_bp", 0, 250, " Give mmHg.")
  pulse_pressure <- .sv_number(pulse_pressure, "pulse_pressure", 0, 250, " Give mmHg.")
  hco3 <- .sv_number(hco3, "hco3", 1, 60, " Give serum bicarbonate in mmol/L.")

  pts <- c(myocarditis = if (myocarditis) 3 else 0,
           vt_vf = if (vt_vf) 2 else 0,
           heart_lung_transplant = if (heart_lung_transplant) 3 else 0,
           congenital_heart_disease = if (congenital_heart_disease) -3 else 0,
           age = .sv_age_points(age),
           weight = .sv_weight_points(weight),
           liver_failure = if (liver_failure) -3 else 0,
           cns_dysfunction = if (cns_dysfunction) -3 else 0,
           acute_renal_failure = if (acute_renal_failure) -3 else 0,
           chronic_renal_failure = if (chronic_renal_failure) -6 else 0,
           intubation = .sv_intubation_points(intubation_hours),
           pip = if (pip <= 20) 3 else 0,
           cardiac_arrest = if (cardiac_arrest) -2 else 0,
           diastolic_bp = if (diastolic_bp >= 40) 3 else 0,
           pulse_pressure = if (pulse_pressure <= 20) -2 else 0,
           hco3 = if (hco3 <= 15) -3 else 0,
           constant = -6)
  score <- sum(pts)
  cls <- if (score > 5) "I" else if (score >= 1) "II" else if (score >= -4) "III" else
    if (score >= -9) "IV" else "V"
  k <- .sv_classes[[cls]]
  list(
    score = score,
    points = as.list(pts),
    risk_class = cls,
    risk_class_scores = k$scores,
    observed_hospital_survival_percent = k$survival,
    risk_class_n_derivation = k$n,
    survival_label = paste("Hospital survival observed in this risk class in the derivation",
                           "cohort (ELSO registry 2003-2013, Schmidt et al. 2015, Table 4):",
                           "a class rate, not an individual probability."))
}
