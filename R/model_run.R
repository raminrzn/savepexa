.sv_vars <- c("age", "weight", "myocarditis", "vt_vf", "heart_lung_transplant",
              "congenital_heart_disease", "liver_failure", "cns_dysfunction",
              "acute_renal_failure", "chronic_renal_failure", "intubation_hours", "pip",
              "cardiac_arrest", "diastolic_bp", "pulse_pressure", "hco3")
.sv_alias <- c(age_years = "age", weight_kg = "weight",
               refractory_vt_vf = "vt_vf", vtvf = "vt_vf", vt_or_vf = "vt_vf",
               transplant = "heart_lung_transplant", post_transplant = "heart_lung_transplant",
               post_heart_or_lung_transplantation = "heart_lung_transplant",
               congenital = "congenital_heart_disease", chd = "congenital_heart_disease",
               liver = "liver_failure", cns = "cns_dysfunction",
               acute_renal = "acute_renal_failure", renal_failure = "acute_renal_failure",
               chronic_renal = "chronic_renal_failure", ckd = "chronic_renal_failure",
               intubation_duration_hours = "intubation_hours",
               ventilation_hours = "intubation_hours",
               peak_inspiratory_pressure = "pip", arrest = "cardiac_arrest",
               pre_ecmo_cardiac_arrest = "cardiac_arrest", dbp = "diastolic_bp",
               pp = "pulse_pressure", bicarbonate = "hco3")

#' SAVE score (ModelsCloud entry point)
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [save_score()].
#' @return See [save_score()]; inputs echoed under `input`.
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .sv_normalize(model_input, dots, .sv_vars, .sv_alias)
  if (is.null(args)) stop("No input supplied.", call. = FALSE)
  missing <- setdiff(.sv_vars, names(args))
  if (length(missing))
    stop("Missing input(s): ", paste(missing, collapse = ", "),
         ". All 16 inputs are required: the paper gives no rule for missing values.",
         call. = FALSE)
  res <- do.call(save_score, args[.sv_vars])
  c(list(model = "SAVE score (Schmidt et al., European Heart Journal 2015)",
         outcome = "Survival to hospital discharge",
         population = paste("Adults receiving veno-arterial ECMO for refractory cardiogenic",
                            "shock; ECMO started during CPR was excluded"),
         output_type = paste("Integer score (-35 to 17) and risk class; the class's observed",
                             "hospital survival, not an individual probability")),
    res,
    list(notes = list(
      "Blood pressures and HCO3 are the worst values within 6 hours before cannulation.",
      paste("Weight bands follow the authors' calculator (<65, 65-89, >=90 kg); Table 4 lists",
            "65 kg in two bands."),
      paste("Validated against the published table only: no reference calculator results or",
            "worked cases were available.")),
      input = args[.sv_vars]))
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(
    get_default_input(),
    list(age = 58, weight = 82, myocarditis = FALSE, vt_vf = FALSE, heart_lung_transplant = FALSE,
         congenital_heart_disease = FALSE, liver_failure = FALSE, cns_dysfunction = FALSE,
         acute_renal_failure = TRUE, chronic_renal_failure = FALSE, intubation_hours = 18,
         pip = 26, cardiac_arrest = FALSE, diastolic_bp = 44, pulse_pressure = 22, hco3 = 17),
    list(age = 67, weight = 96, myocarditis = FALSE, vt_vf = FALSE, heart_lung_transplant = FALSE,
         congenital_heart_disease = FALSE, liver_failure = FALSE, cns_dysfunction = FALSE,
         acute_renal_failure = TRUE, chronic_renal_failure = FALSE, intubation_hours = 40,
         pip = 30, cardiac_arrest = TRUE, diastolic_bp = 42, pulse_pressure = 18, hco3 = 19))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input (a synthetic patient with fulminant myocarditis)
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(age = 32, weight = 68, myocarditis = TRUE, vt_vf = FALSE, heart_lung_transplant = FALSE,
       congenital_heart_disease = FALSE, liver_failure = FALSE, cns_dysfunction = FALSE,
       acute_renal_failure = FALSE, chronic_renal_failure = FALSE, intubation_hours = 6,
       pip = 18, cardiac_arrest = FALSE, diastolic_bp = 48, pulse_pressure = 25, hco3 = 21)
}
