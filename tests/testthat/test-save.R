cases <- jsonlite::fromJSON(test_path("save_reference_cases.json"), simplifyVector = FALSE)

test_that("484 independent reference cases (boundaries, all flag combinations, random)", {
  expect_length(cases, 484)
  for (r in cases) {
    o <- do.call(save_score, r$input)
    info <- paste(r$id, jsonlite::toJSON(r$input, auto_unbox = TRUE))
    expect_identical(o$score, as.numeric(r$score), info = info)
    expect_identical(o$risk_class, r$risk_class, info = info)
    expect_identical(o$observed_hospital_survival_percent, as.numeric(r$survival_percent),
                     info = info)
  }
})

base <- list(age = 45, weight = 80, myocarditis = FALSE, vt_vf = FALSE,
             heart_lung_transplant = FALSE, congenital_heart_disease = FALSE,
             liver_failure = FALSE, cns_dysfunction = FALSE, acute_renal_failure = FALSE,
             chronic_renal_failure = FALSE, intubation_hours = 5, pip = 25, cardiac_arrest = FALSE,
             diastolic_bp = 30, pulse_pressure = 30, hco3 = 20)
run <- function(...) do.call(save_score, utils::modifyList(base, list(...)))$score
# base: age 39-52 +4, weight 65-89 +2, constant -6 -> 0

test_that("Table 4 points", {
  expect_identical(run(), 0)
  expect_identical(run(myocarditis = TRUE), 3)
  expect_identical(run(vt_vf = TRUE), 2)
  expect_identical(run(heart_lung_transplant = TRUE), 3)
  expect_identical(run(congenital_heart_disease = TRUE), -3)
  expect_identical(run(myocarditis = TRUE, vt_vf = TRUE, heart_lung_transplant = TRUE), 8)
  expect_identical(run(liver_failure = TRUE), -3)
  expect_identical(run(cns_dysfunction = TRUE), -3)
  expect_identical(run(acute_renal_failure = TRUE), -3)
  expect_identical(run(chronic_renal_failure = TRUE), -6)
  expect_identical(run(cardiac_arrest = TRUE), -2)
  expect_identical(run(pip = 20), 3)
  expect_identical(run(diastolic_bp = 40), 3)
  expect_identical(run(pulse_pressure = 20), -2)
  expect_identical(run(hco3 = 15), -3)
})

test_that("band boundaries", {
  expect_identical(run(age = 18) - run(), 3)       # 18-38: +7
  expect_identical(run(age = 38.9) - run(), 3)     # completed years
  expect_identical(run(age = 39) - run(), 0)       # 39-52: +4
  expect_identical(run(age = 52.9) - run(), 0)
  expect_identical(run(age = 53) - run(), -1)      # 53-62: +3
  expect_identical(run(age = 62.9) - run(), -1)
  expect_identical(run(age = 63) - run(), -4)      # >=63: 0
  expect_identical(run(weight = 64.9) - run(), -1) # <65: +1
  expect_identical(run(weight = 65) - run(), 0)    # 65-89: +2 (authors' calculator)
  expect_identical(run(weight = 89.9) - run(), 0)
  expect_identical(run(weight = 90) - run(), -2)   # >=90: 0
  expect_identical(run(intubation_hours = 10), 0)
  expect_identical(run(intubation_hours = 10.5), -2)
  expect_identical(run(intubation_hours = 29.9), -2)
  expect_identical(run(intubation_hours = 30), -4)
  expect_identical(run(pip = 20.1), 0)
  expect_identical(run(diastolic_bp = 39.9), 0)
  expect_identical(run(pulse_pressure = 20.1), 0)
  expect_identical(run(hco3 = 15.1), 0)
})

test_that("range -35 to 17 and risk classes", {
  hi <- run(age = 25, weight = 70, myocarditis = TRUE, vt_vf = TRUE, heart_lung_transplant = TRUE,
            pip = 18, diastolic_bp = 55)
  lo <- run(age = 70, weight = 95, congenital_heart_disease = TRUE, liver_failure = TRUE,
            cns_dysfunction = TRUE, acute_renal_failure = TRUE, chronic_renal_failure = TRUE,
            intubation_hours = 48, cardiac_arrest = TRUE, pulse_pressure = 15, hco3 = 12)
  expect_identical(c(hi, lo), c(17, -35))
  cls <- function(...) do.call(save_score, utils::modifyList(base, list(...)))$risk_class
  expect_identical(cls(myocarditis = TRUE, vt_vf = TRUE), "II")            # 5: Table 4 ">5" for I
  expect_identical(cls(myocarditis = TRUE, heart_lung_transplant = TRUE), "I")  # 6
  expect_identical(cls(), "III")                                            # 0
  expect_identical(cls(weight = 90, myocarditis = TRUE), "II")              # 1
  expect_identical(cls(liver_failure = TRUE, weight = 64), "III")           # -4
  expect_identical(cls(liver_failure = TRUE, weight = 90), "IV")            # -5
  expect_identical(cls(chronic_renal_failure = TRUE, liver_failure = TRUE), "IV")  # -9
  expect_identical(cls(chronic_renal_failure = TRUE, liver_failure = TRUE, weight = 64), "V")
})

test_that("examples carry the published class survival", {
  ex <- lapply(get_sample_input(), function(x) model_run(model_input = x))
  expect_identical(vapply(ex, function(o) o$score, numeric(1)), c(12, -3, -14))
  expect_identical(vapply(ex, function(o) o$risk_class, ""), c("I", "III", "V"))
  expect_identical(vapply(ex, function(o) o$observed_hospital_survival_percent, numeric(1)),
                   c(75, 42, 18))
  expect_identical(vapply(ex, function(o) o$risk_class_n_derivation, numeric(1)),
                   c(151, 1626, 260))
})

test_that("aliases and calling styles", {
  ref <- model_run(model_input = get_default_input())$score
  d <- get_default_input()
  expect_identical(do.call(model_run, d)$score, ref)
  expect_identical(model_run(d)$score, ref)
  alt <- d
  names(alt)[names(alt) == "weight"] <- "weight_kg"
  names(alt)[names(alt) == "pip"] <- "peak_inspiratory_pressure"
  names(alt)[names(alt) == "hco3"] <- "bicarbonate"
  alt$myocarditis <- "yes"
  alt$age <- "32"
  alt$extra_field <- 1
  expect_identical(model_run(model_input = alt)$score, ref)
  g <- jsonlite::fromJSON(do.call(gateway, list(model_input = d)))
  expect_equal(g$score, ref)
  for (s in get_sample_input()) expect_silent(do.call(model_run, s))
})

test_that("bad inputs are rejected", {
  expect_error(do.call(save_score, utils::modifyList(base, list(age = 16))), "adults")
  expect_error(do.call(save_score, utils::modifyList(base, list(weight = 900))), "kg")
  expect_error(do.call(save_score, utils::modifyList(base, list(intubation_hours = -1))), "hours")
  expect_error(do.call(save_score, utils::modifyList(base, list(myocarditis = "maybe"))),
               "true or false")
  expect_error(do.call(save_score, utils::modifyList(base, list(cardiac_arrest = NA))),
               "true or false")
  expect_error(do.call(save_score, utils::modifyList(base, list(hco3 = "abc"))), "must be a number")
  expect_error(model_run(model_input = list(age = 40, weight = 80)), "Missing input")
})
