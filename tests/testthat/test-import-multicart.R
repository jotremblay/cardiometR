test_that("new multi-cart dialects load and detect cart-specific exports", {
  dialects <- list_cpet_dialects()
  expect_true(all(c("cosmed", "csv", "cortex", "parvo", "vyntus", "geratherm") %in% dialects$name))

  dir <- withr::local_tempdir()

  # CORTEX MetaSoft CSV export
  cortex_file <- file.path(dir, "cortex_test.csv")
  writeLines(c(
    "MetaSoft Studio Breath-by-Breath Export",
    "t,V'O2,V'CO2,V'E,RER,HF,WR,PetO2,PetCO2",
    "s,mL/min,mL/min,L/min,,bpm,W,mmHg,mmHg",
    "10,450,380,14,0.84,75,50,104,38",
    "20,900,800,25,0.89,95,100,106,39",
    "30,1450,1300,38,0.90,118,150,108,40",
    "40,2100,2000,58,0.95,145,200,111,39"
  ), cortex_file)
  d_cortex <- read_cpet(cortex_file, quiet = TRUE)
  expect_identical(cpet_import_report(d_cortex)@dialect, "cortex")
  expect_true(all(c("time_s", "vo2_ml", "vco2_ml", "ve_l", "rer", "hr_bpm", "power_w") %in% names(d_cortex@breaths)))

  # Parvo Medics TrueOne export
  parvo_file <- file.path(dir, "parvo_test.csv")
  writeLines(c(
    "Parvo Medics TrueOne 2400",
    "TIME,VO2 STPD,VCO2 STPD,VE BTPS,RER,HR,Watts",
    "min,L/min,L/min,L/min,,bpm,W",
    "0.5,0.50,0.42,15,0.84,80,50",
    "1.0,1.10,0.98,28,0.89,105,100",
    "1.5,1.80,1.65,45,0.92,130,150",
    "2.0,2.50,2.45,68,0.98,155,200"
  ), parvo_file)
  d_parvo <- read_cpet(parvo_file, quiet = TRUE)
  expect_identical(cpet_import_report(d_parvo)@dialect, "parvo")
  expect_equal(round(d_parvo@breaths$vo2_ml[1]), 500)
  expect_equal(d_parvo@breaths$time_s, c(30, 60, 90, 120))

  # Vyntus/Oxycon export
  vyntus_file <- file.path(dir, "vyntus_test.csv")
  writeLines(c(
    "Vyaire Vyntus CPX Export",
    "Time,VO2,VCO2,VE,RER,EQO2,EQCO2,Load",
    "s,mL/min,mL/min,L/min,,,,W",
    "10,450,380,14,0.84,31,37,50",
    "20,950,820,26,0.86,27,32,100",
    "30,1550,1400,40,0.90,26,29,150",
    "40,2200,2100,60,0.95,27,29,200"
  ), vyntus_file)
  d_vyntus <- read_cpet(vyntus_file, quiet = TRUE)
  expect_identical(cpet_import_report(d_vyntus)@dialect, "vyntus")

  # Geratherm Ergostik export
  ger_file <- file.path(dir, "geratherm_test.csv")
  writeLines(c(
    "Geratherm Ergostik Blue Cherry",
    "t,VO2,VCO2,VE,RER,HR,Load",
    "s,mL/min,mL/min,L/min,,bpm,W",
    "10,450,380,14,0.84,75,50",
    "20,950,820,26,0.86,95,100",
    "30,1550,1400,40,0.90,118,150",
    "40,2200,2100,60,0.95,145,200"
  ), ger_file)
  d_ger <- read_cpet(ger_file, quiet = TRUE)
  expect_identical(cpet_import_report(d_ger)@dialect, "geratherm")
})

test_that("defensive import heuristics handle misnamed files, clock resets, Excel h:min, events, and env medians", {
  dir <- withr::local_tempdir()

  # 1. Misnamed CSV saved as .xls + phase-restarted clock + inline/post-table events + env medians
  misnamed <- file.path(dir, "misnamed_export.xls")
  writeLines(c(
    "Time,VO2,VCO2,VE,RER,Amb. Temp.,PB,RH Amb,Marker",
    "s,mL/min,mL/min,L/min,,degC,mmHg,%,",
    "0,350,290,11,0.83,22.0,758,48,Rest start",
    "30,360,300,11,0.83,22.2,758,49,",
    "0,900,800,25,0.89,22.1,758,50,Stage 1",
    "30,1500,1380,39,0.92,22.1,758,50,",
    "60,2100,2050,58,0.98,22.0,758,50,",
    "180,Lactate 4.2 mmol/L"
  ), misnamed)

  d <- read_cpet(misnamed, quiet = TRUE)
  expect_true(all(diff(d@breaths$time_s) > 0))
  expect_equal(d@metadata@temperature_c, 22.1)
  expect_equal(d@metadata@pressure_mmhg, 758)
  expect_equal(d@metadata@humidity_pct, 50)
  expect_true(is.data.frame(d@events) && nrow(d@events) == 3L)
  expect_true(all(c("inline", "post_table") %in% d@events$source))
  expect_true(any(grepl("clock reset", cpet_import_report(d)@warnings)))

  # 2. Excel min:sec mis-entered as h:min
  raw_times <- seq(2, by = 2, length.out = 40L) * 60 # 120, 240, ..., 4800 -> no, push > 7200:
  raw_times <- seq(180, by = 180, length.out = 45L) # 3..135 min entered as 3..135 h -> 180..8100 s
  fixed <- cardiometR:::repair_excel_hmin_time(raw_times)
  expect_false(is.null(fixed$warning))
  expect_equal(fixed$time_s, raw_times / 60)
})
