library(testthat)
library(photosynthesis)
context("Fitting pressure volume curves")

df <- data.frame(
  psi = c(
    -0.14, -0.8, -1.2, -1.75, -2.15,
    -2.5, -3, -4
  ),
  mass = c(
    3.47, 3.43, 3.39, 3.33, 3.22,
    3.15, 3.07, 2.98
  ),
  leaf_mass = c(rep(0.56, 8)),
  bag_mass = c(rep(1.53, 8)),
  leaf_area = c(rep(95, 8))
)

model <- fit_PV_curve(df)

test_that("Outputs", {
  expect_is(object = model[[1]], class = "data.frame")
  expect_is(object = model[2], class = "list")
  expect_is(object = model[3], class = "list")
  expect_length(object = model, 3)
})

test_that("Obs_cut indexes cutoff row from start rather than offset from end", {
  # Sample L3 in PV_curve.csv has 8 rows and best linear osmotic fit at i = 3
  # (rows 5:8), so TLP must be row 5 (-2.15 MPa), not row 3 (-1.09 MPa).
  pv_data <- read.csv(system.file("extdata", "PV_curve.csv",
    package = "photosynthesis"
  ))
  l3_fit <- fit_PV_curve(pv_data[pv_data$ID == "L3", ])
  expect_equal(l3_fit[[1]]$psi_TLP, -2.15)
  expect_lt(l3_fit[[1]]$psi_TLP, l3_fit[[1]]$PI_o)

  # 15-observation PV curve with TLP at row 9 (best fit rows 9:15, i = 6)
  df15 <- data.frame(
    psi = c(
      -0.150, -0.310, -0.450, -0.600, -0.900, -1.200, -1.550, -1.900,
      -2.262, -2.506, -2.770, -3.145, -3.559, -4.149, -5.051
    ),
    mass = seq(2.45, 1.75, by = -0.05),
    leaf_mass = rep(0.5, 15),
    bag_mass = rep(1.0, 15),
    leaf_area = rep(50, 15)
  )
  fit15 <- fit_PV_curve(df15)
  expect_equal(fit15[[1]]$psi_TLP, df15$psi[9])
  expect_lt(fit15[[1]]$psi_TLP, fit15[[1]]$PI_o)

  swc_g <- fit15[[1]]$SWC * df15$leaf_mass[1]
  rwc <- (df15$mass - df15$leaf_mass[1] - df15$bag_mass[1]) / swc_g
  expect_equal(fit15[[1]]$RWC_TLP, rwc[9] * 100)
  expect_equal(
    fit15[[1]]$C_FT,
    coef(lm(rwc[1:9] ~ df15$psi[1:9]))[[2]]
  )
  expect_equal(
    fit15[[1]]$C_TLP,
    coef(lm(rwc[9:15] ~ df15$psi[9:15]))[[2]]
  )
})
