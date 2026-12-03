test_that("treatment_parameters gives no treatment by default", {
  pars <- treatment_parameters()
  expect_equal(pars, list(p_treat_S = 0, p_treat_F = 0, theta_T = 0.75,
                          delta_T = 2))
  expect_equal(model_parameters(example_gas_parameters())[names(pars)], pars)
})

test_that("treatment that fails has no effect", {
  pars <- treatment_parameters(p_treat_pharyngitis = 0.8,
                               p_treat_scarlet_fever = 0.5,
                               p_fail_pharyngitis = 0.25,
                               p_fail_scarlet_fever = 0.1)
  expect_equal(pars$p_treat_S, 0.6)
  expect_equal(pars$p_treat_F, 0.45)
  expect_error(treatment_parameters(p_treat_pharyngitis = 2),
               "'p_treat_pharyngitis' must be between 0 and 1")
  expect_error(treatment_parameters(delta_T = 0),
               "'delta_T' must be greater than 0")
})

test_that("nobody is treated by default", {
  y <- model_simulate(example_parameters(), c(7, 14), n_particles = 5,
                      seed = 1L)
  expect_true(all(y["T", , ] == 0))
  expect_true(all(y["treated_inc", , ] == 0))
  expect_true(all(y["prev_T", , ] == 0))
})

test_that("treated cases enter T in place of S and F", {
  gas_pars <- c(example_gas_parameters(),
                treatment_parameters(p_treat_pharyngitis = 1,
                                     p_treat_scarlet_fever = 1,
                                     theta_T = 0.5, delta_T = 2))
  pars <- model_parameters(gas_pars)
  y <- model_simulate(pars, c(7, 14), n_particles = 5, seed = 1L)
  expect_true(all(y[c("S1", "S2", "F1", "F2"), , ] == 0))
  expect_true(all(y["T", , ] > 0))
  expect_true(all(y["P", , ] > 0))
  ## cases are counted whether or not they are treated
  expect_equal(y["treated_inc", , ],
               y["gas_pharyngitis_inc", , ] + y["scarlet_fever_inc", , ])
  expect_equivalent(colSums(y[model_compartments(), , ]), y["N", , ])
  expect_true(all(y >= 0))
})

test_that("only a share of cases are treated", {
  gas_pars <- c(example_gas_parameters(),
                treatment_parameters(p_treat_pharyngitis = 0.5,
                                     p_treat_scarlet_fever = 0.5))
  pars <- model_parameters(gas_pars)
  y <- model_simulate(pars, c(7, 14), n_particles = 5, seed = 1L)
  expect_true(all(y[c("S1", "F1", "T"), , ] > 0))
  expect_true(all(y["treated_inc", , ] <
                    y["gas_pharyngitis_inc", , ] + y["scarlet_fever_inc", , ]))
  expect_equivalent(colSums(y[model_compartments(), , ]), y["N", , ])
})

test_that("treatment that ends infectiousness reduces transmission", {
  times <- seq(0, 140, by = 7)
  pars <- example_parameters()
  y0 <- model_simulate(pars, times, deterministic = TRUE)
  gas_pars <- c(example_gas_parameters(),
                treatment_parameters(p_treat_pharyngitis = 1,
                                     p_treat_scarlet_fever = 1,
                                     theta_T = 0, delta_T = 1))
  y1 <- model_simulate(model_parameters(gas_pars), times,
                       deterministic = TRUE)
  expect_lt(sum(y1["infections_inc", 1, ]), sum(y0["infections_inc", 1, ]))
  ## treatment with no effect on infectiousness or its duration (that of
  ## pharyngitis, where all infections are pharyngitis) changes nothing
  pars$p_scarlet_fever[] <- 0
  pars$k_S <- 1
  pars$S0 <- array(0, c(1, 1, 1))
  y2 <- model_simulate(pars, times, deterministic = TRUE)
  pars$p_treat_S <- 1
  pars$theta_T <- 1
  pars$delta_T <- pars$delta_S
  y3 <- model_simulate(pars, times, deterministic = TRUE)
  expect_equal(y3["infections_inc", 1, ], y2["infections_inc", 1, ])
  expect_equal(y3["T", 1, ], y2["S", 1, ])
})

test_that("treatment shortens the episode in initial_exposure", {
  pars <- example_parameters()
  pars$n_class <- 3
  pars$rel_susceptibility <- c(1, 0.5, 0.25)
  pars$p_symptoms <- matrix(pars$p_S, 1, 3)
  pars$p_scarlet_fever <- matrix(pars$p_F, 1, 3)
  p0 <- initial_exposure(pars)
  pars$p_treat_S <- 1
  pars$p_treat_F <- 1
  pars$delta_T <- pars$delta_S
  pars$theta_T <- 1
  ## (treating pharyngitis has no effect, but treated scarlet fever spends
  ## delta_S days in T in place of delta_F in F, so the episode shortens)
  p1 <- initial_exposure(pars)
  expect_equal(rowSums(p1), 1)
  expect_false(isTRUE(all.equal(p0, p1)))
})
