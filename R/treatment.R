## Treatment of GAS pharyngitis and scarlet fever with antibiotics

##' @title Treatment parameters
##' @description Describe the prescribing policy and the response to
##'   treatment, as the parameters that the [model] takes. A proportion of
##'   the new cases of GAS pharyngitis, and of scarlet fever, are treated
##'   with antibiotics. Treated people enter the treated compartment (`T`) in
##'   place of `S` or `F`, where they are infectious (relative to untreated
##'   symptomatic infection) for a time that is usually shorter than without
##'   treatment.
##'
##'   Treatment that fails is taken to have no effect, so that only the cases
##'   that are treated successfully enter `T`: the proportion of cases that
##'   do is the probability of treatment multiplied by the probability that
##'   it succeeds.
##'
##'   With the defaults nobody is treated. The default effect of treatment,
##'   used when some are, is based on the time for which people remain
##'   culture positive once treated: 83% of children with GAS pharyngitis
##'   were culture negative within 24 hours of starting antibiotics (Snellman
##'   et al. 1993, Pediatrics 91:1166), which is the basis of the advice to
##'   stay away from school or work for 24 hours after starting treatment.
##'   Allowing about a day from the start of symptoms to treatment, a treated
##'   person is in `T` for two days (`delta_T`): fully infectious for the
##'   first, and with infectiousness falling to near zero over the second, so
##'   about three quarters as infectious as without treatment on average
##'   (`theta_T`). Without treatment pharyngitis lasts 4.3 days, and scarlet
##'   fever 6.
##' @param p_treat_pharyngitis The probability that a case of GAS pharyngitis
##'   is treated
##' @param p_treat_scarlet_fever The probability that a case of scarlet fever
##'   is treated
##' @param p_fail_pharyngitis The probability that treatment of GAS
##'   pharyngitis fails
##' @param p_fail_scarlet_fever The probability that treatment of scarlet
##'   fever fails
##' @param theta_T The infectiousness of a treated person, relative to that
##'   of an untreated person with symptoms (1 is no reduction), while in the
##'   treated compartment
##' @param delta_T The mean time (in days) for which a treated person is in
##'   the treated compartment, from the start of their symptoms (of
##'   pharyngitis, or of the rash of scarlet fever)
##' @return A list of the treatment parameters used by [model_parameters()]:
##'   `p_treat_S`, `p_treat_F`, `theta_T` and `delta_T`
##' @export
##' @examples
##' treatment_parameters(p_treat_pharyngitis = 0.5,
##'                      p_treat_scarlet_fever = 0.9)
treatment_parameters <- function(p_treat_pharyngitis = 0,
                                 p_treat_scarlet_fever = 0,
                                 p_fail_pharyngitis = 0,
                                 p_fail_scarlet_fever = 0,
                                 theta_T = 0.75, delta_T = 2) {
  assert_unit_interval(p_treat_pharyngitis, 1)
  assert_unit_interval(p_treat_scarlet_fever, 1)
  assert_unit_interval(p_fail_pharyngitis, 1)
  assert_unit_interval(p_fail_scarlet_fever, 1)
  assert_nonnegative(theta_T, 1)
  assert_positive(delta_T, 1)
  list(p_treat_S = p_treat_pharyngitis * (1 - p_fail_pharyngitis),
       p_treat_F = p_treat_scarlet_fever * (1 - p_fail_scarlet_fever),
       theta_T = theta_T,
       delta_T = delta_T)
}
