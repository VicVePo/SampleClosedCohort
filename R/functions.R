#' Sample Size Calculation for Closed Cohort Studies
#' 
#' Plans an expected event-count target for closed cohorts with a binary
#' outcome using an events-per-predictor-parameter heuristic. Modified Poisson
#' regression with robust variance may be used to estimate risk ratios; the
#' calculator does not fit that model or establish a sufficient EPP for it.
#'
#' @param k Number of predictor coefficients, excluding the intercept
#' @param incidence Expected cumulative incidence of the outcome (proportion between 0 and 1)
#' @param EPP Preferred events-per-predictor-parameter target. If omitted,
#'   uses EPV or the default of 20.
#' @param EPV Compatibility name for the same target. If both EPP and EPV
#'   are supplied, they must agree. Default is 20,
#'   an operational planning criterion, not a universal threshold
#' @param scenarios Logical. If TRUE, calculates sample sizes for multiple 
#'   EPP values (10, 20, 30, 40, 50)
#' @param language Language for messages: 'en' (English) or 'es' (Spanish). Default is 'en'
#' @return List or data.frame with results. For single calculations,
#'   n_parameters is k; target_EPP is the selected target. n_variables and
#'   target_EPV are compatibility aliases. Scenario tables contain EPP and EPV.
#' @details
#' EPP means events per predictor parameter. Its denominator is the number
#' of predictor coefficients, excluding the intercept. EPV is retained as a
#' compatibility argument and result field; VerifyEPV() is an alias of
#' VerifyEPP(). A categorical
#' predictor with c levels contributes c-1 coefficients when indicator coded.
#' A single linear or prespecified transformed continuous term contributes one;
#' polynomial, spline basis and interaction terms contribute their respective
#' coefficients. Users specify k from the planned model matrix; the calculator
#' does not construct the matrix. Use the same counting convention in VerifyEPP().
#'
#' EPP=20 is the default planning choice, not a universal adequacy threshold.
#' The output satisfies an expected event-count criterion; no model is fitted
#' and stability, precision, confidence-interval coverage and model assumptions
#' are not assessed. The formulas do not adjust for overdispersion, clustering,
#' collinearity or uncertainty in outcome frequency.
#'
#' The output denotes the required analytical sample. If complete-case analysis
#' is planned, an anticipated exclusion proportion m may be allowed for using
#' ceiling(n/(1-m)), assuming the event proportion among analyzable participants
#' matches the planning input. Account jointly for missingness and other losses
#' without double counting. This inflation does not correct selection bias or
#' quantify the information retained by multiple imputation. VerifyEPP() uses
#' events in the analytical sample and its predictor-parameter count.
#'
#' Specify probabilities on a 0-1 scale, for example 0.75 for 75 percent.
#' Use comparable populations and outcome definitions; cumulative incidence
#' and observed survival event proportions must match the observation horizon.
#' Without reliable estimates, document plausible values and repeat calls across
#' that range. scenarios=TRUE varies EPP, not the outcome frequency.
#'
#' Model-specific assumptions still require separate assessment, including
#' proportional hazards and censoring assumptions for Cox analyses. Recruitment
#' feasibility should be evaluated separately from statistical adequacy.
#' @references
#' van Smeden M, et al. (2016). No rationale for 1 variable per 10 events
#' criterion for binary logistic regression analysis. BMC Medical Research
#' Methodology 16:163. doi:10.1186/s12874-016-0267-3.
#' @export
#' @examples
#' # Cohort to study myocardial infarction incidence (5%)
#' SampleClosedCohort(k = 10, incidence = 0.05, EPP = 20)
#' 
#' # Spanish version
#' SampleClosedCohort(k = 10, incidence = 0.05, EPP = 20, language = 'es')
#' 
#' # View multiple scenarios
#' SampleClosedCohort(k = 10, incidence = 0.05, scenarios = TRUE)
#'
#' # Age, binary sex and four-level education require five coefficients.
#' SampleClosedCohort(k = 5, incidence = 0.08, EPP = 20)
SampleClosedCohort <- function(k, incidence, EPV = 20, scenarios = FALSE, language = 'en', EPP = NULL) {
  
  if (!language %in% c('en', 'es')) {
    stop('language must be "en" or "es"')
  }
  
  if (!is.null(EPP)) {
    if (length(EPP) != 1L || !is.numeric(EPP) || !is.finite(EPP) || EPP <= 0) {
      stop(ifelse(language == 'es',
                  'EPP debe ser un numero finito positivo',
                  'EPP must be a finite positive number'))
    }
    if (!missing(EPV) && !isTRUE(all.equal(EPV, EPP))) {
      stop(ifelse(language == 'es',
                  'EPP y EPV deben coincidir si se especifican ambos',
                  'EPP and EPV must agree when both are supplied'))
    }
    EPV <- EPP
  }

  if (missing(k)) {
    stop(ifelse(language == 'es',
                'Debe especificar k (numero de parametros predictores sin intercepto)',
                'You must specify k (number of predictor parameters excluding the intercept)'))
  }
  if (missing(incidence)) {
    stop(ifelse(language == 'es',
                'Debe especificar incidencia esperada del outcome',
                'You must specify expected outcome incidence'))
  }
  if (k <= 0 || k != round(k)) {
    stop(ifelse(language == 'es',
                'k debe ser entero positivo',
                'k must be a positive integer'))
  }
  if (incidence <= 0 || incidence >= 1) {
    stop(ifelse(language == 'es',
                'Incidencia entre 0 y 1',
                'Incidence between 0 and 1'))
  }
  if (EPV <= 0) {
    stop(ifelse(language == 'es',
                'EPP debe ser positivo',
                'EPP must be positive'))
  }
  
  if (scenarios) {
    valores_EPV <- c(10, 20, 30, 40, 50)
    res <- data.frame(
      EPV = valores_EPV,
      eventos_necesarios = valores_EPV * k,
      n_total = ceiling((valores_EPV * k) / incidence)
    )
    
    if (language == 'es') {
      names(res) <- c('EPV', 'eventos_necesarios', 'n_total')
      cat('\nESCENARIOS DE TAMA\u00d1O MUESTRAL - COHORTE CERRADA\n')
      cat('Parametros predictores (k, sin intercepto):', k, '\n')
      cat('Incidencia esperada:', incidence*100, '%\n\n')
      res$EPP <- res$EPV
      print(res[c('EPP', names(res)[!names(res) %in% c('EPV', 'EPP')])], row.names = FALSE)
      cat('\nCriterio predeterminado: EPP = 20; no garantiza estabilidad\n\n')
    } else {
      names(res) <- c('EPV', 'events_needed', 'n_total')
      cat('\nSAMPLE SIZE SCENARIOS - CLOSED COHORT\n')
      cat('Predictor parameters (k, excluding intercept):', k, '\n')
      cat('Expected incidence:', incidence*100, '%\n\n')
      res$EPP <- res$EPV
      print(res[c('EPP', names(res)[!names(res) %in% c('EPV', 'EPP')])], row.names = FALSE)
      cat('\nDefault planning criterion: EPP = 20; no guarantee of stability\n\n')
    }
    return(invisible(res))
  }
  
  if (EPV < 10) {
    warning(ifelse(language == 'es',
                   'EPP elegido < 10; evaluar precision y supuestos por separado',
                   'Chosen EPP < 10; assess precision and assumptions separately'))
  }
  
  events_needed <- k * EPV
  n_total <- ceiling(events_needed / incidence)
  n_with_event <- events_needed
  n_without_event <- n_total - n_with_event
  
  resultados <- list(
    design = ifelse(language == 'es', 'Cohorte cerrada', 'Closed cohort'),
    model = ifelse(language == 'es',
                   'Regresion de Poisson con varianza robusta',
                   'Poisson regression with robust variance'),
    association_measure = ifelse(language == 'es',
                                 'Riesgo Relativo (RR)',
                                 'Risk Ratio (RR)'),
    n_variables = k,
    target_EPV = EPV,
    expected_incidence = incidence,
    events_needed = events_needed,
    n_with_event = n_with_event,
    n_without_event = n_without_event,
    n_total = n_total,
    language = language,
    n_parameters = k,
    target_EPP = EPV
  )
  class(resultados) <- c('SampleClosedCohort', 'list')
  
  if (language == 'es') {
    cat('\n=== TAMA\u00d1O MUESTRAL - COHORTE CERRADA ===\n')
    cat('Modelo: Regresion de Poisson con varianza robusta (RR)\n')
    cat('Parametros predictores (k, sin intercepto):', k, '\n')
    cat('EPP:', EPV, '\n')
    cat('Incidencia esperada:', incidence*100, '%\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Eventos necesarios:', events_needed, '\n')
    cat('Personas sin evento esperadas:', n_without_event, '\n')
    cat('\n>>> TAMA\u00d1O TOTAL:', n_total, '<<<\n\n')
    
    cat('EPP es un criterio de conteo de eventos; no garantiza precision ni estabilidad del modelo.\n\n')
    
    if (incidence < 0.05) {
      cat('\u2139\ufe0f  Nota: Incidencia baja (<5%). Considere dise\u00f1o caso-control\n')
      cat('   para mayor eficiencia en tiempo y costo\n\n')
    } else if (incidence > 0.20) {
      cat('\u2139\ufe0f  Nota: Incidencia alta (>20%). El RR y OR seran similares\n\n')
    }
  } else {
    cat('\n=== SAMPLE SIZE - CLOSED COHORT ===\n')
    cat('Model: Poisson regression with robust variance (RR)\n')
    cat('Predictor parameters (k, excluding intercept):', k, '\n')
    cat('EPP:', EPV, '\n')
    cat('Expected incidence:', incidence*100, '%\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Events needed:', events_needed, '\n')
    cat('People without event expected:', n_without_event, '\n')
    cat('\n>>> TOTAL SIZE:', n_total, '<<<\n\n')
    
    cat('EPP is an event-count planning criterion; it does not guarantee precision or model stability.\n\n')
    
    if (incidence < 0.05) {
      cat('\u2139\ufe0f  Note: Low incidence (<5%). Consider case-control design\n')
      cat('   for greater efficiency in time and cost\n\n')
    } else if (incidence > 0.20) {
      cat('\u2139\ufe0f  Note: High incidence (>20%). RR and OR will be similar\n\n')
    }
  }
  
  return(invisible(resultados))
}

#' Logistical Planning for Closed Cohort Studies
#' 
#' Calculates logistical requirements to complete follow-up of a closed cohort,
#' considering loss to follow-up rates, eligibility, and recruitment capacity.
#' 
#' @param n_final Required cohort size
#' @param loss_rate Expected proportion of loss to follow-up (0-1)
#' @param eligibility_rate Proportion of eligible people (0-1)
#' @param subjects_per_month People that can be recruited per month
#' @param follow_up_months Follow-up time in months
#' @param language Language for messages: 'en' (English) or 'es' (Spanish). Default is 'en'
#' @return List with logistical requirements
#' @details
#' Enter proportions on a 0-1 scale: 75 percent eligibility is 0.75 and
#' 12 percent refusal or loss is 0.12. Required final counts denote the
#' analytical target. Account jointly for anticipated incomplete-case
#' exclusions and other losses without double counting. These logistical
#' calculations assess resource requirements, not model adequacy.
#' @export
ClosedCohortLogistics <- function(n_final,
                                 loss_rate,
                                 eligibility_rate,
                                 subjects_per_month,
                                 follow_up_months,
                                 language = 'en') {
  
  if (!language %in% c('en', 'es')) {
    stop('language must be "en" or "es"')
  }
  
  if (missing(n_final)) {
    stop(ifelse(language == 'es',
                'Especifique n_final',
                'Specify n_final'))
  }
  if (missing(loss_rate)) {
    stop(ifelse(language == 'es',
                'Especifique loss_rate',
                'Specify loss_rate'))
  }
  if (missing(eligibility_rate)) {
    stop(ifelse(language == 'es',
                'Especifique eligibility_rate',
                'Specify eligibility_rate'))
  }
  if (missing(subjects_per_month)) {
    stop(ifelse(language == 'es',
                'Especifique subjects_per_month',
                'Specify subjects_per_month'))
  }
  if (missing(follow_up_months)) {
    stop(ifelse(language == 'es',
                'Especifique follow_up_months',
                'Specify follow_up_months'))
  }
  
  if (loss_rate < 0 || loss_rate >= 1) {
    stop(ifelse(language == 'es',
                'loss_rate debe estar entre 0 y menor a 1',
                'loss_rate must be between 0 and less than 1'))
  }
  if (eligibility_rate <= 0 || eligibility_rate > 1) {
    stop(ifelse(language == 'es',
                'eligibility_rate debe estar entre 0 y 1',
                'eligibility_rate must be between 0 and 1'))
  }
  
  # Adjust for loss to follow-up
  n_recruit <- ceiling(n_final / (1 - loss_rate))
  
  # Adjust for eligibility
  n_invite <- ceiling(n_recruit / eligibility_rate)
  
  # Recruitment time
  months_recruitment <- ceiling(n_invite / subjects_per_month)
  
  # Total study time
  total_months <- months_recruitment + follow_up_months
  
  # Expected losses
  n_losses <- n_recruit - n_final
  
  resultados <- list(
    final_cohort = n_final,
    initial_cohort = n_recruit,
    people_to_invite = n_invite,
    expected_losses = n_losses,
    recruitment_months = months_recruitment,
    follow_up_months = follow_up_months,
    total_duration_months = total_months,
    parameters = list(
      loss_rate = loss_rate,
      eligibility_rate = eligibility_rate,
      subjects_per_month = subjects_per_month
    ),
    language = language
  )
  class(resultados) <- c('ClosedCohortLogistics', 'list')
  
  if (language == 'es') {
    cat('\n=== LOGISTICA - COHORTE CERRADA ===\n\n')
    cat('PARAMETROS:\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Tasa de perdida esperada:', loss_rate*100, '%\n')
    cat('Tasa de elegibilidad:', eligibility_rate*100, '%\n')
    cat('Capacidad reclutamiento:', subjects_per_month, 'personas/mes\n')
    cat('Tiempo de seguimiento:', follow_up_months, 'meses\n\n')
    
    cat('REQUERIMIENTOS:\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Cohorte final requerida:', n_final, 'participantes\n')
    cat('Cohorte inicial a reclutar:', n_recruit, 'participantes\n')
    cat('  (ajustado por', loss_rate*100, '% perdida)\n')
    cat('Personas a invitar:', n_invite, 'personas\n')
    cat('  (ajustado por', eligibility_rate*100, '% elegibilidad)\n')
    cat('Perdidas esperadas:', n_losses, 'participantes\n\n')
    
    cat('TIEMPO ESTIMADO:\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Reclutamiento:', months_recruitment, 'meses\n')
    cat('Seguimiento:', follow_up_months, 'meses\n')
    cat('\n>>> DURACION TOTAL:', total_months, 'meses (',
        round(total_months/12, 1), 'a\u00f1os) <<<\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n\n')
    
    if (total_months > 60) {
      cat('\u26a0\ufe0f  ADVERTENCIA: Estudio > 5 a\u00f1os. Considere factibilidad\n\n')
    } else if (total_months > 36) {
      cat('\u2139\ufe0f  Nota: Estudio > 3 a\u00f1os. Planifique recursos a largo plazo\n\n')
    }
    
    if (loss_rate > 0.20) {
      cat('\u26a0\ufe0f  ADVERTENCIA: Tasa de perdida alta (>20%)\n')
      cat('   Implemente estrategias de retencion rigurosas\n\n')
    }
  } else {
    cat('\n=== LOGISTICS - CLOSED COHORT ===\n\n')
    cat('PARAMETERS:\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Expected loss rate:', loss_rate*100, '%\n')
    cat('Eligibility rate:', eligibility_rate*100, '%\n')
    cat('Recruitment capacity:', subjects_per_month, 'people/month\n')
    cat('Follow-up time:', follow_up_months, 'months\n\n')
    
    cat('REQUIREMENTS:\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Final cohort required:', n_final, 'participants\n')
    cat('Initial cohort to recruit:', n_recruit, 'participants\n')
    cat('  (adjusted for', loss_rate*100, '% loss)\n')
    cat('People to invite:', n_invite, 'people\n')
    cat('  (adjusted for', eligibility_rate*100, '% eligibility)\n')
    cat('Expected losses:', n_losses, 'participants\n\n')
    
    cat('ESTIMATED TIME:\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n')
    cat('Recruitment:', months_recruitment, 'months\n')
    cat('Follow-up:', follow_up_months, 'months\n')
    cat('\n>>> TOTAL DURATION:', total_months, 'months (',
        round(total_months/12, 1), 'years) <<<\n')
    cat('\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\n\n')
    
    if (total_months > 60) {
      cat('\u26a0\ufe0f  WARNING: Study > 5 years. Consider feasibility\n\n')
    } else if (total_months > 36) {
      cat('\u2139\ufe0f  Note: Study > 3 years. Plan for long-term resources\n\n')
    }
    
    if (loss_rate > 0.20) {
      cat('\u26a0\ufe0f  WARNING: High loss rate (>20%)\n')
      cat('   Implement rigorous retention strategies\n\n')
    }
  }
  
  return(invisible(resultados))
}

#' Post-Study EPP Verification
#' 
#' Reports the observed events per predictor parameter without fitting a model
#' 
#' @param n_final Final sample obtained
#' @param n_events Events observed at the end of follow-up
#' @param k Number of predictor coefficients, excluding the intercept
#' @param language Language for messages: 'en' (English) or 'es' (Spanish). Default is 'en'
#' @return List with observed EPP and analytical counts
#' @details
#' k is the number of predictor coefficients excluding the intercept, using the
#' same convention as the initial sample-size calculation. Count c-1 indicator
#' coefficients for a categorical predictor with c levels and count all
#' polynomial, spline and interaction coefficients included in the model.
#' Use events from the analytical sample after the planned missing-data handling.
#' This function reports the observed event-per-parameter ratio. It does not fit
#' a regression model or assess stability, precision or model assumptions, and
#' it does not certify adequacy from a fixed EPP threshold.
#' @export
VerifyEPP <- function(n_final, n_events, k, language = 'en') {
  
  if (!language %in% c('en', 'es')) {
    stop('language must be "en" or "es"')
  }
  
  if (missing(n_final)) {
    stop(ifelse(language == 'es',
                'Especifique n_final',
                'Specify n_final'))
  }
  if (missing(n_events)) {
    stop(ifelse(language == 'es',
                'Especifique n_events',
                'Specify n_events'))
  }
  if (missing(k)) {
    stop(ifelse(language == 'es',
                'Especifique k (numero de parametros predictores sin intercepto)',
                'Specify k (number of predictor parameters excluding the intercept)'))
  }
  
  if (k <= 0 || k != round(k)) {
    stop(ifelse(language == 'es',
                'k debe ser entero positivo (parametros predictores sin intercepto)',
                'k must be a positive integer (predictor parameters excluding intercept)'))
  }

  EPV_observed <- n_events / k
  observed_incidence <- n_events / n_final
  
  if (language == 'es') {
    cat('\n=== VERIFICACI\u00d3N EPP POST-ESTUDIO ===\n')
    cat('Cohorte final:', n_final, '\n')
    cat('Eventos observados:', n_events, '\n')
    cat('Parametros predictores en modelo (sin intercepto):', k, '\n')
    cat('Incidencia observada:', round(observed_incidence*100, 2), '%\n')
    cat('\n>>> EPP OBSERVADO:', round(EPV_observed, 2), '<<<\n\n')
    
    cat('El EPP observado resume eventos por parametro; no evalua estabilidad, precision ni adecuacion del modelo.\n\n')
  } else {
    cat('\n=== POST-STUDY EPP VERIFICATION ===\n')
    cat('Final cohort:', n_final, '\n')
    cat('Events observed:', n_events, '\n')
    cat('Predictor parameters in model (excluding intercept):', k, '\n')
    cat('Observed incidence:', round(observed_incidence*100, 2), '%\n')
    cat('\n>>> OBSERVED EPP:', round(EPV_observed, 2), '<<<\n\n')
    
    cat('Observed EPP summarizes events per parameter; it does not assess stability, precision or model adequacy.\n\n')
  }
  
  return(invisible(list(
    n_final = n_final,
    events = n_events,
    k = k,
    EPV = EPV_observed,
    incidence = observed_incidence,
    language = language,
    EPP = EPV_observed
  )))
}

#' @export
print.SampleClosedCohort <- function(x, ...) {
  if (x$language == 'es') {
    cat('\nTAMA\u00d1O MUESTRAL TOTAL:', x$n_total, '\n')
    cat('  Con evento:', x$n_with_event, '\n')
    cat('  Sin evento:', x$n_without_event, '\n')
  } else {
    cat('\nTOTAL SAMPLE SIZE:', x$n_total, '\n')
    cat('  With event:', x$n_with_event, '\n')
    cat('  Without event:', x$n_without_event, '\n')
  }
  invisible(x)
}

#' @export
print.ClosedCohortLogistics <- function(x, ...) {
  if (x$language == 'es') {
    cat('\nCohorte inicial:', x$initial_cohort, '\n')
    cat('Cohorte final:', x$final_cohort, '\n')
    cat('Duracion total:', x$total_duration_months, 'meses\n')
  } else {
    cat('\nInitial cohort:', x$initial_cohort, '\n')
    cat('Final cohort:', x$final_cohort, '\n')
    cat('Total duration:', x$total_duration_months, 'months\n')
  }
  invisible(x)
}


#' @rdname VerifyEPP
#' @export
VerifyEPV <- VerifyEPP
