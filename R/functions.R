#' Sample Size Calculation for Closed Cohort Studies
#' 
#' Calculates the required sample size for multivariable analysis of associated
#' factors in closed cohort studies. Uses the events per variable (EPV) method
#' appropriate for Poisson regression with robust variance estimating risk 
#' ratios (RR).
#' 
#' @param k Number of independent variables to include in the multivariable model
#' @param incidence Expected cumulative incidence of the outcome (proportion between 0 and 1)
#' @param EPV Events per variable (recommended 20-50)
#' @param scenarios Logical. If TRUE, calculates sample sizes for multiple 
#'   EPV values (10, 20, 30, 40, 50)
#' @param language Language for messages: 'en' (English) or 'es' (Spanish). Default is 'en'
#' @return List or data.frame with results
#' @export
#' @examples
#' # Cohort to study myocardial infarction incidence (5%)
#' SampleClosedCohort(k = 10, incidence = 0.05, EPV = 20)
#' 
#' # Spanish version
#' SampleClosedCohort(k = 10, incidence = 0.05, EPV = 20, language = 'es')
#' 
#' # View multiple scenarios
#' SampleClosedCohort(k = 10, incidence = 0.05, scenarios = TRUE)
SampleClosedCohort <- function(k, incidence, EPV = 20, scenarios = FALSE, language = 'en') {
  
  if (!language %in% c('en', 'es')) {
    stop('language must be "en" or "es"')
  }
  
  if (missing(k)) {
    stop(ifelse(language == 'es',
                'Debe especificar k (numero de variables)',
                'You must specify k (number of variables)'))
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
                'EPV debe ser positivo',
                'EPV must be positive'))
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
      cat('\nESCENARIOS DE TAMAÑO MUESTRAL - COHORTE CERRADA\n')
      cat('Variables (k):', k, '\n')
      cat('Incidencia esperada:', incidence*100, '%\n\n')
      print(res, row.names = FALSE)
      cat('\nRecomendacion: EPV >= 20\n\n')
    } else {
      names(res) <- c('EPV', 'events_needed', 'n_total')
      cat('\nSAMPLE SIZE SCENARIOS - CLOSED COHORT\n')
      cat('Variables (k):', k, '\n')
      cat('Expected incidence:', incidence*100, '%\n\n')
      print(res, row.names = FALSE)
      cat('\nRecommendation: EPV >= 20\n\n')
    }
    return(invisible(res))
  }
  
  if (EPV < 10) {
    warning(ifelse(language == 'es',
                   'EPV < 10 muy bajo. Se recomienda EPV >= 20',
                   'EPV < 10 very low. EPV >= 20 is recommended'))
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
    language = language
  )
  class(resultados) <- c('SampleClosedCohort', 'list')
  
  if (language == 'es') {
    cat('\n=== TAMAÑO MUESTRAL - COHORTE CERRADA ===\n')
    cat('Modelo: Regresion de Poisson con varianza robusta (RR)\n')
    cat('Variables (k):', k, '\n')
    cat('EPV:', EPV, '\n')
    cat('Incidencia esperada:', incidence*100, '%\n')
    cat('───────────────────────────────────────\n')
    cat('Eventos necesarios:', events_needed, '\n')
    cat('Personas sin evento esperadas:', n_without_event, '\n')
    cat('\n>>> TAMAÑO TOTAL:', n_total, '<<<\n\n')
    
    if (EPV < 20) {
      cat('⚠️  ADVERTENCIA: EPV < 20 puede comprometer validez\n\n')
    } else if (EPV >= 50) {
      cat('✓ Excelente: EPV >= 50 proporciona estimaciones muy robustas\n\n')
    }
    
    if (incidence < 0.05) {
      cat('ℹ️  Nota: Incidencia baja (<5%). Considere diseño caso-control\n')
      cat('   para mayor eficiencia en tiempo y costo\n\n')
    } else if (incidence > 0.20) {
      cat('ℹ️  Nota: Incidencia alta (>20%). El RR y OR seran similares\n\n')
    }
  } else {
    cat('\n=== SAMPLE SIZE - CLOSED COHORT ===\n')
    cat('Model: Poisson regression with robust variance (RR)\n')
    cat('Variables (k):', k, '\n')
    cat('EPV:', EPV, '\n')
    cat('Expected incidence:', incidence*100, '%\n')
    cat('───────────────────────────────────────\n')
    cat('Events needed:', events_needed, '\n')
    cat('People without event expected:', n_without_event, '\n')
    cat('\n>>> TOTAL SIZE:', n_total, '<<<\n\n')
    
    if (EPV < 20) {
      cat('⚠️  WARNING: EPV < 20 may compromise validity\n\n')
    } else if (EPV >= 50) {
      cat('✓ Excellent: EPV >= 50 provides very robust estimates\n\n')
    }
    
    if (incidence < 0.05) {
      cat('ℹ️  Note: Low incidence (<5%). Consider case-control design\n')
      cat('   for greater efficiency in time and cost\n\n')
    } else if (incidence > 0.20) {
      cat('ℹ️  Note: High incidence (>20%). RR and OR will be similar\n\n')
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
    cat('───────────────────────────────────────\n')
    cat('Tasa de perdida esperada:', loss_rate*100, '%\n')
    cat('Tasa de elegibilidad:', eligibility_rate*100, '%\n')
    cat('Capacidad reclutamiento:', subjects_per_month, 'personas/mes\n')
    cat('Tiempo de seguimiento:', follow_up_months, 'meses\n\n')
    
    cat('REQUERIMIENTOS:\n')
    cat('───────────────────────────────────────\n')
    cat('Cohorte final requerida:', n_final, 'participantes\n')
    cat('Cohorte inicial a reclutar:', n_recruit, 'participantes\n')
    cat('  (ajustado por', loss_rate*100, '% perdida)\n')
    cat('Personas a invitar:', n_invite, 'personas\n')
    cat('  (ajustado por', eligibility_rate*100, '% elegibilidad)\n')
    cat('Perdidas esperadas:', n_losses, 'participantes\n\n')
    
    cat('TIEMPO ESTIMADO:\n')
    cat('───────────────────────────────────────\n')
    cat('Reclutamiento:', months_recruitment, 'meses\n')
    cat('Seguimiento:', follow_up_months, 'meses\n')
    cat('\n>>> DURACION TOTAL:', total_months, 'meses (',
        round(total_months/12, 1), 'años) <<<\n')
    cat('───────────────────────────────────────\n\n')
    
    if (total_months > 60) {
      cat('⚠️  ADVERTENCIA: Estudio > 5 años. Considere factibilidad\n\n')
    } else if (total_months > 36) {
      cat('ℹ️  Nota: Estudio > 3 años. Planifique recursos a largo plazo\n\n')
    }
    
    if (loss_rate > 0.20) {
      cat('⚠️  ADVERTENCIA: Tasa de perdida alta (>20%)\n')
      cat('   Implemente estrategias de retencion rigurosas\n\n')
    }
  } else {
    cat('\n=== LOGISTICS - CLOSED COHORT ===\n\n')
    cat('PARAMETERS:\n')
    cat('───────────────────────────────────────\n')
    cat('Expected loss rate:', loss_rate*100, '%\n')
    cat('Eligibility rate:', eligibility_rate*100, '%\n')
    cat('Recruitment capacity:', subjects_per_month, 'people/month\n')
    cat('Follow-up time:', follow_up_months, 'months\n\n')
    
    cat('REQUIREMENTS:\n')
    cat('───────────────────────────────────────\n')
    cat('Final cohort required:', n_final, 'participants\n')
    cat('Initial cohort to recruit:', n_recruit, 'participants\n')
    cat('  (adjusted for', loss_rate*100, '% loss)\n')
    cat('People to invite:', n_invite, 'people\n')
    cat('  (adjusted for', eligibility_rate*100, '% eligibility)\n')
    cat('Expected losses:', n_losses, 'participants\n\n')
    
    cat('ESTIMATED TIME:\n')
    cat('───────────────────────────────────────\n')
    cat('Recruitment:', months_recruitment, 'months\n')
    cat('Follow-up:', follow_up_months, 'months\n')
    cat('\n>>> TOTAL DURATION:', total_months, 'months (',
        round(total_months/12, 1), 'years) <<<\n')
    cat('───────────────────────────────────────\n\n')
    
    if (total_months > 60) {
      cat('⚠️  WARNING: Study > 5 years. Consider feasibility\n\n')
    } else if (total_months > 36) {
      cat('ℹ️  Note: Study > 3 years. Plan for long-term resources\n\n')
    }
    
    if (loss_rate > 0.20) {
      cat('⚠️  WARNING: High loss rate (>20%)\n')
      cat('   Implement rigorous retention strategies\n\n')
    }
  }
  
  return(invisible(resultados))
}

#' Post-Study EPV Verification
#' 
#' Verifies if the observed EPV at study completion is adequate
#' 
#' @param n_final Final sample obtained
#' @param n_events Events observed at the end of follow-up
#' @param k Number of variables in the model
#' @param language Language for messages: 'en' (English) or 'es' (Spanish). Default is 'en'
#' @return List with observed EPV and evaluation
#' @export
VerifyEPV <- function(n_final, n_events, k, language = 'en') {
  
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
                'Especifique k (numero de variables)',
                'Specify k (number of variables)'))
  }
  
  EPV_observed <- n_events / k
  observed_incidence <- n_events / n_final
  
  if (language == 'es') {
    cat('\n=== VERIFICACIÓN EPV POST-ESTUDIO ===\n')
    cat('Cohorte final:', n_final, '\n')
    cat('Eventos observados:', n_events, '\n')
    cat('Variables en modelo:', k, '\n')
    cat('Incidencia observada:', round(observed_incidence*100, 2), '%\n')
    cat('\n>>> EPV OBSERVADO:', round(EPV_observed, 2), '<<<\n\n')
    
    if (EPV_observed < 10) {
      cat('❌ CRÍTICO: EPV < 10. Resultados muy inestables\n')
      cat('   Recomendacion: Reducir numero de variables en el modelo\n')
      cat('   o reportar como limitacion importante del estudio\n\n')
    } else if (EPV_observed < 20) {
      cat('⚠️  ADVERTENCIA: EPV < 20. Interpretacion cautelosa requerida\n')
      cat('   Recomendacion: Realizar analisis de sensibilidad y reportar\n')
      cat('   como limitacion. Considerar penalizacion (ridge/lasso)\n\n')
    } else if (EPV_observed >= 20 && EPV_observed < 30) {
      cat('✓ Aceptable: EPV >= 20\n')
      cat('  El modelo cumple el minimo recomendado\n\n')
    } else if (EPV_observed >= 30) {
      cat('✓✓ Excelente: EPV >= 30\n')
      cat('   El modelo tiene estimaciones robustas y confiables\n\n')
    }
  } else {
    cat('\n=== POST-STUDY EPV VERIFICATION ===\n')
    cat('Final cohort:', n_final, '\n')
    cat('Events observed:', n_events, '\n')
    cat('Variables in model:', k, '\n')
    cat('Observed incidence:', round(observed_incidence*100, 2), '%\n')
    cat('\n>>> OBSERVED EPV:', round(EPV_observed, 2), '<<<\n\n')
    
    if (EPV_observed < 10) {
      cat('❌ CRITICAL: EPV < 10. Very unstable results\n')
      cat('   Recommendation: Reduce number of variables in the model\n')
      cat('   or report as important study limitation\n\n')
    } else if (EPV_observed < 20) {
      cat('⚠️  WARNING: EPV < 20. Cautious interpretation required\n')
      cat('   Recommendation: Perform sensitivity analysis and report\n')
      cat('   as limitation. Consider penalization (ridge/lasso)\n\n')
    } else if (EPV_observed >= 20 && EPV_observed < 30) {
      cat('✓ Acceptable: EPV >= 20\n')
      cat('  Model meets minimum recommended\n\n')
    } else if (EPV_observed >= 30) {
      cat('✓✓ Excellent: EPV >= 30\n')
      cat('   Model has robust and reliable estimates\n\n')
    }
  }
  
  return(invisible(list(
    n_final = n_final,
    events = n_events,
    k = k,
    EPV = EPV_observed,
    incidence = observed_incidence,
    language = language
  )))
}

#' @export
print.SampleClosedCohort <- function(x, ...) {
  if (x$language == 'es') {
    cat('\nTAMAÑO MUESTRAL TOTAL:', x$n_total, '\n')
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

