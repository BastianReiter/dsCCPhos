
#' SummarizeEventData
#'
#' Auxiliary function within \code{\link{EnrichDataDS()}}
#'
#' Summarize data stored in \code{EDS$Events} and create meaningful features for \code{EDS$Diagnosis} and \code{EDS$Patient}
#'
#' @param EventData \code{data.frame} that contains entries from \code{EDS$Events}
#' @param ProgressBarObject Optionally pass object of type \code{progress::progress_bar} to display progress
#'
#' @return \code{data.frame} containing summarized information
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
SummarizeEventData <- function(EventData,
                               ProgressBarObject = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # EventData <- EDS$Events %>%
  #                   filter(PatientID == "Pat_10390") %>%
  #                   unnest(cols = c(EventDetails), keep_empty = TRUE)

  # --- Argument Validation ---
  assert_that(is.data.frame(EventData))

#-------------------------------------------------------------------------------

  # Update progress bar object, if assigned in function call
  if (!is.null(ProgressBarObject)) { try(ProgressBarObject$tick()) }

  Output <- EventData %>%
                summarize(PatientAgeAtDiagnosis = first(EventPatientAge[EventSubclass == "InitialDiagnosis"]),      # !!! TEMPORARY? !!! If multiple "InitialDiagnosis" entries occur (Which shouldn't be), select only the first
                          #---------------------------------------------------
                          TimeDiagnosisToDeath = ifelse("Deceased" %in% LastVitalStatus,
                                                         first(EventDaysSinceDiagnosis[LastVitalStatus == "Deceased"], na_rm = TRUE),
                                                         NA_integer_),
                          TimeFollowUp = case_when(!is.na(TimeDiagnosisToDeath) ~ TimeDiagnosisToDeath,
                                                   !all(is.na(EventDaysSinceDiagnosis)) ~ max(EventDaysSinceDiagnosis, na.rm = TRUE),
                                                   .default = NA_integer_),
                          IsDocumentedDeceased = case_when(!is.na(TimeDiagnosisToDeath) ~ TRUE,
                                                           .default = FALSE))
                          #---------------------------------------------------
                          #HadChemotherapy = )

#-------------------------------------------------------------------------------
  return(as.data.frame(Output))
}
