
#' CCP.DrawSampleDS
#'
#' Draws a sample (subset) from Source Data Set
#'
#' Server-side ASSIGN method
#'
#' @param SourceDataSetName.S \code{string} - Name of Source Data Set object (list) on server - Default: 'CCP.SourceDataSet'
#' @param SampleSize.S \code{integer} - Number of patients in sample
#'
#' @return A \code{list} containing a subset of Source Data Set
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CCP.DrawSampleDS <- function(SourceDataSetName.S = "CCP.SourceDataSet",
                             SampleSize.S = 100)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # SourceDataSetName.S <- "CCP.SourceDataSet"
  # SampleSize.S <- 2000

  # --- Argument Validation ---
  assert_that(is.string(SourceDataSetName.S),
              is.count(SampleSize.S))

#-------------------------------------------------------------------------------

  # Get local object: Parse expression and evaluate
  SourceDataSet <- eval(parse(text = SourceDataSetName.S), envir = parent.frame())

#-------------------------------------------------------------------------------
# Sample PatientIDs and subset SDS tables accordingly
#-------------------------------------------------------------------------------

  AllPatientIDs <- SourceDataSet$Patient$PatientID
  AvailableNumberPatients <- length(unique(AllPatientIDs))

  # Reduce SampleSize.S if necessary
  if (SampleSize.S > AvailableNumberPatients) { SampleSize.S <- AvailableNumberPatients }

  # Get a random sample of PatientIDs
  SampleIDs <- sample(AllPatientIDs,
                      size = SampleSize.S)

  # Subset SDS tables with sampled PatientIDs
  SourceDataSetSample <- SourceDataSet %>%
                          imap(function(Table, tablename)
                               {
                                  if (length(Table) > 0 && nrow(Table) > 0)
                                  {
                                      return(filter(Table, Table$PatientID %in% SampleIDs))

                                      # OLD (before preparational recoding of feature names)
                                      # if (tablename == "Patient") { return(filter(Table, Table$'_id' %in% SampleIDs)) }
                                      # else if (tablename %in% c("GeneralCondition", "OtherClassification", "TherapyRecommendation")) { return(filter(Table, Table$PatientID %in% SampleIDs)) }
                                      # else { return(filter(Table, Table$'patient-id' %in% SampleIDs)) }
                                  }
                                  else { return(NULL) }
                               })

#-------------------------------------------------------------------------------
  return(SourceDataSetSample)
}
