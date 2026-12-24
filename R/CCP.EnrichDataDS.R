
#' CCP.EnrichDataDS
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Transforms Refined Data Set (RDS) into Enriched Data Set (EDS)
#'
#' Server-side ASSIGN method
#'
#' @param RefinedDataSetName.S \code{character} - Name of the Refined Data Set object on server - Default: 'RefinedDataSet'
#' @param Settings.S \code{list} - Settings passed to function
#'                   \itemize{\item DiagnosisAssociation \code{list}
#'                                \itemize{\item Check \code{logical} - Whether or not to classify associated diagnosis entries
#'                                         \item RuleSet \code{data.frame} - Default: \code{dsCCPhos::Set.DiagnosisAssociation}
#'                                         \item Profile \code{character} - Profile name defining rule set to be used for classification of diagnosis associations. Profile name must be stated in \code{DiagnosisAssociation$RuleSet} - Default: 'Default'}
#'                            \item EventFeatures \code{list}
#'                                \itemize{\item RuleSet \code{data.frame} - Default: \code{dsCCPhos::Proc.EventFeatures}
#'                                         \item Profile \code{character} - Profile name defining rule set to be used for event feature engineering. Profile name must be stated in \code{EventFeatures$RuleSet} - Default: 'Default'}}
#'
#' @return A \code{list} containing the following objects:
#'         \itemize{\item EnrichedDataSet \code{list}
#'                      \itemize{\item Events
#'                               \item DiseaseCourse
#'                               \item Therapy
#'                               \item Diagnosis
#'                               \item Patient}
#'                  \item EnrichmentReport \code{list}
#'                  \item Messages \code{list}}
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CCP.EnrichDataDS <- function(RefinedDataSetName.S = "CCP.RefinedDataSet",
                             CutoffValues.DaysDiagnosisToInitialStaging.S = 30,
                             DiagnosisAssociation.Check.S = TRUE,
                             DiagnosisAssociation.RuleSet.S = dsCCPhos::Set.DiagnosisAssociation,
                             DiagnosisAssociation.Profile.S = "Default",
                             EventFeatures.RuleSet.S = dsCCPhos::Proc.EventFeatures,
                             EventFeatures.Profile.S = "Default",
                             Imputation.SystemicTherapyRegimen.Run.S = TRUE,
                             Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S = 0.6,
                             Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange.S = c(0, 2),
                             Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals.S = FALSE,
                             Imputation.SystemicTherapyRegimen.RunValidation.S = TRUE,
                             Imputation.UICCStage.Run.S = TRUE,
                             Imputation.UICCStage.AcceptableTNMCongruence.S = 0.8,
                             Imputation.UICCStage.RunValidation.S = TRUE,
                             OverallSurvival.ReferenceEvent.EventClass.S = "Diagnosis",
                             OverallSurvival.ReferenceEvent.EventSubclass.S = "InitialDiagnosis",
                             TherapyOfInterest.EventSubclass.S = "Surgery",
                             TherapyOfInterest.EventSubclassRank.S = 1,
                             TimeToEvent.ReferenceEvent.EventClass.S = "Diagnosis",
                             TimeToEvent.ReferenceEvent.EventSubclass.S = "InitialDiagnosis",
                             TimeToEvent.TargetEvent.EventClass.S = "VitalStatus",
                             TimeToEvent.TargetEvent.EventSubclass.S = "Deceased",
                             MetaDataKey.S = Sys.getenv("METADATAKEY"))
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{

#===============================================================================
# - OVERVIEW -
#===============================================================================
#
#   SETUP
#
#   STEP A) Classify associations between diagnosis entries
#
#   STEP B) Simple derivative mutations
#
#   STEP C) Enrichment with meta data
#
#   STEP D) Missing data imputation
#       - D1) Imputation of RDS$Staging$UICCStage
#       - D2) Imputation of RDS$SystemicTherapy$Regimen
#
#   STEP E)  Creation of EDS$Events
#       - Diagnosis-related
#       - Patient-related
#
#   STEP F)  Creation of EDS$DiseaseCourse
#       - On basis of EDS$Events
#
#   STEP G)  Creation of EDS$Therapy
#       - Consolidate information from EDS$Events
#
#   STEP H)  Creation of EDS$Diagnosis
#       - Consolidate information from EDS$Events
#
#   STEP I)  Creation of EDS$Patient
#       - Consolidate information from EDS$Events, EDS$Therapy and EDS$Diagnosis
#
#   Return statement
#===============================================================================

#===============================================================================
# - Model of Enriched Data Set (EDS) -
#===============================================================================
#                      ______________
#                     / EDS$Patient  \
#                     \______________/
#
#                      _______________
#                     / EDS$Diagnosis \
#                     \_______________/
#
#                      _______________
#                     / EDS$Therapy   \
#                     \_______________/
#
#                      ___________________
#                     / EDS$DiseaseCourse \
#                     \___________________/
#
#                      ____________
#                     / EDS$Events \
#                     \____________/
#
#===============================================================================

  # --- For Testing Purposes ---
  # RefinedDataSetName.S <- "CCP.RefinedDataSet"
  # CutoffValues.DaysDiagnosisToInitialStaging.S <- 30
  # DiagnosisAssociation.Check.S <- TRUE
  # DiagnosisAssociation.RuleSet.S <- dsCCPhos::Set.DiagnosisAssociation
  # DiagnosisAssociation.Profile.S <- "Default"
  # EventFeatures.RuleSet.S <- dsCCPhos::Proc.EventFeatures
  # EventFeatures.Profile.S <- "Default"
  # Imputation.SystemicTherapyRegimen.Run.S <- TRUE
  # Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S <- 0.6
  # Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange.S <- c(0, 2)
  # Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals.S <- FALSE
  # Imputation.SystemicTherapyRegimen.RunValidation.S <- TRUE
  # Imputation.UICCStage.Run.S <- TRUE
  # Imputation.UICCStage.AcceptableTNMCongruence.S <- 0.8
  # Imputation.UICCStage.RunValidation.S <- TRUE
  # OverallSurvival.ReferenceEvent.EventClass.S <- "Diagnosis"
  # OverallSurvival.ReferenceEvent.EventSubclass.S <- "InitialDiagnosis"
  # TherapyOfInterest.EventSubclass.S <- "Surgery"
  # TherapyOfInterest.EventSubclassRank.S <- 1
  # TimeToEvent.ReferenceEvent.EventClass.S <- "Diagnosis"
  # TimeToEvent.ReferenceEvent.EventSubclass.S <- "InitialDiagnosis"
  # TimeToEvent.TargetEvent.EventClass.S <- "VitalStatus"
  # TimeToEvent.TargetEvent.EventSubclass.S <- "Deceased"
  # MetaDataKey.S <- Sys.getenv("METADATAKEY")

  # --- Argument Validation ---
  assert_that(is.string(RefinedDataSetName.S),
              is.count(CutoffValues.DaysDiagnosisToInitialStaging.S),
              is.flag(DiagnosisAssociation.Check.S),
              is.data.frame(DiagnosisAssociation.RuleSet.S),
              is.string(DiagnosisAssociation.Profile.S),
              is.data.frame(EventFeatures.RuleSet.S),
              is.string(EventFeatures.Profile.S),
              is.flag(Imputation.SystemicTherapyRegimen.Run.S),
              is.number(Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S),
              Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S > 0,
              Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S <= 1,
              is.numeric(Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange.S),
              is.flag(Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals.S),
              is.flag(Imputation.SystemicTherapyRegimen.RunValidation.S),
              is.flag(Imputation.UICCStage.Run.S),
              is.numeric(Imputation.UICCStage.AcceptableTNMCongruence.S),
              Imputation.UICCStage.AcceptableTNMCongruence.S > 0,
              Imputation.UICCStage.AcceptableTNMCongruence.S <= 1,
              is.flag(Imputation.UICCStage.RunValidation.S),
              is.string(OverallSurvival.ReferenceEvent.EventClass.S),
              is.string(OverallSurvival.ReferenceEvent.EventSubclass.S),
              is.string(TherapyOfInterest.EventSubclass.S),
              is.count(TherapyOfInterest.EventSubclassRank.S),
              is.string(TimeToEvent.ReferenceEvent.EventClass.S),
              is.string(TimeToEvent.ReferenceEvent.EventSubclass.S),
              is.string(TimeToEvent.TargetEvent.EventClass.S),
              is.string(TimeToEvent.TargetEvent.EventSubclass.S),
              is.string(MetaDataKey.S))


  if (Imputation.UICCStage.Run.S == TRUE & (is.na(MetaDataKey.S) || MetaDataKey.S == "" || !nzchar(MetaDataKey.S)))
  {
      PrintSoloMessage(c(Warning = "Warning: You provided no password for restricted meta data access. UICC stage imputation will be skipped."))
      Imputation.UICCStage.Run.S == FALSE
  }

  # if (Settings$EventFeatures$Profile %in% names(Settings$EventFeatures$RuleSet) == FALSE)
  # {
  #     ClientMessage <- "ERROR: Value of settings argument 'EventFeatures$Profile' must be column name of data.frame passed in settings argument 'EventFeatures$RuleSet'."
  #     stop(ClientMessage, call. = FALSE)
  # }


#===============================================================================


#-------------------------------------------------------------------------------
# - Put settings parameters in one list for readability -
#-------------------------------------------------------------------------------

  Settings = list(CutoffValues = list(DaysDiagnosisToInitialStaging = CutoffValues.DaysDiagnosisToInitialStaging.S),
                  DiagnosisAssociation = list(Check = DiagnosisAssociation.Check.S,
                                              RuleSet = DiagnosisAssociation.RuleSet.S,
                                              Profile = DiagnosisAssociation.Profile.S),
                  EventFeatures = list(RuleSet = EventFeatures.RuleSet.S,
                                       Profile = EventFeatures.Profile.S),
                  OverallSurvival = list(ReferenceEvent = c(EventClass = OverallSurvival.ReferenceEvent.EventClass.S,
                                                            EventSubclass = OverallSurvival.ReferenceEvent.EventSubclass.S)),
                  TherapyOfInterest = list(EventSubclass = TherapyOfInterest.EventSubclass.S,
                                           EventSubclassRank = TherapyOfInterest.EventSubclassRank.S),
                  TimeToEvent = list(ReferenceEvent = list(EventClass = TimeToEvent.ReferenceEvent.EventClass.S,
                                                           EventSubclass = TimeToEvent.ReferenceEvent.EventSubclass.S),
                                     TargetEvent = list(EventClass =TimeToEvent.TargetEvent.EventClass.S,
                                                        EventSubclass = TimeToEvent.TargetEvent.EventSubclass.S)),
                  Imputation.SystemicTherapyRegimen = list(Run = Imputation.SystemicTherapyRegimen.Run.S,
                                                           Substances.MinimumCongruence = Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S,
                                                           Substances.AllowedCountDifferenceRange = Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange.S,
                                                           Substances.AllowAdditionals = Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals.S,
                                                           RunValidation = Imputation.SystemicTherapyRegimen.RunValidation.S),
                  Imputation.UICCStage = list(Run = Imputation.UICCStage.Run.S,
                                              AcceptableTNMCongruence = Imputation.UICCStage.AcceptableTNMCongruence.S,
                                              RunValidation = Imputation.UICCStage.RunValidation.S))


#-------------------------------------------------------------------------------
# - Set global options -
#-------------------------------------------------------------------------------

  # Suppress summarize info messages
  options(dplyr.summarise.inform = FALSE)


#-------------------------------------------------------------------------------
# - Get local data set object -
#-------------------------------------------------------------------------------

  # Parse expression and evaluate
  RDS <- eval(parse(text = RefinedDataSetName.S), envir = parent.frame())


#-------------------------------------------------------------------------------
# - Initiate reporting objects -
#-------------------------------------------------------------------------------

  # Initiate PROCESS report with some initial entries
  Report.Process <- list()
  Report.Process$Process.Start <- Sys.time()
  Report.Process$Process.CompletionCheck <- "red"

  # Initiate main LOG report
  Report.Log <- Log.New(ProcessingStage = "General",
                        Message = "Starting Data Enrichment...",
                        MessageClass = "Special",
                        PrintMessage = TRUE)


  Report.Imputation <- list()


  Messages <- list()

#-------------------------------------------------------------------------------
# - Initial statements -
#-------------------------------------------------------------------------------

  # Initiate output objects
  EDS <- list()
  EnrichmentReport <- NULL

  # Initiate Messaging objects
  # Messages <- list()
  # Messages$DiagnosisAssociation <- character()
  # Messages$CheckEnrichmentCompletion <- "red"
  # Messages$FinalMessage <- "Enrichment not completed"

#===============================================================================


  # Use tryCatch to catch warnings and errors
  # Note: Warnings and errors must be defined and thrown explicitly for this to work. Unspecified errors will not be caught directly but will also not lead to harsh stops.
  # tryCatch({



  # Temporary !!!

  if (".IsRedundant" %in% names(RDS$Diagnosis))
  {
      RDS$Diagnosis <- RDS$Diagnosis %>%
                            filter(.IsRedundant == FALSE) %>%
                            select(-.IsRedundant)
  }

  # df_RDS_Diagnosis <- df_RDS_Diagnosis %>%
  #                         filter(IsReferenceEntry == TRUE)



#===============================================================================
# - Processing of RDS tables -
#===============================================================================

  # Deprecated

  # RDS$SystemicTherapy <- RDS$SystemicTherapy %>%
  #                               mutate(SystemicTherapySubclass = case_when((IsChemotherapy == TRUE
  #                                                                             & IsHormoneTherapy == FALSE
  #                                                                             & IsImmunotherapy == FALSE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Chemotherapy Mono",
  #                                                                           (IsChemotherapy == FALSE
  #                                                                             & IsHormoneTherapy == TRUE
  #                                                                             & IsImmunotherapy == FALSE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Hormone Therapy Mono",
  #                                                                           (IsChemotherapy == FALSE
  #                                                                             & IsHormoneTherapy == FALSE
  #                                                                             & IsImmunotherapy == TRUE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Immunotherapy Mono",
  #                                                                           (IsChemotherapy == FALSE
  #                                                                             & IsHormoneTherapy == FALSE
  #                                                                             & IsImmunotherapy == FALSE
  #                                                                             & IsBoneMarrowTransplant == TRUE) ~ "Bone Marrow Transplant",
  #                                                                           (IsChemotherapy == TRUE
  #                                                                             & IsHormoneTherapy == TRUE
  #                                                                             & IsImmunotherapy == FALSE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Chemo/Hormone Combination",
  #                                                                           (IsChemotherapy == TRUE
  #                                                                             & IsHormoneTherapy == FALSE
  #                                                                             & IsImmunotherapy == TRUE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Chemo/Immuno Combination",
  #                                                                           (IsChemotherapy == TRUE
  #                                                                             & IsHormoneTherapy == FALSE
  #                                                                             & IsImmunotherapy == FALSE
  #                                                                             & IsBoneMarrowTransplant == TRUE) ~ "Chemo and BMT",
  #                                                                           (IsChemotherapy == FALSE
  #                                                                             & IsHormoneTherapy == TRUE
  #                                                                             & IsImmunotherapy == TRUE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Hormone/Immuno Combination",
  #                                                                           (IsChemotherapy == TRUE
  #                                                                             & IsHormoneTherapy == TRUE
  #                                                                             & IsImmunotherapy == TRUE
  #                                                                             & IsBoneMarrowTransplant == FALSE) ~ "Chemo/Hormone/Immuno Combination",
  #                                                                           IsObservantStrategy == TRUE ~ "Observant Strategy",
  #                                                                           TRUE ~ "Other"))


#===============================================================================
# STEP A) Classify associations between diagnosis entries
#===============================================================================
#   - In patients with multiple distinct diagnosis entries:
#     Use dsCCPhos-function ClassifyDiagnosisAssociations() to distinguish pseudo-different from actually different diagnoses
#   - Rules for classification of associated diagnosis entries are defined in customizable data object delivered with dsCCPhos
#   - Replace DiagnosisIDs in all related tables with ReferenceDiagnosisID
#-------------------------------------------------------------------------------


#-------------------------------------------------------------------------------
#   A1) Join tables 'Diagnosis' and 'Histology'
#-------------------------------------------------------------------------------
#   - Create composed ID ('DiagnosisID / HistologyID')
#   - Add auxiliary features for filtering purposes
#-------------------------------------------------------------------------------

  RDS$Diagnosis <- RDS$Diagnosis %>%
                        left_join(RDS$Histology, by = join_by(PatientID, DiagnosisID)) %>%
                        mutate(OriginalDiagnosisID = DiagnosisID,
                               DiagnosisID = paste0(DiagnosisID, "/", HistologyID)) %>%
                        relocate(DiagnosisID, .after = PatientID) %>%
                        group_by(PatientID) %>%
                            mutate(PatientCountEntries = n()) %>%
                        ungroup()


  if (Settings$DiagnosisAssociation$Check == TRUE)
  {
      # Compile rule calls (unevaluated dplyr::case_when-Statements) with dsCCPhos::CompileClassificationCall
      #-------------------------------------------------------------------------
      Call.IsLikelyAssociated <- CompileClassificationCall(TargetFeature = "IsLikelyAssociated",
                                                           RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                           RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                           ValueIfNoRuleMet = FALSE)

      Call.InconsistencyCheck <- CompileClassificationCall(TargetFeature = "InconsistencyCheck",
                                                           RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                           RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                           ValueIfNoRuleMet = "No apparent inconsistency")

      Call.ImplausibilityCheck <- CompileClassificationCall(TargetFeature = "ImplausibilityCheck",
                                                            RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                            RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                            ValueIfNoRuleMet = "No apparent implausibility")

      Call.Relation.ICD10 <- CompileClassificationCall(TargetFeature = "Relation.ICD10",
                                                       RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                       RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                       ValueIfNoRuleMet = NA_character_)

      Call.Relation.ICDOTopography <- CompileClassificationCall(TargetFeature = "Relation.ICDOTopography",
                                                                RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                                RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                                ValueIfNoRuleMet = NA_character_)

      Call.Relation.LocalizationSide <- CompileClassificationCall(TargetFeature = "Relation.LocalizationSide",
                                                                  RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                                  RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                                  ValueIfNoRuleMet = NA_character_)

      Call.Relation.ICDOMorphology <- CompileClassificationCall(TargetFeature = "Relation.ICDOMorphology",
                                                                  RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                                  RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                                  ValueIfNoRuleMet = NA_character_)

      Call.Relation.Grading <- CompileClassificationCall(TargetFeature = "Relation.Grading",
                                                         RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                         RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                         ValueIfNoRuleMet = NA_character_)

      Call.IsLikelyProgression <- CompileClassificationCall(TargetFeature = "IsLikelyProgression",
                                                            RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                            RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                            ValueIfNoRuleMet = NA)

      Call.IsLikelyRecoding <- CompileClassificationCall(TargetFeature = "IsLikelyRecoding",
                                                         RuleSet = Settings$DiagnosisAssociation$RuleSet,
                                                         RuleProfile = Settings$DiagnosisAssociation$Profile,
                                                         ValueIfNoRuleMet = NA)

      # Make list of rule calls to pass them to function
      RuleCalls.DiagnosisAssociation <- list(IsLikelyAssociated = Call.IsLikelyAssociated,
                                             InconsistencyCheck = Call.InconsistencyCheck,
                                             ImplausibilityCheck = Call.ImplausibilityCheck,
                                             Relation.ICD10 = Call.Relation.ICD10,
                                             Relation.ICDOTopography = Call.Relation.ICDOTopography,
                                             Relation.LocalizationSide = Call.Relation.LocalizationSide,
                                             Relation.ICDOMorphology = Call.Relation.ICDOMorphology,
                                             Relation.Grading = Call.Relation.Grading,
                                             IsLikelyProgression = Call.IsLikelyProgression,
                                             IsLikelyRecoding = Call.IsLikelyRecoding)

      # Set up progress bar
      #-------------------------------------------------------------------------
      CountProgressItems <- RDS$Diagnosis %>% filter(PatientCountEntries > 1) %>% pull(PatientID) %>% n_distinct()
      ProgressBar <- progress_bar$new(format = "Classifying associated diagnosis entries... [:bar] :percent in :elapsed  :spin",
                                      total = CountProgressItems, clear = FALSE, width= 100)
      #-------------------------------------------------------------------------

      # Filter patients with multiple distinct diagnosis entries and apply dsCCPhos::ClassifyDiagnosisAssociations()
      Aux.Diagnosis.ClassifiedAssociations <- RDS$Diagnosis %>%
                                                  filter(PatientCountEntries > 1) %>%
                                                  group_by(PatientID) %>%
                                                      group_modify(~ ClassifyDiagnosisAssociation(DiagnosisEntries = .x,
                                                                                                  RuleCalls = RuleCalls.DiagnosisAssociation,
                                                                                                  ProgressBarObject = ProgressBar)) %>%
                                                  ungroup()

      # Reassemble RDS$Diagnosis after processing of associated diagnosis entries
      RDS$Diagnosis <- RDS$Diagnosis %>%
                            filter(PatientCountEntries == 1) %>%
                            mutate(ReferenceDiagnosisID = DiagnosisID,
                                   IsLikelyAssociated = FALSE) %>%
                            bind_rows(Aux.Diagnosis.ClassifiedAssociations) %>%
                            mutate(IsReferenceEntry = (ReferenceDiagnosisID == DiagnosisID),
                                   .after = DiagnosisID) %>%
                            arrange(PatientID) %>%
                            relocate(c(PatientID, ReferenceDiagnosisID), .before = DiagnosisID) %>%
                            rename(all_of(c(SubDiagnosisID = "DiagnosisID",
                                            DiagnosisID = "ReferenceDiagnosisID")))


      #-------------------------------------------------------------------------
      # MONITORING: Associated diagnosis entries
      #-------------------------------------------------------------------------
      # a) Number of associated diagnosis entries and
      # b) Number of patients that have associated diagnosis entries
      CountDiagnosisAssociations <- sum(RDS$Diagnosis$IsLikelyAssociated, na.rm = TRUE)
      CountPatientsWithDiagnosisAssociations <- Aux.Diagnosis.ClassifiedAssociations %>%
                                                    filter(IsLikelyAssociated == TRUE) %>%
                                                    pull(PatientID) %>%
                                                    n_distinct()

      # Print message for live monitoring
      Message <- paste0("Classified ", CountDiagnosisAssociations, " associated diagnosis entries related to ", CountPatientsWithDiagnosisAssociations, " patient IDs.")
      cli::cat_bullet(Message, bullet = "info")
      cat("\n")

      # Save message in output object
      Messages$DiagnosisAssociation <- Message

  } else {      # In case Diagnosis Association Check is skipped

      # Add empty/trivial features to keep EDS output consistent
      RDS$Diagnosis <- RDS$Diagnosis %>%
                            mutate(DiagnosisID = OriginalDiagnosisID,
                                   SubDiagnosisID = OriginalDiagnosisID,
                                   IsReferenceEntry = TRUE,
                                   .after = DiagnosisID) %>%
                            mutate(IsLikelyAssociated = FALSE,
                                   Association = NA)

      # Set relevant Counts NA
      CountDiagnosisAssociations <- NA
      CountPatientsWithDiagnosisAssociations <- NA

      # Print warning message if Diagnosis Association Check was skipped
      Message <- "Diagnosis Association Check was skipped!"
      cli::cat_bullet(Message, bullet = "warning")
      cat("\n")

      # Save message in output object
      Messages$DiagnosisAssociation <- Message
  }


#-------------------------------------------------------------------------------
# Update related tables
#-------------------------------------------------------------------------------
#     - Replace DiagnosisIDs to associate entries
#     - Rearrange column order
#-------------------------------------------------------------------------------

  # Create table for DiagnosisID replacement in related tables
  Aux.Diagnosis.IDMappingAssociations <- RDS$Diagnosis %>%
                                              ungroup() %>%
                                              select(PatientID, OriginalDiagnosisID, DiagnosisID) %>%
                                              rename(all_of(c(DiagnosisID = "OriginalDiagnosisID",
                                                              NewDiagnosisID = "DiagnosisID"))) %>%
                                              distinct()

  RDS <- RDS %>%
            imap(function(Table, tablename)
                 {
                    # For all tables that use 'DiagnosisID', make sure the previously removed DiagnosisIDs are replaced by respective reference DiagnosisIDs...
                    if (nrow(Table) > 0 & tablename != "Diagnosis" & all(c("PatientID", "DiagnosisID") %in% names(Table)))
                    {
                        Table <- Table %>%
                                      left_join(Aux.Diagnosis.IDMappingAssociations, by = join_by(PatientID,
                                                                                                  DiagnosisID)) %>%
                                      mutate(DiagnosisID = ifelse(!is.na(NewDiagnosisID),
                                                                  NewDiagnosisID,
                                                                  DiagnosisID)) %>%
                                      select(-NewDiagnosisID) %>%
                                      relocate(c(PatientID, DiagnosisID))   # Moves features 'PatientID' and 'DiagnosisID' to front of table

                    } else { return(Table) }
                 })


#-------------------------------------------------------------------------------
#   A2)  Reconstruct RDS$Histology from RDS$Diagnosis
#-------------------------------------------------------------------------------

  if (Settings$DiagnosisAssociation$Check == TRUE)
  {
      # Reconstruct RDS$Histology
      RDS$Histology <- RDS$Diagnosis %>%
                                select(all_of(c("SubDiagnosisID", names(RDS$Histology)))) %>%
                                relocate(c(PatientID, DiagnosisID, SubDiagnosisID), .before = HistologyID)
  } else {

      RDS$Histology <- RDS$Diagnosis %>%
                                select(all_of(names(RDS$Histology))) %>%
                                mutate(SubDiagnosisID = DiagnosisID, .after = DiagnosisID)
  }



#===============================================================================
#   STEP B)  Simple derivative mutations
#===============================================================================
#   - RDS$Diagnosis:
#         - Three-digit version of ICD-10 code
#         - Three-digit version of ICD-O Topography code
#   - RDS$Staging:
#         - UICC stage category
#         - First digit of T, N, M codes
#         - Patient age at staging time point
#-------------------------------------------------------------------------------

  RDS$Diagnosis <- RDS$Diagnosis %>%
                        mutate(ICD10Code.Short = str_sub(ICD10Code, 1, 3),
                               .after = ICD10Code) %>%
                        mutate(ICDOTopographyCode.Short = str_sub(ICDOTopographyCode, 1, 3),
                               .after = ICDOTopographyCode)

  RDS$Staging <- RDS$Staging %>%
                      mutate(UICCStage.Category = case_when(str_starts(UICCStage, "0") ~ "0",
                                                            UICCStage %in% c("I", "IS") | str_starts(UICCStage, "IA|IB|IC") ~ "I",
                                                            UICCStage == "II" | str_starts(UICCStage, "IIA|IIB|IIC") ~ "II",
                                                            UICCStage == "III" | str_starts(UICCStage, "IIIA|IIIB|IIIC|IIID") ~ "III",
                                                            str_starts(UICCStage, "IV") ~ "IV",
                                                             .default = NA_character_),
                             TNM.T.Short = case_when(str_starts(TNM.T, "0|1|2|3|4") ~ str_sub(TNM.T, 1, 1),
                                                     .default = NA_character_),
                             TNM.N.Short = case_when(str_starts(TNM.N, "0|1|2|3") ~ str_sub(TNM.N, 1, 1),
                                                     .default = NA_character_),
                             TNM.M.Short = case_when(str_starts(TNM.M, "0|1") ~ str_sub(TNM.M, 1, 1),
                                                     .default = NA_character_))

  # Add PatientAgeAtStaging to RDS$Staging (needed in part for UICC stage mapping)
  RDS$Staging <- RDS$Patient %>%
                      select(PatientID,
                             DateOfBirth) %>%
                      right_join(RDS$Staging, by = join_by(PatientID)) %>%
                      mutate(PatientAgeAtStaging = floor(lubridate::time_length(difftime(StagingDate, DateOfBirth), unit = "years")))



#===============================================================================
#   STEP C)  Enrichment with Meta Data
#===============================================================================
#
#-------------------------------------------------------------------------------

  # Add meta data on ICD-O morphology code
  RDS$Diagnosis <- RDS$Diagnosis %>%
                        left_join(dsCCPhos::Res.ICDOMorphology, by = join_by(ICDOMorphologyCode))






#===============================================================================
#   STEP D)  Missing Data Imputation
#===============================================================================
#   1) Imputation of RDS$Staging$UICCStage
#   2) Imputation of RDS$SystemicTherapy$Regimen
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
#   D1) Imputation of RDS$Staging$UICCStage
#-------------------------------------------------------------------------------

  if (Settings$Imputation.UICCStage$Run == TRUE)
  {
      # Get key from argument
      Key <- sodium::hash(charToRaw(MetaDataKey.S))

      # Read in encrypted file from package
      CipherObject <- readRDS(system.file("extdata", "Res.UICCMapping.rds", package = "dsCCPhos"))

      # Try to decrypt file and save content in R list object
      Res.UICCMapping.Decrypt <- tryCatch(sodium::data_decrypt(bin = CipherObject$Cipher,
                                                               key = Key,
                                                               nonce = CipherObject$Nonce),
                                          error = function(e) { NULL })

      if (is.null(Res.UICCMapping.Decrypt))
      {
          PrintSoloMessage(c(Warning = "Failure: UICC mapping meta data could not be decrypted. Proceeding without UICC stage imputation."))

      } else {

          # Unserialize decrypted object
          Res.UICCMapping <- unserialize(Res.UICCMapping.Decrypt)

          # Select records in RDS$Staging (linked with diagnostic data) that have necessary data for imputation
          Sel.StagingRecords <- RDS$Diagnosis %>%
                                    filter(IsReferenceEntry == TRUE) %>%
                                    select(PatientID,
                                           DiagnosisID,
                                           ICD10Code,
                                           ICD10Code.Short,
                                           ICDOTopographyCode,
                                           ICDOTopographyCode.Short,
                                           ICDOMorphologyCode,
                                           ICDOMorphologyHistologyCode,
                                           Grading) %>%
                                    right_join(RDS$Staging, by = join_by(PatientID, DiagnosisID)) %>%
                                    filter(!is.na(TNM.T),
                                           !is.na(TNM.N),
                                           !is.na(TNM.M),
                                           !is.na(TNMVersion),
                                           !is.na(ICDOTopographyCode),
                                           !is.na(ICDOMorphologyHistologyCode),
                                           !is.na(ICD10Code))

          # Optionally run validation (accuracy test) for UICCStage mapping
          #---------------------------------------------------------------------
          if (Settings$Imputation.UICCStage$RunValidation == TRUE)
          {
              # For validation, filter for records that have a valid 'UICCStage' value
              Sel.StagingRecords.Validation <- Sel.StagingRecords %>%
                                                    filter(!is.na(UICCStage) & UICCStage != ".Ineligible")

              if (nrow(Sel.StagingRecords.Validation) > 0)
              {
                  # Perform mapping of UICCStage from diagnosis and staging data
                  UICCStageMapping.Validation <- Sel.StagingRecords.Validation %>%
                                                      dsCCPhos::MapUICCStage(Map.TNMGroup = Res.UICCMapping$TNMGroupMapping,
                                                                             Map.UICCStage = Res.UICCMapping$UICCStageMapping,
                                                                             AcceptableTNMCongruence = Settings$Imputation.UICCStage$AcceptableTNMCongruence) %>%
                                                      mutate(UICCStage.MatchFound = case_when(!is.na(UICCStage.Mapped) ~ TRUE,
                                                                                              .default = FALSE),
                                                             UICCStage.MappingAccuracy = case_when(UICCStage == UICCStage.Mapped ~ "Exact",
                                                                                                   UICCStage.Category == UICCStage.Mapped.Category ~ "CategoryOnly",
                                                                                                   UICCStage.MatchFound == TRUE ~ "Incorrect",
                                                                                                   .default = NA))

                  # Create 'Tracker' object for reporting (does not contain any patient- or diagnosis-identifying data)
                  Report.Imputation$UICCStage$Validation.Tracker <- UICCStageMapping.Validation %>%
                                                                        select(ICD10Code,
                                                                               ICDOTopographyCode,
                                                                               ICDOMorphologyHistologyCode,
                                                                               Grading,
                                                                               TNMVersion,
                                                                               TNM.T,
                                                                               TNM.N,
                                                                               TNM.M,
                                                                               TNM.S,
                                                                               TNMGroup,
                                                                               UICCStage.MatchFound,
                                                                               UICCStage.Mapped,
                                                                               UICCStage.MappingAccuracy)

                  # Detailed (ICD10Code.Short-specific) report on proportions of (in)correctly classified UICCStage values
                  Report.Imputation$UICCStage$Validation.Details <- UICCStageMapping.Validation %>%
                                                                        group_by(ICD10Code.Short) %>%
                                                                            summarize(Count.Total = n(),
                                                                                      Count.FoundMatch = sum(UICCStage.MatchFound, na.rm = TRUE),
                                                                                      Proportion.FoundMatch = ifelse(Count.Total != 0, Count.FoundMatch / Count.Total, NA),
                                                                                      Count.Correct.Exact = sum(UICCStage.MappingAccuracy == "Exact", na.rm = TRUE),
                                                                                      Proportion.Correct.Exact = ifelse(Count.FoundMatch != 0, Count.Correct.Exact / Count.FoundMatch, NA),
                                                                                      Count.Correct.CategoryOnly = sum(UICCStage.MappingAccuracy == "CategoryOnly", na.rm = TRUE),
                                                                                      Proportion.Correct.CategoryOnly = ifelse(Count.FoundMatch != 0, Count.Correct.CategoryOnly / Count.FoundMatch, NA),
                                                                                      Count.Incorrect = sum(UICCStage.MappingAccuracy == "Incorrect", na.rm = TRUE),
                                                                                      Proportion.Incorrect = ifelse(Count.FoundMatch != 0, Count.Incorrect / Count.FoundMatch, NA))

                  # Summarizing report
                  Report.Imputation$UICCStage$Validation.Summary <- Report.Imputation$UICCStage$Validation.Details %>%
                                                                        summarize(across(starts_with("Count."), ~ sum(.x, na.rm = TRUE)),
                                                                                  Proportion.FoundMatch = ifelse(Count.Total != 0, Count.FoundMatch / Count.Total, NA),
                                                                                  Proportion.Correct.Exact = ifelse(Count.FoundMatch != 0, Count.Correct.Exact / Count.FoundMatch, NA),
                                                                                  Proportion.Correct.CategoryOnly = ifelse(Count.FoundMatch != 0, Count.Correct.CategoryOnly / Count.FoundMatch, NA),
                                                                                  Proportion.Incorrect = ifelse(Count.FoundMatch != 0, Count.Incorrect / Count.FoundMatch, NA))

                  # Print message
                  PrintSoloMessage(c(Info = paste0("Validation of UICCStage mapping: ", Report.Imputation$UICCStage$Validation.Summary$Count.Total, " / ", nrow(RDS$Staging),
                                                   " values were used for validation. Of these, ", Report.Imputation$UICCStage$Validation.Summary$Count.FoundMatch, " values (", FormatPercentage(Report.Imputation$UICCStage$Validation.Summary$Proportion.FoundMatch), ") could be mapped to a UICC stage value. ",
                                                   "Of these, ", FormatPercentage(Report.Imputation$UICCStage$Validation.Summary$Proportion.Correct.Exact), " matched exactly with the documented value, ",
                                                   FormatPercentage(Report.Imputation$UICCStage$Validation.Summary$Proportion.Correct.CategoryOnly), " matched only by UICC stage category and ",
                                                   FormatPercentage(Report.Imputation$UICCStage$Validation.Summary$Proportion.Incorrect), " did not match at all.")))
              } else {

                  # Let Report know
                  Report.Imputation$UICCStage$Validation.Summary <- "Found no 'UICCStage' values suitable for validation and skipped test."

                  # Print message
                  PrintSoloMessage(c(Info = "Found no 'UICCStage' values suitable for validation and skipped test."))
              }
          }
          #---------------------------------------------------------------------


          # For imputation, filter for records that do not have a valid UICCStage value
          #---------------------------------------------------------------------
          Sel.StagingRecords.Imputation <- Sel.StagingRecords %>%
                                                filter(is.na(UICCStage) | UICCStage == ".Ineligible")

          if (nrow(Sel.StagingRecords.Imputation) > 0)
          {
              # Get UICCStage value from diagnosis and staging data
              UICCStageMapping.Imputation <- Sel.StagingRecords.Imputation %>%
                                                  dsCCPhos::MapUICCStage(Map.TNMGroup = Res.UICCMapping$TNMGroupMapping,
                                                                         Map.UICCStage = Res.UICCMapping$UICCStageMapping,
                                                                         AcceptableTNMCongruence = Settings$Imputation.UICCStage$AcceptableTNMCongruence)

              # Create 'Tracker' object for reporting (does not contain any patient- or diagnosis-identifying data)
              Report.Imputation$UICCStage$Imputation.Tracker <- UICCStageMapping.Imputation %>%
                                                                    select(ICD10Code,
                                                                           ICDOTopographyCode,
                                                                           ICDOMorphologyHistologyCode,
                                                                           Grading,
                                                                           TNMVersion,
                                                                           TNM.T,
                                                                           TNM.N,
                                                                           TNM.M,
                                                                           TNM.S,
                                                                           TNMGroup,
                                                                           UICCStage.Mapped)

              # Calculate report info
              Report.Imputation$UICCStage$Imputation.Details <- UICCStageMapping.Imputation %>%
                                                                    group_by(ICD10Code.Short) %>%
                                                                        summarize(Count.Total = n(),
                                                                                  Count.Imputed = sum(!is.na(UICCStage.Mapped), na.rm = TRUE),
                                                                                  Proportion.Imputed = ifelse(Count.Total != 0, Count.Imputed / Count.Total))

              Report.Imputation$UICCStage$Imputation.Summary <- Report.Imputation$UICCStage$Imputation.Details %>%
                                                                    summarize(Count.Total = sum(Count.Total),
                                                                              Count.Imputed = sum(Count.Imputed),
                                                                              Proportion.Imputed = ifelse(Count.Total != 0, Count.Imputed / Count.Total))

              # Print message
              PrintSoloMessage(c(Success = paste0("UICCStage imputation: ", nrow(filter(RDS$Staging, is.na(UICCStage) | UICCStage == ".Ineligible")), " / ", nrow(RDS$Staging), " values were missing. ",
                                                  Report.Imputation$UICCStage$Imputation.Summary$Count.Total, " were eligible for an imputation attempt. Imputed ", Report.Imputation$UICCStage$Imputation.Summary$Count.Imputed, " / ",
                                                  Report.Imputation$UICCStage$Imputation.Summary$Count.Total, " (", FormatPercentage(Report.Imputation$UICCStage$Imputation.Summary$Proportion.Imputed), ") missing values.")))

              # Isolate mapped UICCStage values intended for imputation ahead of merging with original data
              UICCStageImputationValues <- UICCStageMapping.Imputation %>%
                                                mutate(UICCStage.Imputation = case_when(!is.na(UICCStage.Mapped) ~ "Imputed",
                                                                                              is.na(UICCStage.Mapped) ~ "Failed",
                                                                                              .default = NA)) %>%
                                                select(PatientID,
                                                       DiagnosisID,
                                                       StagingID,
                                                       UICCStage.Mapped,
                                                       UICCStage.Mapped.Category,
                                                       UICCStage.Imputation)

              # Perform imputation of UICCStage
              RDS$Staging <- RDS$Staging %>%
                                  left_join(UICCStageImputationValues, by = join_by(PatientID, DiagnosisID, StagingID)) %>%
                                  mutate(UICCStage = case_when((is.na(UICCStage) | UICCStage == ".Ineligible") & !is.na(UICCStage.Mapped) ~ UICCStage.Mapped,
                                                               .default = UICCStage),
                                         UICCStage.Category = case_when((is.na(UICCStage) | UICCStage == ".Ineligible") & !is.na(UICCStage.Mapped) ~ UICCStage.Mapped.Category,
                                                                         .default = UICCStage.Category)) %>%
                                  select(-UICCStage.Mapped,
                                         -UICCStage.Mapped.Category)
          } else {

              # Let Report know
              Report.Imputation$UICCStage$Imputation.Summary <- "Found no missing or ineligible values for 'UICCStage' (with enough data to enable mapping) and skipped imputation."

              # Print message
              PrintSoloMessage(c(Info = "Found no missing or ineligible values for 'UICCStage' (with enough data to enable mapping) and skipped imputation."))
          }
      }
  }


#-------------------------------------------------------------------------------
#   D2) Imputation of RDS$SystemicTherapy$Regimen
#-------------------------------------------------------------------------------

#--- Transform table 'SystemicTherapy' -----------------------------------------
#   - Consolidate substance rows belonging to one therapy in one row with a character vector containing the substances
#   - The substance rows do not share the same 'SystemicTherapyID' due to splitting during Refinement (that's why it's dropped in the consolidation)
#   - Create new 'SystemicTherapyID' afterwards
#-------------------------------------------------------------------------------

  RDS$SystemicTherapy <- RDS$SystemicTherapy %>%
                              group_by(across(c(-SystemicTherapyID, -Substance, -.HasBeenSplit, -.IsArtificial))) %>%
                                  summarize(Substances = list(Substance),
                                            Substances.String = map(Substances, ~ paste(.x, collapse = "*&*"))) %>%
                              ungroup() %>%
                              mutate(SystemicTherapyID = row_number(), .after = DiagnosisID)

#-------------------------------------------------------------------------------

  if (Settings$Imputation.SystemicTherapyRegimen$Run == TRUE)
  {
      # Select records in RDS$SystemicTherapy (linked with diagnostic data) that have necessary data for imputation
      Sel.SystemicTherapyRecords <- RDS$Diagnosis %>%
                                        filter(IsReferenceEntry == TRUE) %>%
                                        right_join(RDS$SystemicTherapy, by = join_by(PatientID, DiagnosisID)) %>%
                                        select(PatientID,
                                               DiagnosisID,
                                               SystemicTherapyID,
                                               Regimen,
                                               Intention,
                                               Substances,
                                               ICD10Code,
                                               ICD10Code.Short) %>%
                                        mutate(Substances = map(Substances, ~ na.omit(.x))) %>%
                                        filter(map_lgl(Substances, ~ length(.x) > 0 && !all(.x == ".Ineligible"))) %>%
                                        filter(!is.na(ICD10Code))

      # Optionally run validation (accuracy test) for Regimen mapping
      #---------------------------------------------------------------------
      if (Settings$Imputation.SystemicTherapyRegimen$RunValidation == TRUE)
      {
          # For validation, filter for records that have a valid 'Regimen' value
          Sel.SystemicTherapyRecords.Validation <- Sel.SystemicTherapyRecords %>%
                                                        filter(!is.na(Regimen) & Regimen != ".Ineligible")

          # Get 'Regimen' values from existing data
          SystemicTherapyRegimenMapping.Validation <- Sel.SystemicTherapyRecords.Validation %>%
                                                          dsCCPhos::MapSystemicTherapyRegimen(Map.Regimens = dsCCPhos::Res.SystemicTherapy.Regimens,
                                                                                              Substances.MinimumCongruence = Settings$Imputation.SystemicTherapyRegimen$Substances.MinimumCongruence,
                                                                                              Substances.AllowedCountDifferenceRange = Settings$Imputation.SystemicTherapyRegimen$Substances.AllowedCountDifferenceRange,
                                                                                              Substances.AllowAdditionals = Settings$Imputation.SystemicTherapyRegimen$Substances.AllowAdditionals) %>%
                                                          mutate(Regimen.MatchFound = case_when(!is.na(Regimen.Mapped) ~ TRUE,
                                                                                                .default = FALSE),
                                                                 Regimen.MappingCorrectness = case_when(Regimen == Regimen.Mapped ~ "Correct",
                                                                                                        Regimen.MatchFound == TRUE ~ "Incorrect",
                                                                                                        .default = NA))

          # Create 'Tracker' object for reporting (does not contain any patient- or diagnosis-identifying data)
          Report.Imputation$SystemicTherapyRegimen$Validation.Tracker <- SystemicTherapyRegimenMapping.Validation %>%
                                                                              select(Substances,
                                                                                     ICD10Code,
                                                                                     RegimenMapping.Choice,
                                                                                     RegimenMapping.Candidates,
                                                                                     RegimenMapping.MatchGrade,
                                                                                     Regimen.Mapped,
                                                                                     Regimen.MatchFound,
                                                                                     Regimen.MappingCorrectness)

          # Detailed (ICD10Code.Short-specific) report on proportions of (in)correctly classified Regimen values
          Report.Imputation$SystemicTherapyRegimen$Validation.Details <- SystemicTherapyRegimenMapping.Validation %>%
                                                                              group_by(ICD10Code.Short) %>%
                                                                                  summarize(Count.Total = n(),
                                                                                            Count.FoundMatch = sum(Regimen.MatchFound, na.rm = TRUE),
                                                                                            Proportion.FoundMatch = ifelse(Count.Total != 0, Count.FoundMatch / Count.Total, NA),
                                                                                            Count.Correct = sum(Regimen.MappingCorrectness == "Correct", na.rm = TRUE),
                                                                                            Proportion.Correct = ifelse(Count.FoundMatch != 0, Count.Correct / Count.FoundMatch, NA),
                                                                                            Count.Incorrect = sum(Regimen.MappingCorrectness == "Incorrect", na.rm = TRUE),
                                                                                            Proportion.Incorrect = ifelse(Count.FoundMatch != 0, Count.Incorrect / Count.FoundMatch, NA))

          # Summarizing report
          Report.Imputation$SystemicTherapyRegimen$Validation.Summary <- Report.Imputation$SystemicTherapyRegimen$Validation.Details %>%
                                                                                summarize(across(starts_with("Count."), ~ sum(.x, na.rm = TRUE)),
                                                                                          Proportion.FoundMatch = ifelse(Count.Total != 0, Count.FoundMatch / Count.Total, NA),
                                                                                          Proportion.Correct = ifelse(Count.FoundMatch != 0, Count.Correct / Count.FoundMatch, NA),
                                                                                          Proportion.Incorrect = ifelse(Count.FoundMatch != 0, Count.Incorrect / Count.FoundMatch, NA))

          # Print message
          PrintSoloMessage(c(Info = paste0("Validation of SystemicTherapy$Regimen mapping: ", Report.Imputation$SystemicTherapyRegimen$Validation.Summary$Count.Total, " / ", nrow(RDS$SystemicTherapy),
                                           " values were used for validation. Of these, ", Report.Imputation$SystemicTherapyRegimen$Validation.Summary$Count.FoundMatch, " values (", FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Validation.Summary$Proportion.FoundMatch), ") could be mapped to a reference Regimen value. ",
                                           "Of these, ", FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Validation.Summary$Proportion.Correct), " matched with the documented value and ",
                                           FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Validation.Summary$Proportion.Incorrect), " did not match with the documented value.")))
      }
      #---------------------------------------------------------------------


      # For imputation, filter for records that do not have a valid 'Regimen' value
      #---------------------------------------------------------------------
      Sel.SystemicTherapyRecords.Imputation <- Sel.SystemicTherapyRecords %>%
                                                    filter(is.na(Regimen) | Regimen == ".Ineligible")

      if (nrow(Sel.SystemicTherapyRecords.Imputation) > 0)
      {
          # Get 'Regimen' value from existing data
          SystemicTherapyRegimenMapping.Imputation <- Sel.SystemicTherapyRecords.Imputation %>%
                                                          dsCCPhos::MapSystemicTherapyRegimen(Map.Regimens = dsCCPhos::Res.SystemicTherapy.Regimens,
                                                                                              Substances.MinimumCongruence = Settings$Imputation.SystemicTherapyRegimen$Substances.MinimumCongruence,
                                                                                              Substances.AllowedCountDifferenceRange = Settings$Imputation.SystemicTherapyRegimen$Substances.AllowedCountDifferenceRange,
                                                                                              Substances.AllowAdditionals = Settings$Imputation.SystemicTherapyRegimen$Substances.AllowAdditionals)

          # Create 'Tracker' for reporting (does not contain any patient- or diagnosis-identifying data)
          Report.Imputation$SystemicTherapyRegimen$Imputation.Tracker <- SystemicTherapyRegimenMapping.Imputation %>%
                                                                              select(Substances,
                                                                                     ICD10Code,
                                                                                     RegimenMapping.Choice,
                                                                                     RegimenMapping.Candidates,
                                                                                     RegimenMapping.MatchGrade,
                                                                                     Regimen.Mapped)

          # Detailed report info: Matching success
          Aux.Imputation.Details.MatchingSuccess <- SystemicTherapyRegimenMapping.Imputation %>%
                                                        group_by(ICD10Code.Short, RegimenMapping.Choice) %>%
                                                            summarize(Count = n()) %>%
                                                        group_by(ICD10Code.Short) %>%
                                                            mutate(Proportion = Count / sum(Count),
                                                                   RegimenMapping.Choice = factor(RegimenMapping.Choice, levels = c("Distinct", "Indistinct", "None"))) %>%
                                                            pivot_wider(names_from = RegimenMapping.Choice,
                                                                        values_from = c(Count, Proportion),
                                                                        names_sep = ".",
                                                                        names_expand = TRUE) %>%
                                                        ungroup()

          # Detailed report info: Matching grade
          Aux.Imputation.Details.MatchingGrade <- SystemicTherapyRegimenMapping.Imputation %>%
                                                      group_by(ICD10Code.Short, RegimenMapping.MatchGrade) %>%
                                                          summarize(Count = n()) %>%
                                                      group_by(ICD10Code.Short) %>%
                                                          mutate(Proportion = Count / sum(Count),
                                                                 RegimenMapping.MatchGrade = factor(RegimenMapping.MatchGrade, levels = c("MatchGrade1", "MatchGrade2", "MatchGrade3", "MatchGrade4", "MatchGrade5", "MatchGrade6", "NoMatch"))) %>%
                                                          arrange(RegimenMapping.MatchGrade, .by_group = TRUE) %>%
                                                          pivot_wider(names_from = RegimenMapping.MatchGrade,
                                                                      values_from = c(Count, Proportion),
                                                                      names_sep = ".",
                                                                      names_expand = TRUE) %>%
                                                      ungroup()

          # Column-bind both detailed reports
          Report.Imputation$SystemicTherapyRegimen$Imputation.Details <- Aux.Imputation.Details.MatchingSuccess %>%
                                                                              left_join(Aux.Imputation.Details.MatchingGrade, by = join_by(ICD10Code.Short)) %>%
                                                                              mutate(Count.Total = rowSums(pick(c(Count.Distinct, Count.Indistinct, Count.None)), na.rm = TRUE), .after = 1)


          Report.Imputation$SystemicTherapyRegimen$Imputation.Summary <- Report.Imputation$SystemicTherapyRegimen$Imputation.Details %>%
                                                                              summarize(across(starts_with("Count."), ~ sum(.x, na.rm = TRUE))) %>%
                                                                              mutate(across(starts_with("Count."), ~ .x / Count.Total, .names = "{str_replace(.col, '^Count.', 'Proportion.')}")) %>%
                                                                              select(-Proportion.Total)

          # Print message
          PrintSoloMessage(c(Success = paste0("SystemicTherapy$Regimen imputation: ", Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Count.Total, " / ", nrow(RDS$Staging),
                                              " values were missing. Imputed ", Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Count.Distinct, " / ",
                                              Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Count.Total, " (", FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.Distinct), ") missing values with ",
                                              FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.MatchGrade1), " match grade 1, ",
                                              FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.MatchGrade2), " match grade 2, ",
                                              FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.MatchGrade3), " match grade 3, ",
                                              FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.MatchGrade4), " match grade 4, ",
                                              FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.MatchGrade5), " match grade 5, ",
                                              FormatPercentage(Report.Imputation$SystemicTherapyRegimen$Imputation.Summary$Proportion.MatchGrade6), " match grade 6.")))

          # Isolate mapped Regimen values intended for imputation ahead of merging with original data
          RegimenImputationValues <- SystemicTherapyRegimenMapping.Imputation %>%
                                          mutate(Regimen.Imputation = case_when(!is.na(Regimen.Mapped) ~ "Imputed",
                                                                                is.na(Regimen.Mapped) ~ "Failed",
                                                                                .default = NA)) %>%
                                          rename(Regimen.Imputation.MatchGrade = "RegimenMapping.MatchGrade") %>%
                                          select(PatientID,
                                                 DiagnosisID,
                                                 SystemicTherapyID,
                                                 Regimen.Mapped,
                                                 Regimen.Imputation,
                                                 Regimen.Imputation.MatchGrade)

          # Perform imputation of 'Regimen'
          RDS$SystemicTherapy <- RDS$SystemicTherapy %>%
                                      left_join(RegimenImputationValues, by = join_by(PatientID, DiagnosisID, SystemicTherapyID)) %>%
                                      mutate(Regimen = case_when((is.na(Regimen) | Regimen == ".Ineligible") & !is.na(Regimen.Mapped) ~ Regimen.Mapped,
                                                                  .default = Regimen)) %>%
                                      select(-Regimen.Mapped)
      } else {

          # Let Report know
          Report.Imputation$SystemicTherapyRegimen$Imputation.Summary <- "Found no missing or ineligible values for 'Regimen' and skipped imputation."

          # Print message
          PrintSoloMessage(c(Info = "Found no missing or ineligible values for 'Regimen' and skipped imputation."))
      }
  }



#===============================================================================
#   STEP C)  Generate EDS$Events
#===============================================================================
#   1) Initiation
#   2) Loop through RDS tables and generate event data
#   3) Enhance data set with useful features
#-------------------------------------------------------------------------------

#--- Set up progress bar -------------------------------------------------------
  CountProgressItems <- 17
  ProgressBar <- progress_bar$new(format = "Generating diagnosis-related events [:bar] :percent in :elapsed  :spin",
                                  total = CountProgressItems, clear = FALSE, width = 100)
  try(ProgressBar$tick())
#-------------------------------------------------------------------------------


#-------------------------------------------------------------------------------
#   C1) Initiate EDS$Events, integrating patient-specific and initial diagnosis events
#-------------------------------------------------------------------------------

  # Initiation 1: Initial diagnosis event
  EDS$Events <- RDS$Patient %>%
                    right_join(RDS$Diagnosis, join_by(PatientID)) %>%
                    filter(IsReferenceEntry == TRUE) %>%
                    group_by(PatientID, DiagnosisID) %>%
                        mutate(EventType = "Point",
                               EventDate = DiagnosisDate,
                               EventDateEnd = NULL,      # For events of type "Period"
                               EventDateIsAdjusted = FALSE,      # In case event date is adjusted later for plausibility reasons
                               EventClass = "Diagnosis",
                               EventSubclass = "InitialDiagnosis",
                               EventSubclassRank = row_number(),
                               EventOrderSignificance = NULL) %>%
                        nest(EventDetails = c(ICD10Code,
                                              ICDOTopographyCode,
                                              ICDOMorphologyCode,
                                              Grading)) %>%
                        select(PatientID,
                               DateOfBirth,
                               DiagnosisID,
                               DiagnosisDate,
                               starts_with("Event"))
                        #--- Update PB ---
                        try(ProgressBar$tick())


  # Initiation 2: Last known vital status
  Events.LastVitalStatus <- RDS$Patient %>%
                                    right_join(RDS$Diagnosis, join_by(PatientID)) %>%
                                    filter(IsReferenceEntry == TRUE) %>%
                                    group_by(PatientID, DiagnosisID) %>%
                                        mutate(EventType = "Point",
                                               EventDate = LastVitalStatusDate,
                                               EventDateIsAdjusted = FALSE,
                                               EventClass = "General",
                                               EventSubclass = "LastVitalStatus",
                                               LastVitalStatus = if_else(is.na(LastVitalStatus), "Unknown", LastVitalStatus)) %>%
                                        nest(EventDetails = c(LastVitalStatus,
                                                              DeathCancerRelated,
                                                              CausesOfDeath)) %>%
                                    ungroup() %>%
                                    select(PatientID,
                                           DateOfBirth,
                                           DiagnosisID,
                                           DiagnosisDate,
                                           starts_with("Event"))
                                    #--- Update PB ---
                                    try(ProgressBar$tick())


  # Initiation 3: Row-bind data frames from Initiation 1 and 2
  EDS$Events <- EDS$Events %>%
                    bind_rows(Events.LastVitalStatus)

  try(ProgressBar$tick())


#-------------------------------------------------------------------------------
#   C2) Loop through RDS tables to generate event data
#-------------------------------------------------------------------------------

  EventData <- RDS[names(RDS) %in% c("Patient", "Diagnosis") == FALSE] %>%      # Deselect tables 'Patient' and 'Diagnosis' from RDS
                    imap(function(Table, tablename)
                         {
                            try(ProgressBar$tick())

                            GroupingFeature <- NULL
                            DateFeature <- NULL
                            EndDateFeature <- NULL
                            Val_EventType <- NA
                            Val_EventClass <- NA
                            Val_EventSubclass <- NA
                            EventDetailsFeatures <- NULL

                            if (tablename == "BioSampling")
                            {
                                GroupingFeature <- "PatientID"
                                DateFeature <- "BioSamplingDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnostics"
                                Val_EventSubclass <- "BioSampling"
                                EventDetailsFeatures <- c("Aliquot",
                                                          "Type",
                                                          "Status",
                                                          "Quantity",
                                                          "Unit",
                                                          "ProjectName")
                            }
                            if (tablename == "DiseaseStatus")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "DiseaseStatusDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnosis"
                                Val_EventSubclass <- "DiseaseStatus"
                                EventDetailsFeatures = c("GlobalStatus",
                                                         "PrimarySiteStatus",
                                                         "LymphnodalStatus",
                                                         "MetastasisStatus")
                            }
                            if (tablename == "GeneralCondition")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "GeneralConditionDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnostics"
                                Val_EventSubclass <- "GeneralCondition"
                                EventDetailsFeatures = c("ECOG")
                            }
                            if (tablename == "Histology")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "HistologyDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnostics"
                                Val_EventSubclass <- "Histology"
                                EventDetailsFeatures = c("ICDOMorphologyCode",
                                                         "ICDOMorphologyVersion",
                                                         "Grading",
                                                         "NumberLymphnodesExamined",
                                                         "NumberLymphnodesAffected",
                                                         "NumberSentinelLymphnodesExamined",
                                                         "NumberSentinelLymphnodesAffected")
                            }
                            if (tablename == "Metastasis")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "MetastasisDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnosis"
                                Val_EventSubclass <- "Metastasis"
                                EventDetailsFeatures = c("HasMetastasis",
                                                         "Localization")
                            }
                            if (tablename == "MolecularDiagnostics")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "MolecularDiagnosticsDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnostics"
                                Val_EventSubclass <- "MolecularDiagnostics"
                                EventDetailsFeatures = c("MolecularMarker",
                                                         "MolecularMarkerStatus",
                                                         "Documentation")
                            }
                            if (tablename == "OtherClassification")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "OtherClassificationDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnosis"
                                Val_EventSubclass <- "Staging"
                                EventDetailsFeatures = c("Classification",
                                                         "Class")
                            }
                            if (tablename == "RadiationTherapy")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "RadiationTherapyStartDate"
                                EndDateFeature <- "RadiationTherapyEndDate"
                                Val_EventType <- "Period"
                                Val_EventClass <- "Therapy"
                                Val_EventSubclass <- "RadiationTherapy"
                                EventDetailsFeatures = c("Intention",
                                                         "RelationToSurgery",
                                                         "ApplicationType",
                                                         "RadiationType",
                                                         "TargetArea",
                                                         "TargetAreaSide",
                                                         "TotalDose",
                                                         "TotalDoseUnit",
                                                         "SingleDailyDose",
                                                         "SingleDailyDoseUnit",
                                                         "Boost",
                                                         "EndReason",
                                                         "AdverseEventGrade",
                                                         "AdverseEventType",
                                                         "AdverseEventVersion")
                            }
                            if (tablename == "Staging")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "StagingDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnosis"
                                Val_EventSubclass <- "Staging"
                                EventDetailsFeatures = c("UICCStage",
                                                         "TNM.T.Prefix",
                                                         "TNM.T",
                                                         "TNM.N.Prefix",
                                                         "TNM.N",
                                                         "TNM.M.Prefix",
                                                         "TNM.M",
                                                         "TNM.mSymbol",
                                                         "TNM.rSymbol",
                                                         "TNM.ySymbol",
                                                         "TNMVersion",
                                                         "TNM.L",
                                                         "TNM.V",
                                                         "TNM.Pn",
                                                         "TNM.S")
                            }
                            if (tablename == "Surgery")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "SurgeryDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Therapy"
                                Val_EventSubclass <- "Surgery"
                                EventDetailsFeatures = c("Intention",
                                                         "OPSCode",
                                                         "OPSVersion",
                                                         "ResidualAssessmentLocal",
                                                         "ResidualAssessmentTotal",
                                                         "SurgeryComplicationsICD10",
                                                         "SurgeryComplicationsADT")
                            }
                            if (tablename == "SystemicTherapy")
                            {
                                GroupingFeature <- c("PatientID", "DiagnosisID")
                                DateFeature <- "SystemicTherapyStartDate"
                                EndDateFeature <- "SystemicTherapyEndDate"
                                Val_EventType <- "Period"
                                Val_EventClass <- "Therapy"
                                Val_EventSubclass <- "SystemicTherapy"
                                EventDetailsFeatures = c("Intention",
                                                         "RelationToSurgery",
                                                         "Type",
                                                         "IsChemotherapy",
                                                         "IsHormoneTherapy",
                                                         "IsImmunotherapy",
                                                         "IsBoneMarrowTransplant",
                                                         "IsObservantStrategy",
                                                         "Regimen",
                                                         "Substances",
                                                         "ATC",
                                                         "ATCVersion",
                                                         "CTCAEGrade",
                                                         "CTCAEType",
                                                         "CTCAEVersion")
                            }
                            if (tablename == "TherapyRecommendation")
                            {
                                GroupingFeature <- "PatientID"
                                DateFeature <- "TherapyRecommendationDate"
                                Val_EventType <- "Point"
                                Val_EventClass <- "Diagnosis"
                                Val_EventSubclass <- "TherapyRecommendation"
                                EventDetailsFeatures = c("Type",
                                                         "Deviation")
                            }

                            # Create table of events for every RDS table, incorporating values / features defined above
                            if (!(is.null(Table) | length(Table) == 0 | nrow(Table) == 0))
                            {
                                if (length(GroupingFeature) == 1) { TableEventData <- Table %>% group_by(PatientID) }
                                else { TableEventData <- Table %>% group_by(PatientID, DiagnosisID) }

                                TableEventData <- TableEventData %>%
                                                          arrange(!!sym(DateFeature), .by_group = TRUE) %>%
                                                          mutate(EventType = Val_EventType,
                                                                 EventDate = !!sym(DateFeature),
                                                                 EventDateIsAdjusted = FALSE,      # In case event date is adjusted later for plausibility reasons
                                                                 EventClass = Val_EventClass,
                                                                 EventSubclass = Val_EventSubclass,
                                                                 EventSubclassRank = row_number(),
                                                                 EventOrderSignificance = case_when(row_number() == 1 ~ paste("First", Val_EventSubclass),
                                                                                                    row_number() == n() ~ paste("Last", Val_EventSubclass),
                                                                                                    TRUE ~ NA_character_)) %>%
                                                          { if (!is.null(EndDateFeature))
                                                            { mutate(., EventDateEnd = !!sym(EndDateFeature), .after = EventDate) }      # For events of type "Period"
                                                            else {.}
                                                          } %>%
                                                          nest(EventDetails = all_of(EventDetailsFeatures)) %>%
                                                      ungroup() %>%
                                                      select(all_of(GroupingFeature),
                                                             starts_with("Event"))
                                return(TableEventData)
                            }

                            else { return(NULL) }

                         }) %>%
                    list_rbind()


#-------------------------------------------------------------------------------
#   C3) Consolidate Event data from RDS tables in one coherent table
#-------------------------------------------------------------------------------

  # Define order of events if they fall on the same date
  SubclassOrder <- c("BioSampling" = 1,
                     "Histology" = 2,
                     "MolecularDiagnostics" = 3,
                     "InitialDiagnosis" = 4,
                     "Staging" = 5,
                     "Metastasis" = 6,
                     "DiseaseStatus" = 7,
                     "GeneralCondition" = 8,
                     "TherapyRecommendation" = 9,
                     "Surgery" = 10,
                     "SystemicTherapy" = 11,
                     "RadiationTherapy" = 12,
                     "LastVitalStatus" = 13)

  EDS$Events <- EDS$Events %>%
                    bind_rows(EventData) %>%
                    mutate(SubclassOrder = SubclassOrder[EventSubclass]) %>%
                    group_by(PatientID) %>%
                        fill(DateOfBirth,
                             .direction = "downup") %>%
                    group_by(PatientID, DiagnosisID) %>%
                        filter(!is.na(EventDate)) %>%
                        arrange(EventDate, SubclassOrder, .by_group = TRUE) %>%
                        # Important adjustment!
                        mutate(FirstEventDate = min(EventDate, na.rm = TRUE),
                               LastEventDate = max(EventDate, na.rm = TRUE),
                               EventDateIsAdjusted = case_when(EventSubclass == "InitialDiagnosis" & EventDate > FirstEventDate ~ TRUE,
                                                               EventClass == "VitalStatus" & EventDate < LastEventDate ~ TRUE,
                                                               .default = FALSE),
                               EventDate = case_when(EventSubclass == "InitialDiagnosis" ~ FirstEventDate,
                                                     EventClass == "VitalStatus" ~ LastEventDate,
                                                     .default = EventDate),
                               InitialDiagnosisDate = FirstEventDate) %>%
                        arrange(EventDate, .by_group = TRUE) %>%      # Sort by date again after possible date adjustments
                        mutate(EventRank = row_number(),
                               EventDaysSinceDiagnosis = round(as.numeric(difftime(EventDate, InitialDiagnosisDate, units = "days")), digits = 1),
                               EventPatientAge = floor(lubridate::time_length(difftime(EventDate, DateOfBirth), unit = "years"))) %>%
                    group_by(PatientID, DiagnosisID, EventClass) %>%
                        mutate(EventClassRank = row_number()) %>%
                    select(PatientID,
                           DateOfBirth,
                           DiagnosisID,
                           InitialDiagnosisDate,
                           EventRank,
                           EventType,
                           EventDate,
                           EventDateEnd,
                           EventClass,
                           EventClassRank,
                           EventSubclass,
                           EventSubclassRank,
                           EventOrderSignificance,
                           EventDateIsAdjusted,
                           EventPatientAge,
                           EventDaysSinceDiagnosis,
                           EventDetails,
                           SubclassOrder) %>%
                    ungroup()
                    #--- Update PB ---
                    try(ProgressBar$tick())

  #--- Terminate PB ---
  try(ProgressBar$terminate())


  #Temporary
  # UnnestedEvents <- df_EDS_Events %>%
  #                       unnest(cols = c(EventDetails), keep_empty = TRUE)


#-------------------------------------------------------------------------------
#   C4) Enhance EDS$Events with engineered features (customizable through function argument / meta data)
#-------------------------------------------------------------------------------

#--- Set up progress bar -------------------------------------------------------
# CountProgressItems <- EDS$Events %>% select(PatientID, DiagnosisID) %>% n_distinct()
# ProgressBar <- progress_bar$new(format = "Engineering event data [:bar] :percent in :elapsed  :spin",
#                                 total = CountProgressItems, clear = FALSE, width= 100)
#-------------------------------------------------------------------------------



  # EDS$Events <- EDS$Events %>%
  #                   group_by(PatientID, DiagnosisID) %>%
  #                       unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
  #                       group_modify( ~ CreateEventFeatures(EventData = .x,
  #                                                           RuleSet = Settings$EventFeatures$RuleSet,
  #                                                           Profile = Settings$EventFeatures$Profile,
  #                                                           ProgressBarObject = ProgressBar))


#===============================================================================
# STEP D)  Generate EDS$DiseaseCourse
#===============================================================================


  # Auxiliary function
  AssignComparatorCodes <- function(ValueVector, FeatureName)
                           {
                               # Get value to comparator code matches from meta data
                               ComparatorCodeData <- dsCCPhos::FREDAModule.CCP$MetaData$Values %>%
                                                          filter(FeatureName.Refined == FeatureName) %>%
                                                          select(Value.Refined, ComparatorCode)

                               # Create named vector
                               ComparatorCodes <- set_names(ComparatorCodeData$ComparatorCode,
                                                            ComparatorCodeData$Value.Refined)

                               # Use named vector to transform original values into comparator codes
                               return(suppressWarnings(as.integer(ComparatorCodes[ValueVector])))
                           }


  ColumnNamesStaging <- EDS$Events %>%
                            filter(EventSubclass == "Staging") %>%
                            unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                            colnames()


  InitialDiseaseStatus <- EDS$Events %>%
                              filter(EventClass == "Therapy" | (EventSubclass == "Staging" & EventSubclassRank == 1)) %>%
                              unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                              mutate(HadTherapy = case_when(EventClass == "Therapy" ~ TRUE,
                                                            .default = NA)) %>%
                              group_by(PatientID, DiagnosisID) %>%
                                  fill(HadTherapy, .direction = "down") %>%
                                  mutate(HadTherapy = replace_na(HadTherapy, FALSE)) %>%
                              ungroup() %>%
                              filter(EventSubclass == "Staging") %>%
                              mutate(IsLikelyInitialStaging = (HadTherapy == FALSE & EventDaysSinceDiagnosis < Settings$CutoffValues$DaysDiagnosisToInitialStaging),
                                     PrimarySiteStatus_Initial = case_when(TNM.T == 0 ~ 0,
                                                                           .default = 1),
                                     LymphnodalStatus_Initial = case_when(str_starts(TNM.N, "0") ~ 0,
                                                                          .default = 1),
                                     MetastasisStatus_Initial = case_when(str_starts(TNM.M, "0") ~ 0,
                                                                          .default = 1)) %>%
                              select(all_of(ColumnNamesStaging),
                                     IsLikelyInitialStaging,
                                     PrimarySiteStatus_Initial,
                                     LymphnodalStatus_Initial,
                                     MetastasisStatus_Initial)


  ColumnNamesDiseaseStatus <- EDS$Events %>%
                                  filter(EventSubclass == "DiseaseStatus") %>%
                                  unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                                  colnames()


  EDS$DiseaseCourse <- EDS$Events %>%
                            filter(EventSubclass == "DiseaseStatus") %>%
                            unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                            bind_rows(InitialDiseaseStatus) %>%
                            mutate(PrimarySiteStatus.Comp = case_when(EventSubclass == "Staging" ~ PrimarySiteStatus_Initial,
                                                                      .default = AssignComparatorCodes(PrimarySiteStatus, "PrimarySiteStatus")),
                                   LymphnodalStatus.Comp = case_when(EventSubclass == "Staging" ~ LymphnodalStatus_Initial,
                                                                     .default = AssignComparatorCodes(LymphnodalStatus, "LymphnodalStatus")),
                                   MetastasisStatus.Comp = case_when(EventSubclass == "Staging" ~ MetastasisStatus_Initial,
                                                                     .default = AssignComparatorCodes(MetastasisStatus, "MetastasisStatus"))) %>%
                            group_by(PatientID, DiagnosisID) %>%
                                arrange(EventDate, SubclassOrder, .by_group = TRUE) %>%
                                mutate(PrimarySiteStatus.Diff = PrimarySiteStatus.Comp - lag(PrimarySiteStatus.Comp),
                                       LymphnodalStatus.Diff = LymphnodalStatus.Comp - lag(LymphnodalStatus.Comp),
                                       MetastasisStatus.Diff = MetastasisStatus.Comp - lag(MetastasisStatus.Comp)) %>%
                            ungroup() %>%
                            mutate(PrimarySiteChange = case_when(PrimarySiteStatus.Diff == 0 ~ "Stable",
                                                                 PrimarySiteStatus.Diff < 0 ~ "Regression",
                                                                 PrimarySiteStatus.Diff > 0 ~ "Progression",
                                                                 .default = "Unclear"),
                                   LymphnodalChange = case_when(LymphnodalStatus.Diff == 0 ~ "Stable",
                                                                LymphnodalStatus.Diff < 0 ~ "Regression",
                                                                LymphnodalStatus.Diff > 0 ~ "Progression",
                                                                .default = "Unclear"),
                                   MetastasisChange = case_when(MetastasisStatus.Diff == 0 ~ "Stable",
                                                                MetastasisStatus.Diff < 0 ~ "Regression",
                                                                MetastasisStatus.Diff > 0 ~ "Progression",
                                                                .default = "Unclear"),
                                   IsProgression = case_when(GlobalStatus %in% c("D", "P") ~ TRUE,
                                                             PrimarySiteStatus %in% c("rpT", "R") | LymphnodalStatus %in% c("pL", "L") | MetastasisStatus %in% c("pM", "M") ~ TRUE,
                                                             PrimarySiteChange == "Progression" | LymphnodalChange == "Progression" | MetastasisChange == "Progression" ~ TRUE,
                                                             .default = FALSE),
                                   IsContradiction = GlobalStatus %in% c("CR", "CRr") & IsProgression == TRUE,
                                   IsResponse = case_when(GlobalStatus %in% c("CR", "CRr", "PartRemission", "MinResp") ~ TRUE,
                                                          IsProgression == TRUE ~ FALSE,
                                                          IsContradiction == TRUE ~ NA,
                                                          is.na(GlobalStatus) & (PrimarySiteChange == "Regression" |
                                                                                 LymphnodalChange == "Regression" |
                                                                                 MetastasisChange == "Regression") ~ TRUE,
                                                          .default = FALSE),
                                   IsStableDisease = case_when(GlobalStatus == "NC" ~ TRUE,
                                                               (is.na(GlobalStatus) &
                                                                  (PrimarySiteChange == "Stable" & LymphnodalChange == "Stable" & MetastasisChange == "Stable")) ~ TRUE,
                                                               .default = FALSE),
                                   IsInRemission = case_when(GlobalStatus %in% c("CR", "CRr", "PartRemission") ~ TRUE,
                                                             is.na(GlobalStatus) & (PrimarySiteStatus == "N" & LymphnodalStatus == "N" & MetastasisStatus == "N") ~ TRUE,
                                                             .default = FALSE),
                                   IsNewRemission = case_when(IsInRemission == TRUE & (PrimarySiteChange == "Regression" | LymphnodalChange == "Regression" | MetastasisChange == "Regression") ~ TRUE,
                                                              .default = FALSE),
                                   IsStableRemission = case_when(IsInRemission == TRUE & (PrimarySiteChange == "Stable" & LymphnodalChange == "Stable" & MetastasisChange == "Stable") ~ TRUE,
                                                                 .default = FALSE)) %>%
                              filter(EventSubclass == "DiseaseStatus") %>%
                              select(all_of(ColumnNamesDiseaseStatus),
                                     PrimarySiteChange,
                                     LymphnodalChange,
                                     MetastasisChange,
                                     IsProgression,
                                     IsContradiction,
                                     IsResponse,
                                     IsStableDisease,
                                     IsInRemission,
                                     IsNewRemission,
                                     IsStableRemission)



#===============================================================================
# STEP E)  Generate EDS$Therapy
#===============================================================================

  # TO DO:
  # - Group therapies (same chemotherapy, adjuvant/neoadjuvant therapy, time-wise distance, etc)
  # - Classify into lines of therapy


  ColumnNamesTherapy <- EDS$Events %>%
                            filter(EventClass == "Therapy") %>%
                            unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                            colnames()

  EDS$Therapy <- EDS$Events %>%
                      filter(EventClass == "Therapy") %>%
                      unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                      mutate(IsTherapyOfInterest = if_all(all_of(names(Settings$TherapyOfInterest)), ~ .x == Settings$TherapyOfInterest[[cur_column()]]),
                             AssociatedTherapyID = EventClassRank,
                             AssociatedTherapyDate = EventDate) %>%
                      bind_rows(EDS$DiseaseCourse) %>%
                      group_by(PatientID, DiagnosisID) %>%
                          arrange(EventDate, SubclassOrder, .by_group = TRUE) %>%      # Sort again by EventDate and SubclassOrder
                          fill(AssociatedTherapyID, .direction = "down") %>%
                          fill(AssociatedTherapyDate, .direction = "down") %>%
                          mutate(TimeSinceTherapy = round(as.numeric(difftime(EventDate, AssociatedTherapyDate, units = "days")), digits = 1)) %>%
                      group_by(PatientID, DiagnosisID, AssociatedTherapyID) %>%
                          mutate(HasResponse = any(IsResponse, na.rm = TRUE),
                                 TimeToResponse = TimeSinceTherapy[which(IsResponse == TRUE)[1]],
                                 TimeToRemission = TimeSinceTherapy[which(IsInRemission == TRUE)[1]],
                                 TimeToRelapse = TimeSinceTherapy[which(IsProgression == TRUE)[1]]) %>%
                      ungroup() %>%
                      filter(EventClass == "Therapy") %>%
                      select(all_of(ColumnNamesTherapy),
                             IsTherapyOfInterest,
                             HasResponse,
                             TimeToResponse,
                             TimeToRemission,
                             TimeToRelapse)


  # TherapySummary <- EDS$Therapy %>%
  #                       summarize()


  # Features in EDS$Therapy

  # FirstTherapyType
  # FirstTherapyLatency   (Abstand Diagnose - FirstTherapy)



#===============================================================================
# STEP F)  Generate EDS$Diagnosis
#===============================================================================


  #--- Set up progress bar -------------------------------------------------------
  CountProgressItems <- EDS$Events %>% select(PatientID, DiagnosisID) %>% n_distinct()
  ProgressBar <- progress_bar$new(format = "Summarizing event data [:bar] :percent in :elapsed  :spin",
                                  total = CountProgressItems, clear = FALSE, width= 100)
  #-------------------------------------------------------------------------------

  # Summarize diagnosis-specific event data using dsCCPhos::SummarizeEventData()
  DiagnosisEventSummary <- EDS$Events %>%
                                unnest(cols = c(EventDetails), keep_empty = TRUE) %>%
                                group_by(PatientID, DiagnosisID) %>%
                                    group_modify(~ SummarizeEventData(EventData = .x,
                                                                      ProgressBarObject = ProgressBar)) %>%
                                ungroup()


  DiagnosisDataEnrichment <- RDS$Diagnosis %>%
                                    left_join(RDS$Staging, by = join_by(PatientID, DiagnosisID), relationship = "many-to-many") %>%
                                    group_by(DiagnosisID) %>%
                                        arrange(DiagnosisDate) %>%
                                        slice_head() %>%
                                    ungroup()
                                    # mutate(UICCStageCategory = case_match(UICCStage,
                                    #                                       c("0", "0is", "0a") ~ "0",
                                    #                                       c("I", "IA", "IA1", "IA2", "IA3", "IB", "IB1", "IB2", "IC", "IS") ~ "I",
                                    #                                       c("II", "IIA", "IIA1", "IIA2", "IIB", "IIC") ~ "II",
                                    #                                       c("III", "IIIA", "IIIB", "IIIC", "IIIC1", "IIIC2", "IIID") ~ "III",
                                    #                                       c("IV", "IVA", "IVB", "IVC") ~ "IV",
                                    #                                       .default = NA_character_),
                                    #        .after = UICCStage)
                                    #--- Update PB ---
                                    # try(ProgressBar$tick())


  EDS$Diagnosis <- DiagnosisDataEnrichment %>%
                        left_join(DiagnosisEventSummary, by = join_by(PatientID, DiagnosisID)) %>%
                        #filter(is.na(TimeDiagnosisToDeath) | TimeDiagnosisToDeath >= 0) %>%
                        ungroup()
                        #--- Update PB ---
                        # try(ProgressBar$tick())



  # Construct diagnosis-related endpoints for clinical outcome measures from event history
  #===============================================================================
  #
  #   - Overall survival (OS)
  #   -
  #   - Progression-free survival (PFS)
  #   - Disease-free survival (DFS)
  #
  #   - Overall response rate

  #   - Disease specific survival (Death from disease or from treatment)
  #      - TimeSurgeryToDeath
  #      - TimeLastTherapyToDeath
  #
  #   - TimeTherapyToProgression
  #   - TimeTherapyToDeath

  # df_DiagnosisSummary_Histology <- df_RDS_Histology %>%
  #                                       group_by(DiagnosisID) %>%
  #                                       summarize(CountSubdiagnoses = n_distinct(SubDiagnosisID),
  #                                                 CountHistologyReports = n_distinct(HistologyID))
  #
  #
  # df_EDS_Diagnoses <- df_RDS_Diagnosis %>%
  #                         left_join(df_DiagnosisSummary_Histology, by = join_by(DiagnosisID))
  #
  #

  #===============================================================================
  # STEP F)  Generate EDS$Patients
  #===============================================================================

  #--- Set up progress bar -------------------------------------------------------
  CountProgressItems <- 3
  ProgressBar <- progress_bar$new(format = "Composing patient-specific data [:bar] :percent in :elapsed  :spin",
                                  total = CountProgressItems, clear = FALSE, width = 100)
  try(ProgressBar$tick())
  #-------------------------------------------------------------------------------


  df_Aux_PatientSummary_Diagnosis <- RDS$Diagnosis %>%
                                          group_by(PatientID) %>%
                                              summarize(CountDiagnoses = n_distinct(DiagnosisID)) %>%
                                          ungroup()
                                          #--- Update PB ---
                                          try(ProgressBar$tick())


  EDS$Patient <- RDS$Patient %>%
                      left_join(df_Aux_PatientSummary_Diagnosis, by = join_by(PatientID))
                      #--- Update PB ---
                      try(ProgressBar$tick())

  #--- Terminate PB ---
  try(ProgressBar$terminate())



#===============================================================================
# Final modifications
#===============================================================================

  # Unnest Column 'EventDetails' in EDS$Events
  EDS$Events <- EDS$Events %>%
                    unnest(cols = c(EventDetails), keep_empty = TRUE)


  # Conversion of EDS tables from tibble to data.frame, because DataSHIELD can handle data.frames better
  EDS <- EDS %>%
              map(\(Table) as.data.frame(Table))



#===============================================================================
# Compile content of main 'Report' object
#===============================================================================

  Report <- list(Settings = NULL,      # TO DO: Report chosen settings
                 Process = Report.Process,
                 Log = Report.Log,
                 Imputation = Report.Imputation)



  Messages$CheckEnrichmentCompletion <- "green"
  Messages$FinalMessage <- "Enrichment performed successfully!"

  # },
  #
  # # In case of occurring warning:
  # #===============================================================================
  # warning = function(w)
  #           {
  #               Messages$CheckEnrichmentCompletion <- "yellow"
  #               Messages$FinalMessage <- paste0("Completed Enrichment with following warning: \n", w)
  #           },
  #
  # # In case of occurring error:
  # #===============================================================================
  # error = function(e)
  #         {
  #             Messages$CheckEnrichmentCompletion <- "red"
  #             Messages$FinalMessage <- paste0("An error occured: \n", e)
  #         },
  #
  # #===============================================================================
  # # RETURN STATEMENT
  # #===============================================================================
  # finally =
  # {
  #   # Return the Enriched Data Set (EDS), an Enrichment Report (defined above) and Messages
    return(list(EnrichedDataSet = EDS,
                Report = Report,
                Messages = Messages))
  # })

}


