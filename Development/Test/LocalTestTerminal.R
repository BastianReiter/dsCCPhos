
library(dplyr)
library(dsFreda)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load CCP test data as Source data set
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#SourceDataSet <- readRDS(file = "./Development/Data/RealData/CCPRealData_Frankfurt.rds")
#OldTestData <- readRDS(file = "./Development/Data/TestData/OldTestData/CCPTestData.rds")
#CCP.SourceDataSet <- readRDS(file = "./Development/Data/TestData/CCPTestData.rds")
#SourceDataSet <- readRDS(file = "./Development/Data/TestData/CCPTestData_WithMissingTables.rds")


# names(SourceDataSet) <- c("patient",
#                        "diagnosis",
#                        "progress",
#                        "histology",
#                        "metastasis",
#                        "tnm",
#                        "system-therapy",
#                        "surgery",
#                        "radiation-therapy",
#                        "molecular-marker",
#                        "sample")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Rename tables of SourceDataSet (the names are also changed when tables are being loaded into R server sessions)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# vc_Lookup <- dsCCPhos::Meta.Tables$TableName.Refined
# names(vc_Lookup) <- dsCCPhos::Meta.Tables$TableName.Source
#
# names(CCP.SourceDataSet) <- sapply(names(CCP.SourceDataSet),
#                             function(TableName) { vc_Lookup[TableName] })


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Perform preparatory operations prior to Refinement
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# SDSPreparation <- PrepareSourceDataDS(SourceDataSetName.S = "CCP.SourceDataSet",
#                                    Module.S = "CCP",
#                                    RunFuzzyStringMatching.S = FALSE,
#                                    RecodeFeatureNames.S = TRUE)
#
# CCP.SourceDataSet <- SDSPreparation$SourceDataSet


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check Tables for existence and completeness
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# SDSTableCheck <- dsFreda::GetDataSetCheckDS(DataSetName.S = "CCP.SourceDataSet",
#                                             Module.S = "CCP",
#                                             Stage.S = "Source")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Validate Source Data Set
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# SDSValidationReport <- GetSDSValidationReportDS("CCP.SourceDataSet")

# summary(SDSValidationReport$SDS_BioSampling)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# OPTIONAL: Draw sample from Source Data Set
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# CCP.SourceDataSet <- DrawSampleDS(SourceDataSetName.S = "CCP.SourceDataSet",
#                                SampleSize.S = 1000)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load CCP test data as Source data set
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

CCP.SourceDataSet <- readRDS("../Data/CCP/CCPTestData2026.rds")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Refine data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
RefinementOutput <- dsFreda::RefineDataDS(SourceDataSetName.S = "CCP.SourceDataSet",
                                          FREDAModulePointer.S = "dsCCPhos::FREDAModule.CCP")

CCP.RefinedDataSet <- RefinementOutput$DataSet


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Enrich data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

EnrichmentOutput <- CCP.EnrichDataDS(RefinedDataSetName.S = "CCP.RefinedDataSet")

EDS <- EnrichmentOutput$EnrichedDataSet

EDSTableCheck <- GetDataSetCheckDS(DataSetName.S = "EDS",
                                   Module.S = "CCP",
                                   Stage.S = "Enriched")



# saveRDS(EDS, file = "TestEDS.rds")


EDS.Patient <- EDS$Patient
EDS.Diagnosis <- EDS$Diagnosis


EDS.Patient <- EDS_Patient %>%
                    filter(CountDiagnoses == 1)


Analysis <- JoinTablesDS(TableNameA.S = "EDS.Patient",
                         TableNameB.S = "EDS.Diagnosis",
                         ByStatement.S = "PatientID")

#
#
# SampleStatistics <- GetSampleStatisticsDS(TableName.S = "EDS$Patients",
#                                           FeatureName.S = "LastVitalStatus")
# SampleStatistics$Statistics





EDS <- readRDS("CCP_EDS.rds")


