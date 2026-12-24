
library(dplyr)
library(readxl)
library(usethis)


#===============================================================================
# Read in FREDA Module data from xlsx-file
#===============================================================================

FREDAModule.CCP <- Freda::MakeFREDAModule(ExcelFilePath = file.path(".", "Development", "Data", "ModuleData", "FREDAModule_CCP.xlsx"))

# Save data in .rda-file and make it part of package
usethis::use_data(FREDAModule.CCP, overwrite = TRUE)


#===============================================================================
# Add EligibleValueSets for EDS tables
#===============================================================================

# Extract table and feature names from EDS tables
Meta.EDS <- EDS %>%
              imap(\(Table, tablename) tibble(TableName = tablename,
                                              FeatureName = names(Table),
                                              FeatureType = sapply(Table, class))) %>%
              list_rbind()

# Get eligible values and labels from RDS features
RDSValues <- dsCCPhos::FREDAModule.CCP$MetaData$Values %>%
                  select(FeatureName.Refined,
                         Value.Refined,
                         Label.Refined) %>%
                  rename(c("FeatureName" = "FeatureName.Refined",
                           "Value" = "Value.Refined",
                           "Label" = "Label.Refined")) %>%
                  mutate(HasEligibleValueSet = TRUE,
                         FeatureIsFromRDS = TRUE)

# Attach eligible values and labels to EDS features
Meta.EDS <- Meta.EDS %>%
                left_join(RDSValues,
                          by = join_by(FeatureName),
                          relationship = "many-to-many") %>%
                distinct()

# Save data in .rda-file and make it part of package
usethis::use_data(Meta.EDS, overwrite = TRUE)


# EDSValues.NotFromRDS <- EDSValues %>%
#                             filter(is.na(FeatureIsFromRDS)) %>%
#                             mutate(GetsValueSet = case_when(Table == "Events" & FeatureName %in% c("EventType",
#                                                                                                    "EventClass",
#                                                                                                    "EventSubclass") ~ TRUE,
#                                                             Table == "DiseaseCourse" & FeatureName %in% c("EventTyoe",
#                                                                                                           "EventClass",
#                                                                                                           "EventSubclass",
#                                                                                                           )))


#===============================================================================
# Read in Enrichment Settings Data from xlsx-file
#===============================================================================

ExcelFilePath <- "./Development/Data/ModuleData/EnrichmentSettings.xlsx"

Sheetnames <- c("Proc.EventFeatures",
                "Set.DiagnosisAssociation")

for (sheetname in Sheetnames)
{
    Table <- read_excel(path = ExcelFilePath,
                        sheet = sheetname,
                        skip = 2,
                        col_types = "text")

    ColumnTypes <- read_excel(path = ExcelFilePath,
                              sheet = sheetname,
                              range = cell_rows(2),
                              col_names = colnames(Table)) %>%
                      tidyr::pivot_longer(everything(),
                             names_to = "Column",
                             values_to = "Type")

    if (nrow(ColumnTypes) > 0)
    {
        for (i in 1:nrow(ColumnTypes))
        {
            Table <- Table %>%
                          mutate(across(all_of(ColumnTypes$Column[i]),
                                        ~ dsFreda::FormatData(.x, ColumnTypes$Type[i])))
        }
    }

    assign(x = sheetname,
           value = Table)

    # Save data in .rda-file and make it part of the package
    do.call(usethis::use_data, list(as.name(sheetname), overwrite = TRUE))
}


#===============================================================================
# Resource data from TinkerLab
#===============================================================================


Res.ATCCoding <- TinkerLab::Res.ATCCoding %>%
                      rename(ATCCode = "Code")


Res.CancerGrouping <- TinkerLab::Res.CancerGrouping

# Save data in .rda-file and make it part of package
usethis::use_data(Res.CancerGrouping, overwrite = TRUE)


Res.ICDOMorphology <- TinkerLab::Res.ICDOMorphology

usethis::use_data(Res.ICDOMorphology, overwrite = TRUE)



Res.SystemicTherapy.Regimens <- TinkerLab::Res.SystemicTherapy.Regimens %>%
                                    mutate(Substances = pmap(pick(starts_with("Substance")),
                                                             ~ unname(c(...)) %>% discard(is.na) %>% sort()),      # Put values of Substance columns in vectors and sort them alphabetically
                                           .after = Regimen) %>%
                                    select(-matches("^Substance[0-9]$")) %>%
                                    mutate(Substances.String = map_chr(Substances, ~ paste(.x, collapse = "*&*")),
                                           .after = Substances)

usethis::use_data(Res.SystemicTherapy.Regimens, overwrite = TRUE)



#===============================================================================
# CCPhos Privacy Settings
#===============================================================================

Set.Privacy <- list(Profile = "loose",     # Optional: 'strict', 'loose'
                    NThreshold = 5)

# Save data in .rda-file and make it part of package
usethis::use_data(Set.Privacy, overwrite = TRUE)
