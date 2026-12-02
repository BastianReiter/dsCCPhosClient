
library(dplyr)
library(usethis)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Meta Data transported from dsCCPhos package
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

FREDAModule.CCP <- dsCCPhos::FREDAModule.CCP
Set.DiagnosisAssociation <- dsCCPhos::Set.DiagnosisAssociation
Set.DiagnosisRedundancy <- dsCCPhos::Set.DiagnosisRedundancy


Meta.ADS <- dsCCPhos::Meta.ADS

# Add feature to 'Meta.ADS' indicating if a feature should be part of an "order list" that can be passed to dsFredaClient::GetExplorationData()
Meta.ADS <- Meta.ADS %>%
                mutate(ExploreRoutinely = case_when(TableName == "Events" & FeatureName %in% c("EventClass",
                                                                                               "EventSubclass") ~ TRUE,
                                                    TableName == "Diagnosis" & FeatureName %in% c("ICD10Code",
                                                                                                  "ICDOTopographyCode",
                                                                                                  "LocalizationSide",
                                                                                                  "ICDOMorphologyCode",
                                                                                                  "Grading",
                                                                                                  "UICCStage",
                                                                                                  "UICCStageCategory",
                                                                                                  "TNM.T",
                                                                                                  "TNM.N",
                                                                                                  "TNM.M",
                                                                                                  "PatientAgeAtDiagnosis",
                                                                                                  "TimeDiagnosisToDeath",
                                                                                                  "TimeFollowUp") ~ TRUE,
                                                    TableName == "Patient" & FeatureName %in% c("Sex",
                                                                                                "LastVitalStatus",
                                                                                                "CausesOfDeath",
                                                                                                "CountDiagnoses") ~ TRUE,
                                                    .default = FALSE))

usethis::use_data(FREDAModule.CCP, overwrite = TRUE)
usethis::use_data(Set.DiagnosisAssociation, overwrite = TRUE)
usethis::use_data(Set.DiagnosisRedundancy, overwrite = TRUE)
usethis::use_data(Meta.ADS, overwrite = TRUE)




#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Meta Data: Define server requirements that are checked before running of CCPhos functions
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Set.ServerRequirements <- list(#--- Data frame containing names of required packages ---
                                RequiredPackages = tribble(~PackageName,
                                                           "dsBase",
                                                           "dsFreda",
                                                           "dsCCPhos"),
                                #--- Data frame containing names and types of required functions ---
                                RequiredFunctions = tribble(~FunctionName, ~FunctionType,
                                                            "GetReportingObjectDS", "aggregate",
                                                            "RefineDataDS", "assign",
                                                            "EnrichDataDS", "assign"))

# Save data in .rda-file and make it part of package
usethis::use_data(Set.ServerRequirements, overwrite = TRUE)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Template data frame: Server specifications
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Initiate tibble that holds credentials of participating servers
ServerSpecifications <- tibble(ServerName = character(),
                               URL = character(),
                               ProjectName = character(),
                               Token = character())

# Add site "Sissy"
ServerSpecifications <- add_row(ServerSpecifications,
                                ServerName = "Sissi",
                                URL = "https://Sissi/",
                                ProjectName = "Project",
                                Token = "1234567890")

# Save data in .rda-file and make it part of package
use_data(ServerSpecifications, overwrite = TRUE)

