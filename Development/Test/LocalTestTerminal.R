
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   - Virtual DataSHIELD infrastructure for testing purposes -
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Install newest base DataSHIELD packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# devtools::install_github(repo = "datashield/dsBase")
# devtools::install_github(repo = "datashield/dsBaseClient")

# Install own DataSHIELD packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# devtools::install_github(repo = "BastianReiter/dsFreda")
# devtools::install_github(repo = "BastianReiter/dsFredaClient")
# devtools::install_github(repo = "BastianReiter/dsCCPhos")
# devtools::install_github(repo = "BastianReiter/dsCCPhosClient")
# devtools::install_github(repo = "BastianReiter/CCPhosApp")

# Install additional Datashield-packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# install.packages("dsTidyverse")
# install.packages("dsTidyverseClient")
#
# devtools::install_github("tombisho/dsSynthetic", dependencies = TRUE)
# devtools::install_github("tombisho/dsSyntheticClient", dependencies = TRUE)
#
# devtools::install_github("neelsoumya/dsSurvival")
# devtools::install_github("neelsoumya/dsSurvivalClient")



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load required packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

library(dsFredaClient)
library(dsTidyverseClient)
library(dsBaseClient)
library(resourcer)

# Print DataSHIELD errors right away
options(datashield.errors.print = TRUE)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Establish Connections to virtual servers using dsCCPhosClient::ConnectToVirtualCCP()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#TestData <- readRDS("../dsCCPhos/Development/Data/RealData/CCPRealData_Frankfurt.rds")
TestData <- readRDS("../Data/CCP/CCPTestData2026.rds")

# Definition of test resource, exemplary with local csv-file
# TestResource <- resourcer::newResource(name = "TestResource",
#                                        #url = "file://./Development/Test/DummyData.csv",
#                                        url = "file://localhost/C:/Users/Basti/ARBEIT Lokal/dsCCPhosClient/Development/Test/DummyData.csv",
#                                        format = "csv")


# Using test data from servers
# TestDataReal <- readRDS("../dsFreda/Development/Test/ServersTestData.rds") %>% purrr::pluck("Berlin")
# TableNameLookup <- dsCCPhos::FREDAModule.CCP$MetaData$Tables %>% select(TableName.Refined, TableName.Source) %>% tibble::deframe()
# names(TestDataReal) <- TableNameLookup[names(TestDataReal)]
#
# TestDataReal <- TestDataReal %>%
#                     imap(function(Table, tablename)
#                          {
#                             # Create named vector to look up matching feature names in meta data ('OldName' = 'NewName')
#                             Lookup <- dsCCPhos::FREDAModule.CCP$MetaData$Features %>% filter(TableName.Source == tablename) %>% pull(FeatureName.Refined)
#                             names(Lookup) <- dsCCPhos::FREDAModule.CCP$MetaData$Features %>% filter(TableName.Source == tablename) %>% pull(FeatureName.Source)
#
#                             if (length(Table) > 0)
#                             {
#                                 # Rename feature names according to look-up vector
#                                 return(Table %>% rename(any_of(Lookup)))      # Returns a tibble
#
#                             } else {
#
#                                 # Create empty data.frame with pre-defined column names
#                                 EmptyTable <- data.frame(matrix(nrow = 0,
#                                                                 ncol = length(names(Lookup)))) %>%
#                                                   setNames(names(Lookup)) %>%
#                                                   mutate(across(everything(), ~ as.character(.x)))
#
#                                 return(EmptyTable)
#                             }
#                          })


CCPConnections <- dsCCPhosClient::ConnectToVirtualCCP(CCPData = TestData,
                                                      NumberOfServers = 3,
                                                      NumberOfPatientsPerServer = 2500,
                                                      AddedDsPackages = c("dsFreda",
                                                                          "dsTidyverse"))
                                      #Resources = list(TestResource = TestResource))


#Preprocessing <- dsCCPhosClient::CCP.PreprocessingQuickRun()


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check server requirements using dsCCPhosClient::CheckServerRequirements()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

CheckServerRequirements()


# datashield.pkg_status(conns = CCPConnections)
# datashield.method_status(conns = CCPConnections)
# datashield.methods(conns = CCPConnections, type = "assign")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load Source Data Set (SDS) from Opal data base to R sessions on servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

CCP.LoadSourceDataSet(ServerSpecifications = NULL)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check SDS tables for existence and completeness
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SDSTableCheck <- ds.GetDataSetCheck(DataSetName = "CCP.SourceDataSet",
                                    FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                    Stage = "Source")

View(SDSTableCheck$TableStatus)

View(SDSTableCheck$TableRowCounts$Diagnosis)
View(SDSTableCheck$FeatureExistence$Diagnosis)
View(SDSTableCheck$FeatureTypes$Diagnosis)
View(SDSTableCheck$NonMissingValueRates$Diagnosis)

SDSTableCheck$TableStatus



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Validate SDS data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# SDSValidationReports <- ds.GetSDSValidationReport()

# ValidationSummaries <- SDSValidationReports %>%
#                             map(function(Server)
#                                 {
#                                     map()
#                                 })summary(report))


# ValidationReportTables <- ValidationSummaries %>%
#                               map(\(summary) as.data.frame(summary, check.names = FALSE))



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Optionally: Draw random sample from Source Data Set on servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ds.CCP.DrawSample(SourceDataSetName = "CCP.SourceDataSet",
                  SampleSize = 2000,
                  SampleName = "SDSSample")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Transform Source Data Set (SDS) into Refined Data Set (RDS)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Transform Source Data Set (SDS) into Refined Data Set (RDS) (using default settings)
dsFredaClient::ds.RefineData(SourceDataSetName = "CCP.SourceDataSet",
                             FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                             OutputName = "CCP.RefinementOutput")

RDSTableCheck <- ds.GetDataSetCheck(DataSetName = "CCP.RefinedDataSet",
                                    FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                    Stage = "Refined")

# Get Refinement report
RefinementReport <- ds.GetRefinementReport(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP")

# RefinementReport <- readRDS("PreprocessingReports_20260616.rds") %>%
#                       purrr::pluck("Reports", "RefinementReport")


dsFredaGUI::ds.Widget.RefinementReport(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                       RefinementReport = RefinementReport)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Transform Refined Data Set (RDS) into Enriched Data Set (EDS)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Run ds.EnrichData
ds.CCP.EnrichData(RefinedDataSetName = "CCP.RefinedDataSet",
                   MetaDataKey = "26e007815c68f4b3dbb5f9c0c218eb505a3ea1c485e96659",
                   OutputName = "CCP.EnrichmentOutput")

EDSTableCheck <- ds.GetDataSetCheck(DataSetName = "CCP.EnrichedDataSet",
                                    FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                    Stage = "Enriched")


FredaGUI::Widget.DataSetCheck(SDSCheckData = SDSTableCheck,
                              RDSCheckData = RDSTableCheck)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Get overview of objects in server workspaces
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# - Using dsCCPhosClient::GetServerWorkspaceInfo() and dsCCPhosClient::ds.GetObjectMetaData()
#-------------------------------------------------------------------------------

# Collect comprehensive information about all workspace objects
ServerWorkspaceInfo <- GetServerWorkspaceInfo()

# Overview of all objects in server R sessions
View(ServerWorkspaceInfo$Overview$All)

# Detailed meta data of a particular object (also part of ServerWorkspaceInfo)
ObjectMetaData <- ds.GetObjectMetaData(ObjectName = "RDS_Patient")

# Explore Object meta data: Structural overview
View(ObjectMetaData$ServerA$Structure)

# Get type of feature 'PatientID'
ObjectMetaData$FirstEligible$DataTypes["PatientID"]



Exploration <-dsFredaClient::GetExplorationData(OrderList = list(CCP.EDS.Diagnosis = c("ICD10Code",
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
                                                                                       "TimeFollowUp"),
                                                                 CCP.EDS.Patient = c("Sex",
                                                                                     "LastVitalStatus",
                                                                                     "CausesOfDeath",
                                                                                     "CountDiagnoses")))


Proc <- Widget.ServerExplorer(ServerWorkspaceInfo = ServerWorkspaceInfo,
                              ExplorationData = Exploration,
                              EnableLiveConnection = TRUE,
                              RunAutonomously = TRUE,
                              UseVirtualConnections = FALSE)

FredaGUI::Widget.ServerExplorer()


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Process EDS tables
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Messages <- ds.JoinTables(TableNameA = "CCP.EDS.Patient",
                          TableNameB = "CCP.EDS.Diagnosis",
                          ByStatement = "PatientID",
                          OutputName = "AnalysisData")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Data Exploration
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

CohortDescription <- ds.GetCohortDescription(DataSetName = "CCP.EnrichedDataSet",
                                             Stage = "Enriched")





ICD10 <- dsFredaClient::ds.GetFrequencyTable(TableName = "CCP.EDS.Diagnosis",
                              FeatureName = "ICD10Code",
                              MaxNumberCategories = 100)













# Transform data into display-friendly time series tables using auxiliary function 'DisplayTimeSeries()'
PatientCount.TimeSeries <- DisplayTimeSeries(TimeSeriesData = CohortDescription$CohortSize_OverTime,
                                             TimePointFeature = "DiagnosisYear",
                                             ValueFeature = "PatientCount",
                                             GroupingFeature = "Server",
                                             IncludeMissingTimePoints = TRUE)


Plot <- CohortDescription$CohortSize_OverTime %>%
            filter(Server == "All") %>%
            MakeColumnPlot(XFeature = DiagnosisYear,
                           YFeature = PatientCount,
                           GroupingFeature = "Server")


Plot <- CohortDescription$GenderDistribution %>%
            filter(Server != "All") %>%
            MakeColumnPlot(XFeature = Gender,
                           YFeature = N,
                           GroupingFeature = Server)

Plot <- CohortDescription$AgeDistribution %>%
            filter(Server != "All") %>%
            MakeColumnPlot(XFeature = AgeGroup,
                           YFeature = N,
                           GroupingFeature = Server)



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Perform exemplary analyses
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


TestCrossTab <- ds.GetCrossTab(TableName = "CCP.EDS.Patient",
                       FeatureNames = c("Sex", "LastVitalStatus"),
                       RemoveNA = TRUE)









ds.MutateTable(TableName = "EDS.Diagnosis",
               MutateExpression = "UICCStageClassification = case_when(str_starts(TNM.T, '3') ~ 'III', .default = '<NA>')",
               OutputName = "TestUICC")


ds.names("TestUICC")


Test <- dsBaseClient::ds.corTest(x = "AnalysisDataSet$PatientAgeAtDiagnosis",
                                 y = "AnalysisDataSet$TimeDiagnosisToDeath")


Test <- dsBaseClient::ds.glm()





Test <- ds.GetTTEModel(TableName = "AnalysisDataSet",
                       TimeFeature = "TimeFollowUp",
                       EventFeature = "IsDocumentedDeceased",
                       ModelType = "survfit",
                       CovariateA = "UICCStageCategory",
                       #CovariateB = "UICCStageCategory",
                       MinFollowUpTime = 20)

library(ggplot2)
library(ggsurvfit)

Test$ServerC %>%
    ggsurvfit()


Test <- ds.GetFeatureInfo(TableName = "AnalysisDataSet",
                          FeatureName = "TNM_T")

Test <- ds.GetSampleStatistics(TableName = "AnalysisDataSet",
                               MetricFeatureName = "PatientAgeAtDiagnosis")

Test <- ds.GetFrequencyTable(TableName = "EDS_Diagnosis",
                             FeatureName = "TNM_T",
                             MaxNumberCategories = 20)

RelativeFrequencies <- Test$RelativeFrequencies %>%
                            mutate(across(-Server, ~ paste0("(", round(.x * 100, 0), "%)")))

TableData <- Test$AbsoluteFrequencies %>%
                  mutate(across(everything(), as.character)) %>%
                  bind_rows(RelativeFrequencies) %>%
                  group_by(Server) %>%
                      summarize(across(everything(), ~ paste0(.x, collapse = "  ")))


library(ggplot2)

PlotData <- Test$AbsoluteFrequencies %>%
                pivot_longer(cols = -Server,
                             names_to = "Value",
                             values_to = "AbsoluteFrequency") %>%
                filter(Server != "All")

Plot <- ggplot(data = as.data.frame(PlotData),
               mapping = aes(fill = Server,
                             x = Value,
                             y = AbsoluteFrequency)) +
            geom_bar(position = "stack",
                     stat = "identity")

Plot <- MakeColumnPlot(DataFrame = PlotData,
                       XFeature = Value,
                       YFeature = AbsoluteFrequency,
                       GroupingFeature = Server)



Test <- ExploreFeature(TableName = "AnalysisDataSet",
                       FeatureName = "TimeDiagnosisToDeath")




ds.GetObjectMetaData(ObjectName = "EnrichmentOutput")


ds.mean(x = "EDS_Patients$PatientAgeAtDiagnosis",
        datasources = CCPConnections)


MetaData_EDS_Patients <- ds.GetObjectMetaData(ObjectName = "EDS_Patients")

View(MetaData_EDS_Patients$ServerA$ContentOverview)


SampleStatistics <- ds.GetSampleStatistics(TableName = "EDS_Patients",
                                           MetricFeatureName = "PatientAgeAtDiagnosis")


TestPlot <- MakeBoxPlot(SampleStatistics = SampleStatistics,
                        AxisTitle_y = "Patient age at diagnosis",
                        FillPalette = c("All" = Freda::FredaColors$MediumGrey,
                                        "ServerA" = Freda::FredaColors$Primary,
                                        "ServerB" = Freda::FredaColors$Secondary,
                                        "ServerC" = Freda::FredaColors$Tertiary))

TestPlot


# dsSurvivalClient::ds.Surv(time = "EDS_Patients$TimeFollowUp",
#                           event = "EDS_Patients$IsDocumentedDeceased",
#                           objectname = "TestSurv",
#                           datasources = CCPConnections)
#
# dsSurvivalClient::ds.survfit(formula = 'TestSurv',
#                              object = "TestSurvfit")


#===============================================================================
# TEST dsSurvival (Xavier Escriba)
#===============================================================================


# perform conversion of data
ds.asNumeric(x.name = "AnalysisData$IsDocumentedDeceased",
             newobj = "EVENT",
             datasources = CCPConnections)

ds.asNumeric(x.name = "AnalysisData$TimeFollowUp",
             newobj = "SURVTIME",
             datasources = CCPConnections)


# ds.asFactor(input.var.name = "D$time.id",
#             newobj = "TID",
#             datasources = CCPConnections)

ds.log(x = "AnalysisData$TimeFollowUp",
       newobj = "log.surv",
       datasources = CCPConnections)


# ds.asNumeric(x.name = "D$starttime",
#              newobj = "STARTTIME",
#              datasources = CCPConnections)
#
# ds.asNumeric(x.name = "D$endtime",
#              newobj = "ENDTIME",
#              datasources = CCPConnections)



Test <- ds.GetTTEModel(TableName = "AnalysisDataSet",
                       TimeFeature = "TimeFollowUp",
                       EventFeature = "IsDocumentedDeceased",
                       ModelType = "survfit",
                       CovariateA = "UICCStageCategory",
                       #CovariateB = "UICCStageCategory",
                       MinFollowUpTime = 20)


# Not working! Can not find object 'EVENT' (-> Evaluation bug?)
dsSurvivalClient::ds.Surv(time='EVENT',
                          event = 'SURVTIME',
                          objectname='TestSurv',
                          type='right')

# Using own function as workaround to create Surv() object on servers
ds.CreateSurvObject(TableName = "AnalysisData",
                    TimeFeature = "TimeFollowUp",
                    EventFeature = "IsDocumentedDeceased",
                    MinFollowUpTime = 20,
                    OutputName = "SurvObject")

CCPhosApp::Widget.ServerExplorer()

# build Cox model
coxph_model_full <- dsSurvivalClient::ds.coxph.SLMA(formula = 'SurvObject~AnalysisData$UICCStageCategory')



dsSurvivalClient::ds.coxphSLMAassign(formula = 'surv_object~D$age+D$female',
                                     objectname = 'coxph_serverside')

dsSurvivalClient::ds.cox.zphSLMA(fit = 'coxph_serverside')

dsSurvivalClient::ds.coxphSummary(x = 'coxph_serverside')


# meta-analyze hazard ratios
input_logHR = c(coxph_model_full$server1$coefficients[1,2],
                coxph_model_full$server2$coefficients[1,2],
                coxph_model_full$server3$coefficients[1,2])

input_se    = c(coxph_model_full$server1$coefficients[1,3],
                coxph_model_full$server2$coefficients[1,3],
                coxph_model_full$server3$coefficients[1,3])

meta_model <- metafor::rma(input_logHR, sei = input_se, method = 'REML')


# forest plot
metafor::forest.rma(x = meta_model, digits = 4)


# plot survival curves
dsSurvivalClient::ds.survfit(formula='surv_object~1', objectname='survfit_object')
dsSurvivalClient::ds.plotsurvfit(formula = 'survfit_object')

# better looking survival curves using ggplot (courtesy Xavier Escriba Montagut)
res <- dsSurvivalClient::ds.plotsurvfit(formula = 'survfit_object', ggplot = TRUE)
(res[[1]] | res[[2]] | res[[3]])

########################
# get life table
res <- dsSurvivalClient::ds.life.table("survfit_object")
# plot life table
plot_life.table(res)
# stratified example
res_2 <- dsSurvivalClient::ds.life.table("coxph_serverside")
plot_life.table(res_2, "strata")




#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Log out from all servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

DSI::datashield.logout(CCPConnections)






# Generate synthetic data using package dsSynthetic (which in turn makes use of packages synthpop and simstudy)

# library(dsSyntheticClient)
#
# SyntheticData <- ds.syn(data = "Diagnosis")
#
#                         method = "cart",
#                         m = 1,
#                         seed = 123)
#
# SyntheticData <- SyntheticData$ServerTotal$Warning
#
#
# SyntheticData



#OpalDB_A <- dsCCPhos::MakeTestDB(CCPTestData_A)
#res_CCPTestData_A <- resourcer::newResource(name = "CCPTest")
#resourcer::PostgresResourceConnector$new()

# res_CCPTestData_A <- resourcer::newResource(name = "CCPTestData",
#                                             url = "file://./Development/Data/RealData/CCPTestData_A.RData",
#                                             format = "list")

#Test <- resourcer::FileResourceGetter$new()
