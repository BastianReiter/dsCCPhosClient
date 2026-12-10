
#' ConnectToVirtualCCP
#'
#' Sets up a virtual DataSHIELD infrastructure that enables trying out real dsCCPhos functionality on test data.
#'
#' @param CCPData \code{Named list} of \code{data.frames} - CCP test data
#' @param CCPData.Mode \code{string} - One of:
#'                                      \itemize{ \item 'Single' - Data in 'CCPData' contains data from a single site (or test data) that can be distributed randomly between virtual Sites
#'                                                \item 'Multi' - Data in 'CCPData' contains a list with multi-site data
#'                                                \item 'Auto' - Functions tries to determine from structure of 'CCPData' which mode should be used (Default) }
#' @param NumberOfSites \code{integer} - The number of virtual Sites to install
#' @param NumberOfPatientsPerSite \code{integer} - Optional value to restrict size of data set for faster testing - Default: NULL
#' @param AddedDsPackages \code{character vector} - Server-side DataSHIELD packages to be added to default (dsBase, dsCCPhos) - Default: NULL
#' @param Resources \code{Named list} of \code{resourcer::Resource} objects - Default: NULL
#' @param WorkingDirectory \code{string} - Optional custom working directory for virtual Sites - Default: Hidden folder in R session's temporary directory (see \code{?DSLite::newDSLiteServer()})
#'
#' @return A \code{list} of \code{DSConnection}-objects
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ConnectToVirtualCCP <- function(CCPData,
                                CCPData.Mode = "Auto",
                                NumberOfSites = 1,
                                NumberOfPatientsPerSite = NULL,
                                AddedDsPackages = NULL,
                                Resources = NULL,
                                WorkingDirectory = file.path(tempdir(), ".dslite"))
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # CCPData <- TestData
  # CCPData <- readRDS("../Data/CCP/PanCancerDFCI/CCPData/TestData.PanCancerDFCI_1.rds")
  # CCPData.Mode <- "Auto"
  # NumberOfSites <- 3
  # NumberOfPatientsPerSite <- 1000
  # AddedDsPackages <- NULL
  # Resources <- NULL
  # WorkingDirectory <- file.path(tempdir(), ".dslite")
  # Resources <- list(TestResource = resourcer::newResource(name = "TestResource",
  #                                                         url = "file:///Development/Test/TestResource.csv",
  #                                                         format = "csv"))

  # --- Argument Validation ---
  assert_that(is.string(CCPData.Mode),
              is.count(NumberOfSites),
              is.string(WorkingDirectory))
  if (!is.null(NumberOfPatientsPerSite)) { assert_that(is.count(NumberOfPatientsPerSite)) }
  if (!is.null(AddedDsPackages)) { assert_that(is.character(AddedDsPackages)) }
  if (!(CCPData.Mode %in% c("Auto", "Single", "Multi"))) { stop("ERROR: Value of argument 'CCPData.Mode' must be one of 'Auto' / 'Single' / 'Multi'.") }
  # Limit value of NumberOfSites to 26 (= Letters in alphabet)
  if (NumberOfSites > 26) { stop("Maximum value for 'NumberOfSites' is 26.", call. = FALSE) }

#-------------------------------------------------------------------------------

  # Returns an environment
  LoginBuilder <- DSI::newDSLoginBuilder(.silent = FALSE)


  # Try to determine data mode from structure of 'CCPData'
  if (CCPData.Mode == "Auto")
  {
      if (all(names(CCPData) %in% dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Source) | all(names(CCPData) %in% dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Refined))
      {
          CCPData.Mode <- "Single"
          dsFredaClient::PrintSoloMessage(c(Info = "Set data mode to 'Single', assuming CCP data from a single site, to be randomly distributed between virtual Sites."))

      } else if (all(names(CCPData[[1]]) %in% dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Source) | all(names(CCPData[[1]]) %in% dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Refined)) {

          CCPData.Mode <- "Multi"
          dsFredaClient::PrintSoloMessage(c(Info = "Set data mode to 'Multi', assuming multi-site CCP data. Each virtual Site will be assigned data from one site."))

      } else {

          stop("ERROR: Can not determine structure of passed 'CCPData' in 'Auto' mode. Please specify 'Mode' or check 'CCPData'.")
      }
  }


  # Create distinct Site data from single-site data passed in 'CCPData'
  if (CCPData.Mode == "Single")
  {
      # Determine names of virtual Sites (here: SiteA, SiteB, ...)
      SiteNames <- paste0("Site", LETTERS[1:NumberOfSites])

      AllPatientIDs <- NULL

      # Get values from column holding patient IDs
      if ("Patient" %in% names(CCPData) && "PatientID" %in% names(CCPData$Patient))
      {
          AllPatientIDs <- CCPData$Patient$PatientID

      } else if ("patient" %in% names(CCPData) && "_id" %in% names(CCPData$patient)) {

          AllPatientIDs <- CCPData$patient$"_id"
      }

      CountTotalPatients <- n_distinct(AllPatientIDs)
      PatientsPerSite <- floor(CountTotalPatients / NumberOfSites)

      # Check if NumberOfPatientsPerSite has a feasible value and adopt it for PatientsPerSite
      if (!is.null(NumberOfPatientsPerSite))
      {
          if (NumberOfPatientsPerSite > PatientsPerSite)
          {
              stop(paste0("Not enough patients in 'CCPData' for entered 'NumberOfPatientsPerSite'. Proposal value is equal or lower than ", PatientsPerSite, ". Alternatively reduce 'NumberOfSites'."), call. = FALSE)
          } else {
              PatientsPerSite <- NumberOfPatientsPerSite
          }
      }

      SiteData <- list()

      # Get distinct Site data for every virtual Site
      for (i in 1:NumberOfSites)
      {
          # Get a random sample of PatientIDs
          SitePatientIDs <- sample(AllPatientIDs,
                                     size = PatientsPerSite)

          # Get data subsets that relate to sampled PatientIDs
          SiteData[[SiteNames[i]]] <- CCPData %>%
                                              map(function(Table)
                                              {
                                                  if (length(Table) == 0)
                                                  {
                                                      return(NULL)

                                                  } else {

                                                      if ("patient-id" %in% names(Table))
                                                      {
                                                          return(Table %>% filter(.data[["patient-id"]] %in% SitePatientIDs) %>% as.data.frame())

                                                      } else if ("PatientID" %in% names(Table)) {

                                                          return(Table %>% filter(.data[["PatientID"]] %in% SitePatientIDs) %>% as.data.frame())

                                                      } else if ("_id" %in% names(Table)) {

                                                          return(Table %>% filter(.data[["_id"]] %in% SitePatientIDs) %>% as.data.frame())

                                                      } else { return(Table) }
                                                  }
                                              })

          # Update AllPatientIDs: Delete used-up PatientIDs
          AllPatientIDs <- AllPatientIDs[!(AllPatientIDs %in% SitePatientIDs)]
      }

  } else if (CCPData.Mode == "Multi") {

      SiteData <- CCPData
  }


  # Build virtual Sites in global environment
  #-----------------------------------------------------------------------------
  for (i in 1:length(SiteData))
  {
      assign(x = paste0("Site_", names(SiteData)[i]),
             value = DSLite::newDSLiteServer(tables = SiteData[[i]],
                                             resources = Resources,
                                             config = DSLite::defaultDSConfiguration(include = c("dsBase",
                                                                                                 "resourcer",
                                                                                                 "dsCCPhos",
                                                                                                 "dsFreda",
                                                                                                 AddedDsPackages)),
                                             home = WorkingDirectory),
             envir = .GlobalEnv)

      # Add login data to login builder
      LoginBuilder$append(server = names(SiteData)[i],
                          url = paste0("Site_", names(SiteData)[i]),
                          driver = "DSLiteDriver")
  }


  # Returns a data.frame of login data
  LoginData <- LoginBuilder$build()

  # Get list of DSConnection objects of all virtual servers
  CCPConnections <- DSI::datashield.login(logins = LoginData,
                                          assign = TRUE,
                                          opts = list(low_speed_time = 0, low_speed_limit = 0))

#-------------------------------------------------------------------------------
  return(CCPConnections)
}
