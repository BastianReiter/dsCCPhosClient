
#' CCP.PreprocessingQuickRun
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Perform a complete data preprocessing run of FREDA and CCPhos functionality with default settings.
#'
#' @param ServerSpecifications \code{data.frame} - Same \code{data.frame} used for login. Used here only for acquisition of server-specific project names (in case they are differing) - Default: \code{NULL} for virtual project
#' @param GetReports \code{logical} - Indicating whether reporting objects should be obtained from the servers. Can be set to \code{FALSE} to save time. - Default: \code{TRUE}
#' @param RunAssignmentChecks \code{logical} Indicating whether assignment checks should be performed or omitted for reduced execution time - Default: \code{TRUE}
#' @param RunSeparately \code{logical} - Indicating whether time-consuming functions should be run separately for each server. This can be done for testing purposes or if timeout issues arise. - Default: \code{FALSE}
#' @param SaveWorkspace \code{logical} - Whether server-side R session workspaces should be saved after preprocessing. Default - \code{FALSE}
#' @param SaveWorkspace.Name \code{string} - The name of server-side R session workspaces saves - Default: 'Workspace_(Timestamp)'
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of report objects
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CCP.PreprocessingQuickRun <- function(ServerSpecifications = NULL,
                                      MetaDataKey = NULL,
                                      GetReports = TRUE,
                                      RunAssignmentChecks = FALSE,
                                      RunSeparately = FALSE,
                                      SaveWorkspace = FALSE,
                                      SaveWorkspace.Name = paste0("Workspace_", format(Sys.time(), "%Y%m%d%H%M")),
                                      DSConnections = NULL,
                                      DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # ServerSpecifications <- NULL
  # RunAssignmentChecks <- TRUE
  # RunSeparately <- FALSE
  # SaveWorkspace <- TRUE
  # SaveWorkspace.Name <- "Test"
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.flag(GetReports),
              is.flag(RunAssignmentChecks),
              is.flag(RunSeparately),
              is.flag(SaveWorkspace),
              is.string(SaveWorkspace.Name),
              is.flag(DS.async))
  if (!is.null(ServerSpecifications)) { is.data.frame(ServerSpecifications) }

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  Report <- list()

  Time.Initial <- Sys.time()


#===  Load Source Data Set  =======================================================

  CCP.LoadSourceDataSet(ServerSpecifications = ServerSpecifications)

  Time.AfterLoading <- Sys.time()


#===  Data Refinement  ===========================================================

  ds.RefineData(SourceDataSetName = "CCP.SourceDataSet",
                FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                OutputName = "CCP.RefinementOutput",
                RunAssignmentChecks = FALSE,
                RunSeparately = RunSeparately)

  Time.AfterRefinement <- Sys.time()


#===  Data Enrichment  =======================================================

  # Run ds.EnrichData
  ds.CCP.EnrichData(RefinedDataSetName = "CCP.RefinedDataSet",
                    MetaDataKey = MetaDataKey,
                    OutputName = "CCP.EnrichmentOutput",
                    RunAssignmentChecks = FALSE,
                    RunSeparately = RunSeparately)

  Time.AfterEnrichment <- Sys.time()

#-------------------------------------------------------------------------------

  Time.AfterReportAkquisition <- Time.AfterEnrichment

  if (GetReports == TRUE)
  {
      # Check SDS
      SDSTableCheck <- dsFredaClient::ds.GetDataSetCheck(DataSetName = "CCP.SourceDataSet",
                                                         FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                         Stage = "Source")
      # Check RDS
      RDSTableCheck <- dsFredaClient::ds.GetDataSetCheck(DataSetName = "CCP.RefinedDataSet",
                                                         FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                         Stage = "Refined")
      # Get Refinement report
      RefinementReport <- ds.GetRefinementReport(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP")

      # Check EDS
      EDSTableCheck <- dsFredaClient::ds.GetDataSetCheck(DataSetName = "CCP.EnrichedDataSet",
                                                         FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                         Stage = "Enriched")

      Report <- list(SDSCheckData = SDSTableCheck,
                     RDSCheckData = RDSTableCheck,
                     EDSCheckData = EDSTableCheck,
                     RefinementReport = RefinementReport)

      Time.AfterReportAkquisition <- Sys.time()
  }

  Time.AfterWorkspaceSaving <- Time.AfterEnrichment

  if (SaveWorkspace == TRUE)
  {
      # Save workspaces on servers
      DSI::datashield.workspace_save(conns = CCPConnections, ws = SaveWorkspace.Name)

      dsFredaClient::PrintSoloMessage(c(Success = paste0("Workspace of server-side R sessions saved under the name '", SaveWorkspace.Name, "'.")))

      Time.AfterWorkspaceSaving <- Sys.time()
  }

  # Create table of timed durations
  PerformanceMonitor <- tibble(Time.Initialization = Time.Initial,
                               Duration.Loading = as.double(lubridate::as.duration(Time.AfterLoading - Time.Initial)),
                               Duration.Refinement = as.double(lubridate::as.duration(Time.AfterRefinement - Time.AfterLoading)),
                               Duration.Enrichment = as.double(lubridate::as.duration(Time.AfterEnrichment - Time.AfterRefinement)),
                               Duration.ReportAkquisition = as.double(lubridate::as.duration(Time.AfterReportAkquisition - Time.AfterEnrichment)),
                               Duration.WorkspaceSaving = as.double(lubridate::as.duration(Time.AfterWorkspaceSaving - Time.AfterReportAkquisition)))

  # Add PerformanceMonitor to 'Report' list
  Report <- c(Report,
              list(PerformanceMonitor))

#-------------------------------------------------------------------------------
  return(Report)
}
