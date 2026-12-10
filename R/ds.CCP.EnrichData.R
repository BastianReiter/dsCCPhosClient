
#' ds.CCP.EnrichData
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Transforms Refined Data Set (RDS) into Enriched Data Set (EDS)
#'
#' Linked to server-side ASSIGN method \code{EnrichDataDS()}
#'
#' @param RefinedDataSetName \code{string} - Name of the Refined Data Set object on sites' servers - Default: 'CCP.RefinedDataSet'
#' @param OutputName \code{string} - Name of output object to be assigned on sites' servers - Default: 'CCP.EnrichmentOutput'
#' @param RunAssignmentChecks \code{logical} Indicating whether assignment checks should be performed or omitted for reduced execution time - Default: \code{TRUE}
#' @param UnpackEnrichedDataSet \code{logical} indicating whether the Enriched Data Set \code{list} should be unpacked so that tables \code{data.frames} are directly accessible - Default: \code{TRUE}
#' @param RunSeparately \code{logical} - Indicating whether \code{RefineDataDS()} should be run separately for each site. This can be done for testing purposes or if timeout issues arise. - Default: \code{FALSE}
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of variables containing messages about object assignment for monitoring purposes.
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.CCP.EnrichData <- function(RefinedDataSetName = "CCP.RefinedDataSet",
                              CutoffValues.DaysDiagnosisToInitialStaging = 30,
                              DiagnosisAssociation.Check = TRUE,
                              #DiagnosisAssociation.RuleSet = dsCCPhos::Set.DiagnosisAssociation,
                              DiagnosisAssociation.Profile = "Default",
                              #EventFeatures.RuleSet = dsCCPhos::Proc.EventFeatures,
                              EventFeatures.Profile = "Default",
                              Imputation.SystemicTherapyRegimen.Run = TRUE,
                              Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence = 0.6,
                              Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange = c(0, 2),
                              Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals = FALSE,
                              Imputation.SystemicTherapyRegimen.RunValidation = TRUE,
                              Imputation.UICCStage.Run = TRUE,
                              Imputation.UICCStage.AcceptableTNMCongruence = 0.8,
                              Imputation.UICCStage.RunValidation = TRUE,
                              OverallSurvival.ReferenceEvent.EventClass = "Diagnosis",
                              OverallSurvival.ReferenceEvent.EventSubclass = "InitialDiagnosis",
                              TherapyOfInterest.EventSubclass = "Surgery",
                              TherapyOfInterest.EventSubclassRank = 1,
                              TimeToEvent.ReferenceEvent.EventClass = "Diagnosis",
                              TimeToEvent.ReferenceEvent.EventSubclass = "InitialDiagnosis",
                              TimeToEvent.TargetEvent.EventClass = "VitalStatus",
                              TimeToEvent.TargetEvent.EventSubclass = "Deceased",
                              MetaDataKey = NULL,
                              #------------------------------------------------
                              OutputName = "CCP.EnrichmentOutput",
                              RunAssignmentChecks = TRUE,
                              UnpackEnrichedDataSet = TRUE,
                              RunSeparately = FALSE,
                              DSConnections = NULL,
                              DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  #--- For Testing Purposes ---
  # RefinedDataSetName <- "CCP.RefinedDataSet"
  # CutoffValues.DaysDiagnosisToInitialStaging <- 30
  # DiagnosisAssociation.Check <- TRUE
  # #DiagnosisAssociation.RuleSet <- dsCCPhos::Set.DiagnosisAssociation
  # DiagnosisAssociation.Profile <- "Default"
  # #EventFeatures.RuleSet <- dsCCPhos::Proc.EventFeatures
  # EventFeatures.Profile <- "Default"
  # Imputation.SystemicTherapyRegimen.Run <- TRUE
  # Imputation.SystemicTherapyRegimen.AcceptableSubstanceCongruence <- 1
  # Imputation.SystemicTherapyRegimen.RunValidation <- TRUE
  # Imputation.UICCStage.Run <- TRUE
  # Imputation.UICCStage.AcceptableTNMCongruence <- 0.8
  # Imputation.UICCStage.RunValidation <- TRUE
  # OverallSurvival.ReferenceEvent.EventClass <- "Diagnosis"
  # OverallSurvival.ReferenceEvent.EventSubclass <- "InitialDiagnosis"
  # TherapyOfInterest.EventSubclass <- "Surgery"
  # TherapyOfInterest.EventSubclassRank <- 1
  # TimeToEvent.ReferenceEvent.EventClass <- "Diagnosis"
  # TimeToEvent.ReferenceEvent.EventSubclass <- "InitialDiagnosis"
  # TimeToEvent.TargetEvent.EventClass <- "VitalStatus"
  # TimeToEvent.TargetEvent.EventSubclass <- "Deceased"
  # MetaDataKey <- "26e007815c68f4b3dbb5f9c0c218eb505a3ea1c485e96659"
  # OutputName <- "CCP.EnrichmentOutput"
  # RunAssignmentChecks <- TRUE
  # UnpackEnrichedDataSet <- TRUE
  # RunSeparately <- FALSE
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(RefinedDataSetName),
              is.string(OutputName),
              is.flag(RunAssignmentChecks),
              is.flag(UnpackEnrichedDataSet),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Initiate output messaging objects
  Messages <- list()
  if (RunAssignmentChecks == TRUE) { Messages$Assignment <- list() }
  Messages$EnrichmentCompletion <- list()


  # 1) Trigger dsCCPhos::EnrichDataDS()
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # Auxiliary function to wrap triggering of server-side function call
  TriggerEnrichDataDS <- function(SelectedConnections)
  {
      DSI::datashield.assign(conns = SelectedConnections,
                             symbol = OutputName,
                             value = call("CCP.EnrichDataDS",
                                          RefinedDataSetName.S = RefinedDataSetName,
                                          CutoffValues.DaysDiagnosisToInitialStaging.S = CutoffValues.DaysDiagnosisToInitialStaging,
                                          DiagnosisAssociation.Check.S = DiagnosisAssociation.Check,
                                          #--- DiagnosisAssociation.RuleSet.S = DiagnosisAssociation.RuleSet,
                                          DiagnosisAssociation.Profile.S = DiagnosisAssociation.Profile,
                                          #--- EventFeatures.RuleSet.S = EventFeatures.RuleSet,
                                          EventFeatures.Profile.S = EventFeatures.Profile,
                                          Imputation.SystemicTherapyRegimen.Run.S = Imputation.SystemicTherapyRegimen.Run,
                                          Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence.S = Imputation.SystemicTherapyRegimen.Substances.MinimumCongruence,
                                          Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange.S = Imputation.SystemicTherapyRegimen.Substances.AllowedCountDifferenceRange,
                                          Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals.S = Imputation.SystemicTherapyRegimen.Substances.AllowAdditionals,
                                          Imputation.SystemicTherapyRegimen.RunValidation.S = Imputation.SystemicTherapyRegimen.RunValidation,
                                          Imputation.UICCStage.Run.S = Imputation.UICCStage.Run,
                                          Imputation.UICCStage.AcceptableTNMCongruence.S = Imputation.UICCStage.AcceptableTNMCongruence,
                                          Imputation.UICCStage.RunValidation.S = Imputation.UICCStage.RunValidation,
                                          OverallSurvival.ReferenceEvent.EventClass.S = OverallSurvival.ReferenceEvent.EventClass,
                                          OverallSurvival.ReferenceEvent.EventSubclass.S = OverallSurvival.ReferenceEvent.EventSubclass,
                                          TherapyOfInterest.EventSubclass.S = TherapyOfInterest.EventSubclass,
                                          TherapyOfInterest.EventSubclassRank.S = TherapyOfInterest.EventSubclassRank,
                                          TimeToEvent.ReferenceEvent.EventClass.S = TimeToEvent.ReferenceEvent.EventClass,
                                          TimeToEvent.ReferenceEvent.EventSubclass.S = TimeToEvent.ReferenceEvent.EventSubclass,
                                          TimeToEvent.TargetEvent.EventClass.S = TimeToEvent.TargetEvent.EventClass,
                                          TimeToEvent.TargetEvent.EventSubclass.S = TimeToEvent.TargetEvent.EventSubclass,
                                          MetaDataKey.S = MetaDataKey),
                             async = DS.async)
  }

  # Trigger server-side function call separately...
  if (RunSeparately == TRUE)
  {
      for (i in 1:length(DSConnections))
      {
          # First, use dsBaseClient::ds.exists("PING") to ping ALL servers and effectively keep them idle before triggering heavy work at ONE server. This may reduce risk of running into a server timeout issue.
          .Ping <- dsBaseClient::ds.exists("PING")
          # Then trigger heavy work at ONE server
          TriggerEnrichDataDS(DSConnections[i])
      }

  # ... or trigger normal DSI call with complete list of connections (default)
  } else {

      TriggerEnrichDataDS(DSConnections)
  }


  if (RunAssignmentChecks == TRUE)
  {
      # Call helper function to check if assignment of EnrichmentOutput succeeded
      Messages$Assignment <- c(Messages$Assignment,
                               ds.GetObjectStatus(ObjectName = OutputName,
                                                  DSConnections = DSConnections,
                                                  DS.async = DS.async))
  }


# Extract objects from list returned by EnrichDataDS() and assign them to sites' R server sessions
#-------------------------------------------------------------------------------

  # Temporary (Generalize function later on)
  Module <- "CCP"

  # Named vector determining how objects inside EnrichmentOutput list created on sites' servers should be extracted
  ObjectNames <- setNames(c(paste0(Module, ".EnrichedDataSet"),
                            paste0(Module, ".EnrichmentReport"),
                            "Messages"),
                          nm = c("EnrichedDataSet",
                                 "Report",
                                 "Messages"))

  # Extract objects from EnrichmentOutput list
  for (i in 1:length(ObjectNames))
  {
      # Execute server-side list extraction
      DSI::datashield.assign(conns = DSConnections,
                             symbol = unname(ObjectNames[i]),
                             value = call("ExtractFromListDS",
                                           ListName.S = OutputName,
                                           ObjectName.S = names(ObjectNames)[i]),
                             async = DS.async)

      if (RunAssignmentChecks == TRUE)
      {
          # Call helper function to check if object assignment succeeded
          Messages$Assignment <- c(Messages$Assignment,
                                   ds.GetObjectStatus(ObjectName = unname(ObjectNames[i]),
                                                      DSConnections = DSConnections,
                                                      DS.async = DS.async))
      }
  }



# Optionally unpack (unlist) CCP.EnrichedDataSet
#-------------------------------------------------------------------------------
  if (UnpackEnrichedDataSet == TRUE)
  {
      # Define EDS table names
      CCPTableNames.EDS <- c("Patient", "Diagnosis", "Therapy", "DiseaseCourse", "Events")

      for(i in 1:length(CCPTableNames.EDS))
      {
          # Execute server-side assign function
          DSI::datashield.assign(conns = DSConnections,
                                 symbol = paste0("CCP.EDS.", CCPTableNames.EDS[i]),      # E.g. 'CCP.EDS.Events'
                                 value = call("ExtractFromListDS",
                                              ListName.S = "CCP.EnrichedDataSet",
                                              ObjectName.S = CCPTableNames.EDS[i]),
                                 async = DS.async)

          if (RunAssignmentChecks == TRUE)
          {
              # Call helper function to check if object assignment succeeded
              Messages$Assignment <- c(Messages$Assignment,
                                       ds.GetObjectStatus(ObjectName = paste0("CCP.EDS.", CCPTableNames.EDS[i]),
                                                          DSConnections = DSConnections,
                                                          DS.async = DS.async))
          }
      }
  }

  if (RunAssignmentChecks == TRUE)
  {
      # Turn list into (named) vector
      Messages$Assignment <- purrr::list_c(Messages$Assignment)

      # Add topic element to start of vector
      Messages$Assignment <- c(Topic = "Object assignment on sites' servers",
                               Messages$Assignment)
  }


  # 3) Get Messages object from sites' servers (as a list of lists) and create completion check object
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  EnrichmentMessages <- DSI::datashield.aggregate(conns = DSConnections,
                                                    expr = call("GetReportingObjectDS",
                                                                ObjectName.S = "Messages"),
                                                    async = DS.async)

  # Create table object for output
  EnrichmentCompletionCheck <- EnrichmentMessages %>%
                                      map(\(SiteMessages) tibble(CheckEnrichmentCompletion = SiteMessages$CheckEnrichmentCompletion) ) %>%
                                      list_rbind(names_to = "SiteName")

  # Create vector of messages informing about Enrichment completion
  Messages$EnrichmentCompletion <- EnrichmentMessages %>%
                                          imap(function(SiteMessages, sitename)
                                               {
                                                  case_when(SiteMessages$CheckEnrichmentCompletion == "green" ~ dsFredaClient::MakeFunctionMessage(Text = paste0("Enrichment at site '", sitename, "' performed successfully!"),
                                                                                                                                                       IsClassSuccess = TRUE),
                                                            SiteMessages$CheckEnrichmentCompletion == "yellow" ~ dsFredaClient::MakeFunctionMessage(Text = paste0("Enrichment at site '", sitename, "' performed with warnings!"),
                                                                                                                                                        IsClassWarning = TRUE),
                                                            SiteMessages$CheckEnrichmentCompletion == "red" ~ dsFredaClient::MakeFunctionMessage(Text = paste0("Enrichment at site '", sitename, "' could not be performed!"),
                                                                                                                                                     IsClassFailure = TRUE),
                                                            TRUE ~ dsFredaClient::MakeFunctionMessage(Text = paste0("Enrichment at site '", sitename, "' could not be assessed."),
                                                                                                      IsClassFailure = TRUE))
                                               }) %>%
                                          list_c()

  # Add topic element to start of vector
  Messages$EnrichmentCompletion <- c(Topic = "Enrichment process completion",
                                       Messages$EnrichmentCompletion)



  # Print messages and return Messages object
  #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

  # Print messages on console
  PrintMessages(Messages)

  # Invisibly return Messages and Enrichment completion check object
  invisible(list(Messages = Messages,
                 EnrichmentCompletionCheck = EnrichmentCompletionCheck))
}
