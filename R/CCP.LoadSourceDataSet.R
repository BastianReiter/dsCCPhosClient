
#' CCP.LoadSourceDataSet
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Load Source Data Set (SDS) from Opal data base into R session on servers.
#'
#' @param ServerSpecifications \code{data.frame} - Same \code{data.frame} used for login. Used here only for acquisition of server-specific project names (in case they are differing) - Default: \code{NULL} for virtual project
#' @param FREDAModule \code{list} - A FREDA module containing meta data and processing settings
#' @param OpalTableNames.Mapping \code{character vector} - Usually the expected/required Opal data base table names. Can optionally be a named vector, with the names being expected names of the Opal data base tables and the vector values being the names of the imported R tables / data.frames.
#' @param OpalTableNames.Dictionary Optional \code{list} of named \code{character vectors} - To enable server-specific mapping of deviating to required Opal data base table names. Names of list elements must match server names. For rules that should be applied on all servers, choose form \code{list(All = c('LookupName' = 'RequiredName'))}.
#' @param RunAssignmentChecks \code{logical} Indicating whether assignment checks should be performed or omitted for reduced execution time - Default: \code{TRUE}
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} of messages
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CCP.LoadSourceDataSet <- function(ServerSpecifications = NULL,
                                  FREDAModule = dsCCPhosClient::FREDAModule.CCP,
                                  OpalTableNames.Mapping = NULL,
                                  OpalTableNames.Dictionary = NULL,
                                  RunAssignmentChecks = TRUE,
                                  DSConnections = NULL,
                                  DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # ServerSpecifications <- NULL
  # OpalTableNames.Mapping <- setNames(dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Refined,
  #                                    nm = dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Source)
  # OpalTableNames.Dictionary <- list(All = setNames(dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Source,
  #                                                  nm = dsCCPhosClient::FREDAModule.CCP$MetaData$Tables$TableName.Refined))
  # RunAssignmentChecks <- TRUE
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.list(FREDAModule),
              is.flag(RunAssignmentChecks),
              is.flag(DS.async))
  if (!is.null(ServerSpecifications)) { is.data.frame(ServerSpecifications) }
  if (!is.null(OpalTableNames.Mapping)) { is.character(OpalTableNames.Mapping) }
  if (!is.null(OpalTableNames.Dictionary)) { is.list(OpalTableNames.Dictionary) }

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- dsFredaClient::CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # If not passed explicitly, take specifications of Opal Table names from passed FREDA Module
  if (is.null(OpalTableNames.Mapping)) { OpalTableNames.Mapping <- setNames(FREDAModule$MetaData$Tables$TableName.Refined,
                                                                            nm = FREDAModule$MetaData$Tables$TableName.Source) }

  if (is.null(OpalTableNames.Dictionary)) { OpalTableNames.Dictionary = list(All = setNames(FREDAModule$MetaData$Tables$TableName.Source,
                                                                                            nm = FREDAModule$MetaData$Tables$TableName.Refined)) }      # Include a dictionary mapping Refined to Source Opal table names, because some servers might already have adopted 'Refined' table names, while others have not.

  # If argument 'OpalTableNames.Mapping' is an unnamed vector, set vector values as names
  if (is.null(names(OpalTableNames.Mapping))) { names(OpalTableNames.Mapping) <- OpalTableNames.Mapping }

#-------------------------------------------------------------------------------

  # Initiate output messaging objects
  Messages <- list()
  if (RunAssignmentChecks == TRUE) { Messages$Assignment <- c(Topic = "Object assignment on servers") }

  # Get server names
  ServerNames <- names(DSConnections)

  # Check Opal table availability
  OpalDBInfo <- dsFredaClient::GetServerOpalDBInfo(ServerSpecifications = ServerSpecifications,
                                                   OpalTableNames.Required = names(OpalTableNames.Mapping),
                                                   OpalTableNames.Dictionary = OpalTableNames.Dictionary,
                                                   DSConnections = DSConnections)

#-------------------------------------------------------------------------------
# Assignment in R server sessions
#-------------------------------------------------------------------------------

  # Loop through all participating servers
  for (i in 1:length(ServerNames))
  {
      # Create data.frame containing mapping from Opal DB table names to R object names
      OpalDBToR <- OpalDBInfo$OpalTables.Required %>%
                        filter(Server == ServerNames[i],
                               IsAvailable == TRUE,
                               IsRequired == TRUE) %>%
                        mutate(RTableName = case_when(OpalTableName.Generic %in% names(OpalTableNames.Mapping) ~ paste0("CCP.SDS.", OpalTableNames.Mapping[OpalTableName.Generic]),
                                                      .default = paste0("CCP.SDS.", OpalTableName.Generic)))

      # Loop through available Opal DB tables and assign their content to objects (data.frames) in R session
      for (j in 1:nrow(OpalDBToR))
      {
          DSI::datashield.assign.table(conns = DSConnections[[i]],
                                       symbol = OpalDBToR$RTableName[j],
                                       table = OpalDBToR$OpalTableName[j],
                                       id.name = ifelse(!is.null(ServerSpecifications), "_id", ".DummyID"),      # In virtual infrastructure (then ServerSpecifications is NULL) this argument should not be '_id' with current test data
                                       async = DS.async)

          # Add message about Opal data base to R session mapping
          Messages$Assignment <- c(Messages$Assignment,
                                   Info = paste0("Server '", names(DSConnections)[i], "': Mapped Opal table '", OpalDBToR$OpalTableName[j], "' to data.frame '", OpalDBToR$RTableName[j], "'."))
      }
  }


#-------------------------------------------------------------------------------
# Check if assignment on servers succeeded
#-------------------------------------------------------------------------------

  if (RunAssignmentChecks == TRUE)
  {
      BundledMessages <- list()

      # Loop through all tables to get info about assignment on servers
      for(tablename in OpalTableNames.Mapping)
      {
          # Make sure assignment was successful on all servers
          ObjectStatus_Table <- dsFredaClient::ds.GetObjectStatus(ObjectName = paste0("CCP.SDS.", tablename),
                                                                  DSConnections = DSConnections,
                                                                  DS.async = DS.async)

          # Add info about table assignment to Messages
          BundledMessages <- c(BundledMessages,
                               ObjectStatus_Table["ObjectValidity"])   # Must select list element 'ObjectValidity' this way to keep naming of vector and thus class 'Success', 'Warning' and so forth
      }

      # Turn list into (named) vector and add it to Messages
      Messages$Assignment <- c(Messages$Assignment,
                               list_c(BundledMessages))
  }


#-------------------------------------------------------------------------------
# Assign list 'CCP.SourceDataSet' on all servers
#-------------------------------------------------------------------------------

  # Create list of vectors (one for each server) containing names of actually existing data.frames
  ExistingSDSTables <- paste0("CCP.SDS.", OpalTableNames.Mapping) %>%
                            map(function(tablename)
                                {
                                    if (!is.na(tablename))
                                    {
                                        unlist(dsBaseClient::ds.exists(x = tablename, datasources = DSConnections))
                                    } else {
                                        return(NULL)
                                    }
                                }) %>%
                            set_names(paste0("CCP.SDS.", OpalTableNames.Mapping)) %>%
                            list_transpose() %>%
                            map(\(TableNames) names(TableNames[TableNames == TRUE]))

  # For every server, consolidate all existing Source Data Set tables in one list object called "CCP.SourceDataSet"
  ExistingSDSTables %>%
      iwalk(function(SDSTableNames, servername)
            {
                # Note: Tables within list 'CCP.SourceDataSet' are named WITHOUT prefix 'CCP.SDS.'
                dsFredaClient::ds.MakeList(ObjectNames = setNames(object = SDSTableNames,
                                                                  nm = str_remove(SDSTableNames, "CCP.SDS.")),
                                           OutputName = "CCP.SourceDataSet",
                                           DSConnections = DSConnections[servername],
                                           DS.async = DS.async)
           })

  if (RunAssignmentChecks == TRUE)
  {
      # Make sure assignment of CCP.SourceDataSet was successful on all servers
      ObjectStatus.SourceDataSet <- dsFredaClient::ds.GetObjectStatus(ObjectName = "CCP.SourceDataSet",
                                                                   DSConnections = DSConnections,
                                                                   DS.async = DS.async)

      # Add info about CCP.SourceDataSet assignment to Messages
      Messages$Assignment <- c(Messages$Assignment,
                               ObjectStatus.SourceDataSet$ObjectValidity)
  }


#-------------------------------------------------------------------------------
# Perform SDS preparation tasks
#-------------------------------------------------------------------------------

  SDSPreparation <- dsFredaClient::ds.PrepareSourceData(SourceDataSetName = "CCP.SourceDataSet",
                                                        FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                        FeatureNames.Dictionary = list(),#GeneralCondition = c("_id" = "GeneralConditionID")),
                                                                                     #OtherClassification = c("_id" = "OtherClassificationID")),
                                                                                    #Surgery = c("OPS-Version" = "OPSVersion")),
                                                                                    #TherapyRecommendation = c("_id" = "TherapyRecommendationID")),
                                                        FeatureNames.FuzzyStringMatching.Run = FALSE,
                                                        AddIDFeature.Do = FALSE,
                                                        Conversion.IntoCharacter = "All",
                                                        Conversion.IntoDate = NULL,
                                                        Conversion.IntoPOSIXct = NULL,
                                                        RecodeFeatureNames = TRUE,
                                                        PrintMessages = FALSE,
                                                        DSConnections = DSConnections,
                                                        DS.async = DS.async)

  Messages$SDSPreparation <- c(Topic = "Initial preparation of CCP SourceDataSet")

  for (i in 1:length(SDSPreparation))
  {
      Messages$SDSPreparation <- c(Messages$SDSPreparation,
                                   Subtopic = names(SDSPreparation[i]),
                                   SDSPreparation[[i]])
  }



#--- Print and invisibly return Messages object --------------------------------

  # Print messages on console
  dsFredaClient::PrintMessages(Messages)

  # Return Messages invisibly
  invisible(Messages)
}
