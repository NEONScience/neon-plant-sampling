### Function to process flagged table from estimateWoodProd output to identify anomalous stemDiameter values relative to lag and lead neighbors then model a new predictedStemDiam value to replace the anomalous one.

predictStemDiameter <- function(flaggedData) {
  
  flaggedDF <- flaggedData
  
  ### Remove unneeded columns
  flaggedDF <- flaggedDF %>%
    dplyr::select(-"namedLocation",
                  -"subplotID",
                  -c("scientificName":"family"),
                  -"measurementStrategy",
                  -"plantStatus",
                  -"agb_kg",
                  -c("baseCrownHeight":"bandStemDiameter"),
                  -"recordedBy",
                  -"measuredBy") %>%
    dplyr::relocate("uid", .before = "domainID")
  
  
  
  ### Remove rows with lead(transitionStatus) == "recruitment" and estimatedDiamFlag == TRUE
  #--> Note: These rows created for estimating "recruit" productivity, not real records; %in% syntax used to handle NAs properly
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::arrange(year, .by_group = TRUE) %>%
    dplyr::filter(
      !(dplyr::lead(transitionStatus) %in% "recruitment" & estimatedDiamFlag %in% TRUE)
    )
  
  
  
  ### Filter to individualIDs with all liveDeadStatus == "live" or individuals with mortality that show a "clean" transition
  #--> Note: growthForm logic below allows a single transition from "single bole tree" to "multi-bole tree" for any row i; other growthForm transitions cause all rows for the individualID to be filtered out, as stemDiameter prediction is unreliable.
  
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::arrange(year, .by_group = TRUE) %>%
    dplyr::group_modify(~ {
      
      #   Remove NAs from liveDeadStatus group
      s <- .x$liveDeadStatus[!is.na(.x$liveDeadStatus)]
      
      #   Find positions where the status changes between consecutive non-NA records (may be > 1)
      changes <- which(head(s, -1) != tail(s, -1))
      
      #   Determine when all non-NA records are "live"
      allLive <- length(s) > 0 && all(s == "live")
      
      #   Determine when there is a single "live" to "dead" transition
      cleanLiveDead <- any(.x$transitionStatus == "mortality", na.rm = TRUE) &&
        length(changes) == 1 &&
        s[changes] == "live" &&
        s[changes + 1] == "dead"
      
      #   Remove NAs from growthForm and find positions where growthForm changes between consecutive non-NA records
      gf <- .x$growthForm[!is.na(.x$growthForm)]
      gfChanges <- which(head(gf, -1) != tail(gf, -1))
      
      #   Determine when exactly one unique growthForm value remains
      singleGrowthForm <- length(unique(gf)) == 1
      
      #   Determine when there is exactly one transition from "single bole tree" to "multi-bole tree"
      boleTransition <- length(gfChanges) == 1 &&
        gf[gfChanges] == "single bole tree" &&
        gf[gfChanges + 1] == "multi-bole tree"
      
      #   Growth form is acceptable if it is constant or has the single allowed bole transition
      growthOK <- singleGrowthForm || boleTransition
      
      #   Retain those groups meeting criteria
      if (isTRUE((allLive || cleanLiveDead) && growthOK)) {
        .x
      } else {
        .x[0, ]
      }
    }) %>%
    dplyr::relocate("individualID", .after = "taxonID")
  
  
  
  ### For mortality events, filter out all rows after the transitionStatus == "mortality" row
  ### For all groups, keep those with >= 3 non-NA stemDiameters
  #--> Note: No need to correct any stemDiameter values after the tree has died and may be losing diameter in non-linear ways.
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::arrange(year,
                   .by_group = TRUE) %>%
    
    #   Find the "mortality" row in each group
    dplyr::mutate(
      mortalityRowNum = max(which(transitionStatus == "mortality"), 0),
      .after = "transitionStatus"
    ) %>%
    
    #   Retain those rows less than or equal to the mortality row
    dplyr::filter(mortalityRowNum == 0 | dplyr::row_number() <= mortalityRowNum) %>%
    dplyr::select(-"mortalityRowNum") %>%
    
    #   For all groups, keep only those with >= 3 non-NA stemDiameters remaining (minimum needed for model prediction)
    dplyr::filter(sum(!is.na(stemDiameter)) >= 3)
  
  
  
  ### Filter again to ensure prediction only occurs for groups that still have a record with incrementFlag == TRUE;
  ### also filter to ensure prediction only occurs when the range of measurementHeights are all within 20 cm of each other
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::arrange(year,
                   .by_group = TRUE) %>%
    dplyr::filter(any(incrementFlag == TRUE),
                  any(!is.na(measurementHeight)),
                  (max(measurementHeight, na.rm = TRUE) - min(measurementHeight, na.rm = TRUE)) <= 20)
  
  
  
  ### Create more specific "diameterFlag" to identify the smallest set of stemDiameter values whose removal leaves no adjacent rate above 3.5 cm/year, keeping at least 3 points.
  #--> Note: A max of 1 point can be flagged with 3 or 4 rows of input data; a max of 2 with ≥ 5 rows of input data when max_drop = 2
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::arrange(year,
                   .by_group = TRUE) %>%
    dplyr::group_modify(~ flagTimeseriesOutliers(df = .x,
                                                 threshold = 3.5,
                                                 delta = 0.1,
                                                 flag_col = "diameterFlag",
                                                 combine = "intersect",
                                                 max_drop = 2,
                                                 min_keep = 3,
                                                 min_rows_full = 5)) %>%
    dplyr::relocate("diameterFlag", .before = "incrementFlag") %>%
    dplyr::relocate("individualID", .before = "liveDeadStatus")
  
  
  ##  Filter to individualID groups with any record having diameterFlag == TRUE
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::filter(any(diameterFlag == TRUE))
  
  
  
  ### Model predicted stemDiameter after omitting flagged stemDiameter rows
  flaggedDF <- flaggedDF %>%
    dplyr::group_by(individualID) %>%
    dplyr::arrange(year, .by_group = TRUE) %>%
    
    dplyr::mutate(
      modelInputStemDiameter = dplyr::if_else(diameterFlag == TRUE, NA_real_, stemDiameter),
      estimatedYears = lubridate::decimal_date(estimatedDate),
      
      predictedDiam = tryCatch(
        broom::augment(lm(modelInputStemDiameter ~ estimatedYears,
                          data = dplyr::pick(dplyr::everything())), 
                       newdata = dplyr::pick(dplyr::everything()))$.fitted,
        error = function(e) NA_real_
      ),
      
      predictedDiam = round(predictedDiam, digits = 1),
      
      .after = "stemDiameter"
    )
  
  
  
  ### Update estimatedDiamFlag for rows with predictedStemDiam, clean up columns for output and return data for diameterFlag == TRUE
  flaggedDF <- flaggedDF %>%
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      estimatedDiamFlag = dplyr::replace_when(
        estimatedDiamFlag,
        is.na(modelInputStemDiameter) & !is.na(predictedDiam) & diameterFlag == TRUE ~ TRUE
      )
      
    ) %>%
    
    dplyr::relocate("estimatedDiamFlag", .before = "incrementFlag") %>%
    
    dplyr::select(-c("plotType":"totalSampledAreaTrees"),
                  -"tempStemID",
                  -"tagStatus",
                  -"modelInputStemDiameter",
                  -"estimatedYears",
                  -"recruitFlag",
                  -c("changedMeasurementLocation":"dataEntryRecordID")) %>%
    
    dplyr::filter(diameterFlag == TRUE)
  
  return(flaggedDF)
  
} # End function