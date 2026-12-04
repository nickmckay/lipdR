#' Extract time series from LiPD data
#' @export
#' @author Chris Heiser
#' @description Create a time series from a library of LiPD datasets. A Time series is a flattened version of LiPD data that can be queried and filtered for easier data analysis.
#' @param D LiPD data, sorted by dataset name  list
#' @param whichtables : char: Options: "all", "summ", "meas", "ens"  Table type to output in the time series.
#' @param mode : char: Options "paleo", "chron"
#' @param calculateResolution : logical: If TRUE, compute resolution statistics
#'   (min/mean/median/max spacing) for each column along the standardized time axis
#'   and store them in the `hasResolution_*` fields. Default FALSE.
#' @importFrom methods is
#' @return ts:  Time series : list
#' @details Every time column (`age`, `year`, their ensembles, and any column
#'   with calendar time units such as yr BP, ka, CE or b2k) has a time scale:
#'   `timeUnits` (a standardized label), `timeDatum` (the year CE of time zero,
#'   e.g. 1950 for BP, 0 for CE), `timeDirection` (`"prograde"` or
#'   `"retrograde"`), `timeExponent` (e.g. 0 for yr, 3 for ka) and `timeSource`
#'   (`"metadata"` if the file states the scale, `"units"` if it was read from the
#'   units, `"assumed"` if the units don't say and it was guessed). [readLipd()]
#'   adds these to each column; [writeLipd()] keeps only scales the file stated.
#'
#'   `extractTs()` copies every time column of a table into each entry, with its
#'   units and scale as `<name>TimeUnits`, `<name>TimeDatum`,
#'   `<name>TimeDirection`, `<name>TimeExponent` and `<name>TimeSource` (for
#'   example `ageTimeDatum`). It also picks the table's primary time axis (a time
#'   column flagged `primaryAgeColumn`, then `isPrimary`, then `age`, then `year`)
#'   and adds `time` (a copy of its values), its scale (`timeUnits`, `timeDatum`,
#'   `timeDirection`, `timeExponent`, `timeSource`), `timeVariableName` (the
#'   column it came from) and `timeMin`/`timeMax`. Use [getTsTime()] to get any
#'   time variable on any scale, and [tsTimeVariables()] to list them.
#' @examples
#' \dontrun{
#' D <- readLipd()
#' ts <- extractTs(D)
#' }
#'
extractTs= function(D, whichtables = "all", mode = "paleo", calculateResolution = FALSE){

  TS <- list()
  # TOP FUNCTION
  # Check if this is one or multiple datasets.
  # Backup full data to lipd space (for collapseTs).
  # Loop datasets and send to next function (extract1) ONE at a time for processing
  assign("calculateResolution", isTRUE(calculateResolution), envir = lipdEnv)
  D <- add_time_scales(D)
  time_id = set_ts_lipd(D)
  # Flag that stops looping if this is a single dataset. Otherwise, flag never sets and continues looping for N datasets.
  breakFlag=FALSE

  # Loop for each dataset
  for(d in 1:length(D)){
    if(breakFlag){
      break
    }
    # Single dataset? We'll know if the dataSetName is in the root.
    if(any(names(D)=="dataSetName")){
      L=D # set as the only dataset
      breakFlag= TRUE
    }
    # Multiple Datasets? The only other option.
    else{
      L = D[[d]] # grab one dataset
    }

    #skip if missing paleo or chronData
    if(!any(names(L) == paste0(mode,"Data"))){
      next
    }


    # Test that a DSN exists, and 'whichtables'
    validate_parameters(D, L, whichtables, mode)

    # Run ONE dataset through for processing
    new_entries <- extract(L, whichtables, mode, time_id)
    for(add in 1:length(new_entries)){
      step1 <- try(new_entries[[add]],silent = TRUE)

      if(methods::is(step1, "try-error")){
        #no matching new entries, which is ok?
      }else{
        TS[[length(TS)+1]] <- new_entries[[add]]
      }
    }
  }

  # Nested compilation-specific metadata becomes <compilation>_csm_<field>.
  # Every compilation's csm is expanded, never a subset: collapseTs() merges
  # what it is given, so extracting a partial view and collapsing it must not
  # be able to delete another compilation's metadata.
  TS <- expand_csm(TS)

  structure(TS,class = c("lipd_ts",class(list()))) %>%
  return()
}

extract=function(L, whichtables, mode, time){
  # Processes ONE dataset into multiple TimeSeries entries
  root <- list()

  ### TS META
  root[["mode"]] <- mode
  root[["timeID"]] <- time
  root[["whichtables"]] <-whichtables

  root <- extract_root(L, root)
  root <- extract_geo(L, root)
  root <- extract_pub(L, root)
  root <- extract_funding(L, root)

  # Now start processing the data tables and making TSOs
  new_tsos <- extract_pc(L, root, whichtables, mode)

  return(new_tsos)
}

extract_pc=function(L, root, whichtables, mode){
  TS <- list()
  # Creates TimeSeries entries from the target tables within ONE dataset
  pc <- "paleoData"
  if(mode == "chron"){
    pc <- "chronData"
  }

  #Loop through paleoData objects
  for(p1 in 1:length(L[[pc]])){
    if(whichtables %in% c("all", "meas")){
      if(length(L[[pc]][[p1]]$measurementTable) > 0){
        for(p2 in 1:length(L[[pc]][[p1]]$measurementTable)){
          TABLE = L[[pc]][[p1]]$measurementTable[[p2]]
          if(!is.null(TABLE)){
            current = root
            current[[paste0(mode,"Number")]] <- p1
            current[["tableNumber"]] <-p2
            TS = extract_table(TABLE, "meas", pc, TS, current)
          }
        }
      }
    }
    if(whichtables != "meas"){
      for(p2 in 1:length(L[[pc]][[p1]]$model)){
        # Get ONE model entry
        MODEL <- L[[pc]][[p1]]$model[[p2]]
        # Make a copy of root
        current = root
        # Get the method data, to pair with the ens and summ tables.
        current = extract_method(MODEL, current)
        # Process summaryTables as needed
        if(whichtables %in% c("all", "summ")){
          # loop for each summaryTable entry
          for(p3 in 1:length(MODEL$summaryTable)){
            TABLE <- MODEL$summaryTable[[p3]]
            if(!is.null(TABLE)){
              current[[paste0(mode,"Number")]] <- p1
              current[["modelNumber"]] <- p2
              current[["tableNumber"]] <- p3
              TS <- extract_table(TABLE, "summ", pc, TS, current)
            }
          }
        }
        if(whichtables %in% c("all", "ens")){
          # loop for each ensembleTable entry
          if(length(MODEL$ensembleTable) > 0){
            for(p3 in 1:length(MODEL$ensembleTable)){
              TABLE <- MODEL$ensembleTable[[p3]]
              if(!is.null(TABLE)){
                current[[paste0(mode,"Number")]] <- p1
                current[["modelNumber"]] <- p2
                current[["tableNumber"]] <- p3
                TS <- extract_table(TABLE, "ens", pc, TS, current)
              }
            }
          }
        }
      }
    }#end loop through paleo measurement tables
  }#end loop through paleoData objects

  return(TS)
}

extract_table=function(table_data, table_type, pc, TS, current){
  idx <- length(TS)
  current[["tableType"]] <- table_type
  # Extract all the special columns
  current = extract_special(table_data, current)
  # Extract all table root items. Anything that is not a column
  current <- extract_table_root(table_data, current, pc)

  # Do not exclude the special columns. We need time series entries for those as well. ALL columns.
  columnsToGrab = which(sapply(table_data,is.list))
  for(ctg in columnsToGrab){
    idx <- idx + 1
    ## Grab a column, and for the current root data. We'll add on the column data, and that's it! it'll be a full TSO
    column = table_data[[ctg]]
    current_fork = current
    current_fork = extract_column(column, current_fork, pc)
    TS[[idx]] <- current_fork
  }
  return(TS)
}


extract_special= function(table_data, current){
  # Special columns are copied into every time series entry of the table:
  # depth, and every time column, each with its units and time scale
  # (<name>TimeUnits, <name>TimeDatum, <name>TimeDirection, <name>TimeExponent,
  # <name>TimeSource).
  canonical <- c("age", "year", "depth", "ageEnsemble", "yearEnsemble")
  reserved <- c(names(current), "time", "mode", "tableType")
  tabNames <- names(table_data) %||% rep("", length(table_data))
  cols <- which(vapply(table_data, is.list, logical(1)) & nzchar(tabNames))
  fieldNames <- list()
  for(sc in cols){
    nm <- names(table_data)[sc]
    col <- table_data[[sc]]
    scale <- column_time_scale(col, nm)
    ci <- match(tolower(nm), tolower(canonical))
    if(!is.na(ci)){
      field <- canonical[ci]
    }else if(!is.null(scale)){
      field <- nm
    }else{
      next
    }
    if(field %in% reserved || startsWith(field, "time")){
      next
    }
    current[[paste0(field, "Units")]] <- col$units
    current[[field]] <- col$values
    if(!is.null(scale)){
      for(f in names(scale)){
        current[[paste0(field, "T", substring(f, 2))]] <- scale[[f]]
      }
    }
    fieldNames[[nm]] <- field
  }

  # The primary time axis: time is a copy of that column, and timeVariableName
  # points to it (getTsTime() reads the column, so edits to it are respected)
  timeCol <- identify_time_column(table_data)
  if(!is.null(timeCol)){
    current <- createTimeMetadata(current, timeCol$values, timeCol$scale,
                                  fieldNames[[timeCol$name]] %||% timeCol$variableName)
  }
  return(current)
}

#' Identify the primary time column of a measurement table
#'
#' Only time columns are candidates: columns named `age` or `year`, and
#' columns whose units are calendar time units (yr BP, ka, yr AD, CE, b2k,
#' ...), or that state their time scale. Ensembles are not candidates.
#' Among those it chooses, in priority order: a column flagged
#' `primaryAgeColumn`, then one flagged `isPrimary`, then a column named `age`,
#' then a column named `year`. (`isPrimary` usually marks the primary variable
#' of a table, such as depth or the proxy, so it is not trusted on its own.)
#' @keywords internal
#' @param table_data A measurement/summary table (named list of columns + root keys)
#' @return list(name, variableName, units, values, scale) for the chosen column, or NULL if none
identify_time_column <- function(table_data){
  isCol <- vapply(table_data, is.list, logical(1))
  cols <- which(isCol)
  if(length(cols) == 0){
    return(NULL)
  }
  colNames <- names(table_data)
  if(is.null(colNames)){
    colNames <- rep("", length(table_data))
  }

  vn <- vapply(cols, function(i){
    v <- table_data[[i]]$variableName
    if(is.null(v)){
      v <- colNames[i]
    }
    if(is.null(v) || length(v) == 0) NA_character_ else tolower(as.character(v)[[1]])
  }, character(1))

  scales <- lapply(cols, function(i) column_time_scale(table_data[[i]], colNames[i]))
  isTime <- vapply(seq_along(cols), function(k){
    vals <- table_data[[cols[[k]]]]$values
    !is.null(scales[[k]]) && !grepl("ensemble", vn[[k]]) && !is.matrix(vals) && !is.data.frame(vals)
  }, logical(1))

  flagged <- function(field){
    vapply(cols, function(i) is_primary_flag(table_data[[i]][[field]]), logical(1)) & isTime
  }
  primAge <- flagged("primaryAgeColumn")
  isPrim <- flagged("isPrimary")
  isAge <- vn %in% "age" & isTime
  isYear <- vn %in% "year" & isTime

  k <- NULL
  if(any(primAge)){
    k <- which(primAge)[[1]]
  } else if(any(isPrim)){
    k <- which(isPrim)[[1]]
  } else if(any(isAge)){
    k <- which(isAge)[[1]]
  } else if(any(isYear)){
    k <- which(isYear)[[1]]
  }

  if(is.null(k)){
    return(NULL)
  }
  col <- table_data[[cols[[k]]]]
  if(is.null(col$values)){
    return(NULL)
  }
  list(name = colNames[cols[[k]]],
       variableName = col$variableName %||% colNames[cols[[k]]],
       units = col$units,
       values = col$values,
       scale = scales[[k]])
}

#' Attach standardized time metadata to a time series entry
#' @keywords internal
#' @param current The (shared) time series entry being built
#' @param values The values of the identified time column
#' @param scale The column's time scale (from column_time_scale())
#' @param source The name of the entry field holding that column (timeVariableName)
#' @return current with time, timeUnits, timeDatum, timeDirection, timeExponent,
#'   timeSource, timeVariableName, timeMin and timeMax added
createTimeMetadata <- function(current, values, scale, source){
  current[["time"]] <- values
  current[["timeUnits"]] <- scale$timeUnits
  current[["timeDatum"]] <- scale$timeDatum
  current[["timeDirection"]] <- scale$timeDirection
  current[["timeExponent"]] <- scale$timeExponent
  current[["timeSource"]] <- scale$timeSource
  current[["timeVariableName"]] <- source

  vv <- suppressWarnings(as.numeric(unlist(values)))
  vv <- vv[is.finite(vv)]
  if(length(vv) > 0){
    current[["timeMin"]] <- min(vv)
    current[["timeMax"]] <- max(vv)
  }
  return(current)
}

#' Derive time datum/direction/exponent/units from a column's units and name
#' @keywords internal
#' @param variableName The variableName of the time column
#' @param units The units of the time column
#' @return list(timeUnits, timeDatum, timeDirection, timeExponent)
time_metadata_from_units <- function(variableName, units){
  u <- tolower(trimws(paste(units, collapse = " ")))
  vn <- tolower(trimws(paste(variableName, collapse = " ")))
  if(length(u) == 0 || is.na(u) || u %in% c("", "null", "na")){
    u <- NA_character_
  }

  # base-10 exponent of the units magnitude
  exponent <- 0
  if(!is.na(u)){
    if(grepl("\\bga\\b|gyr|giga", u)){
      exponent <- 9
    } else if(grepl("\\bma\\b|myr|mega", u)){
      exponent <- 6
    } else if(grepl("\\bka\\b|kyr|kilo", u)){
      exponent <- 3
    }
  }

  # default from variableName, then refine from units
  if(grepl("year", vn) || (!is.na(u) && grepl("\\bad\\b|\\bce\\b", u))){
    datum <- 0
    direction <- "prograde"
  } else {
    datum <- 1950
    direction <- "retrograde"
  }
  if(!is.na(u)){
    if(grepl("b2k", u)){
      datum <- 2000
      direction <- "retrograde"
    } else if(grepl("\\bbp\\b|before present", u)){
      datum <- 1950
      direction <- "retrograde"
    } else if(grepl("\\bbc\\b|\\bbce\\b|\\bad\\b|\\bce\\b", u)){
      datum <- 0
      direction <- "prograde"
    }
  }

  timeUnits <- standardize_time_units(exponent, direction, u)
  list(timeUnits = timeUnits, timeDatum = datum, timeDirection = direction, timeExponent = exponent)
}

#' Standardized time-units string
#' @keywords internal
#' @param exponent base-10 exponent of the units
#' @param direction "prograde" or "retrograde"
#' @param u lowercased original units string (may be NA)
#' @return a standardized units string
standardize_time_units <- function(exponent, direction, u){
  if(!is.na(u) && grepl("14c", u)){
    return("yr 14C BP")
  }
  if(direction == "prograde"){
    return("yr AD")
  }
  if(!is.na(u) && grepl("b2k", u)){
    return("yr b2k")
  }
  switch(as.character(exponent),
         "0" = "yr BP",
         "3" = "ka",
         "6" = "Ma",
         "9" = "Ga",
         "yr BP")
}

#' Is a column's primary flag truthy?
#' @keywords internal
#' @param x value of an isPrimary / primaryAgeColumn field
#' @return logical
is_primary_flag <- function(x){
  if(is.null(x) || length(x) == 0){
    return(FALSE)
  }
  x <- x[[1]]
  if(is.logical(x)){
    return(isTRUE(x))
  }
  if(is.numeric(x)){
    return(!is.na(x) && x != 0)
  }
  if(is.character(x)){
    return(tolower(trimws(x)) %in% c("true", "t", "yes", "y", "1", "primary"))
  }
  FALSE
}

#' Compute resolution statistics along a time axis and add hasResolution_* fields
#' @keywords internal
#' @param entry a time series entry (must contain a `time` field)
#' @param timeValues the time axis values
#' @param colValues optional column values; when the same length as timeValues,
#'   resolution is computed only where the column has finite data
#' @return entry with hasResolution_hasMinValue/hasMeanValue/hasMedianValue/hasMaxValue
#'   and hasResolution_units added
add_resolution <- function(entry, timeValues, colValues = NULL){
  t <- suppressWarnings(as.numeric(unlist(timeValues)))
  if(!is.null(colValues)){
    cv <- suppressWarnings(as.numeric(unlist(colValues)))
    if(length(cv) == length(t)){
      t <- t[is.finite(cv)]
    }
  }
  t <- sort(t[is.finite(t)])
  if(length(t) >= 2){
    d <- diff(t)
    entry[["hasResolution_hasMinValue"]] <- min(d)
    entry[["hasResolution_hasMaxValue"]] <- max(d)
    entry[["hasResolution_hasMeanValue"]] <- mean(d)
    entry[["hasResolution_hasMedianValue"]] <- stats::median(d)
    entry[["hasResolution_units"]] <- entry[["timeUnits"]]
  }
  return(entry)
}

#' Read the calculateResolution flag set by extractTs
#' @keywords internal
#' @return logical
get_calculate_resolution <- function(){
  if(exists("calculateResolution", envir = lipdEnv)){
    isTRUE(get("calculateResolution", envir = lipdEnv))
  } else {
    FALSE
  }
}


extract_column=function(column, current_fork, pc){

  #grab data and metadata from this column
  # Note: "number" is carried through (as paleoData_number/chronData_number) so that
  # collapseTs() can restore column ordering even without the stored original table.
  # The write path (jsons_split_csv.R) always recomputes number from column position,
  # so carrying it here never conflicts with what is written to disk.
  excludeColumn = c("tableName")

  # get any items that are NOT a list, and add them to this TS entry. i.e. anything that's NOT interpretation blocks or other indexed blocks.
  colGrab = which(!(names(column) %in% excludeColumn) & !sapply(column,is.list))
  #assign in needed column data and metadata
  for(colc in colGrab){
    current_fork[[paste0(pc, "_",names(column)[colc])]] = column[[colc]]
  }

  #look through subsequent lists for hierarchical indexed metadata - i.e. interpretation
  hierData = which(sapply(column,is.list))
  #loop through all of these.
  #Currently, this only handles numbered instances (like interpretation) at the second level...
  for(hi in hierData){
    thisHierData = column[[hi]]

    for(hieri in 1:length(thisHierData)){
      #is it an unnamed, instanced, list?
      if(is.null(names(thisHierData))){
        # yes, we want to add in a number:
        thdNumber = as.character(hieri)
      }else{
        # no, no number
        thdNumber = ""
      }

      if(!is.list(thisHierData[[hieri]])){
        #assign in non lists
        current_fork[[paste0(names(column)[hi],thdNumber,"_",names(thisHierData)[hieri])]] = thisHierData[[hieri]]
      }else{
        #grab everything inside that list
        doubleHierGrab = 1:length(thisHierData[[hieri]])

        #assign in
        for(dhieri in doubleHierGrab){
          # unnamed list, i.e. interpretation
          if(is.null(names(thisHierData[[hieri]]))){
            #if so, we want to add in a number:
            for(unni in 1:length(thisHierData[[hieri]])){
              for(inunni in 1:length(names(thisHierData[[hieri]][[dhieri]]))){
                current_fork[[paste0(names(column)[hi],thdNumber,"_",names(thisHierData)[hieri],as.character(unni),"_",names(thisHierData[[hieri]][[dhieri]])[inunni])]] = thisHierData[[hieri]][[dhieri]][[inunni]]
              }
            }

          }else{
            # named list, i.e. calibration | physicalSample | hasResolution
            current_fork[[paste0(names(column)[hi],thdNumber,"_",names(thisHierData[[hieri]])[dhieri])]] = thisHierData[[hieri]][[dhieri]]
          }

        }#end second hierarchy assignment loop
      }#end second hierarchy  loop
    }
  }#end hier data loop

  # Optionally (re)compute resolution for this column along the standardized time axis.
  # This overrides any hasResolution values carried in from the file, so the flag can be
  # used to refresh stale resolution statistics.
  if(get_calculate_resolution() && !is.null(current_fork[["time"]])){
    current_fork <- add_resolution(current_fork,
                                   current_fork[["time"]],
                                   current_fork[[paste0(pc, "_values")]])
  }
  return(current_fork)
}

# Extract the method data from a model, and flatten it for the TS
extract_method=function(model, root){
  if("method" %in% model){
    method <- model$method
    excludeMethod = c()
    metGrab = which(!(names(method) %in% excludeMethod) & !sapply(method,is.list))
    for(m in metGrab){#assign in needed paleo stuff
      root[[paste0("method_",names(method)[m])]] = method[[m]]
    }
  }
  return(root)
}

extract_table_root=function(table_data, current, pc){
  ##Paleo data table level
  #grab metadata from this measurement table
  excludePaleo = c()
  tableGrab = which(!(names(table_data) %in% excludePaleo) & !sapply(table_data,is.list))
  for(entry in tableGrab){#assign in needed paleo stuff
    current[[paste0(pc, "_",names(table_data)[entry])]] = table_data[[entry]]
  }
  return(current)
}

validate_parameters=function(D, L, whichtables, mode){

  # dataSetName not provided. Exit(1), we can't continue without it.
  if(!any(names(L)=="dataSetName")){
    stop(names(L),"has no dataSetName. This is forbidden.")
  }
  # The target paleo or chron is not provided. Exit(1), Cannot process what's not there.
  if(!any(names(L)=="paleoData") && mode == "paleo"){
    stop(paste(L$dataSetName),"has no paleoData. This is forbidden.")
  } else if(!any(names(L)=="chronData") && mode == "chron"){
    stop(paste(L$dataSetName),"has no chronData. This is forbidden.")
  }

  # Was a valid mode given?
  if(!(mode %in% c("paleo", "chron"))){
    stop("Mode must be either 'paleo' or 'chron'")
  }
  # Was a valid table type given?
  if(!(whichtables %in% c("all", "ens", "meas", "summ"))){
    stop("Try again: whichtables parameter must be 'all', 'ens', 'summ' or 'meas'")
  }

  return()
}

set_ts_lipd=function(L){
  # We want consistency across TMP storage. Create a hierarchy of "TMP_ts_storage$<timeID>$<dataSetName>$<data>...." regardless of single or multi dataset.
  if("dataSetName" %in% names(L)){
    # Single dataset. Create a DSN layer above the data before assigning to lipd Env
    D <- list()
    D[[L$dataSetName]] <- L
  } else {
    # Multi datasets are organized by DSN. No work needed
    D <- L
  }
  # Generate a timestamp
  # time_id = as.character(as.numeric(Sys.time()))
  time_id = format(Sys.time(), "%m%d%y-%H%M%S")

  # Look for an existing timeseries storage in the lipd space
  tmp_storage <- list()
  if(exists("TMP_ts_storage", where = lipdEnv)){
    tmp_storage <- get("TMP_ts_storage", envir=lipdEnv)
  }
  # assign data to lipd space
  tmp_storage[[time_id]] <- D
  assign("TMP_ts_storage", tmp_storage, envir=lipdEnv)

  return(time_id)
}

extract_root=function(L, root){
  ### ROOT
  excluderoot = c("@context")
  rootGrab = which(!(names(L) %in% excluderoot) & !sapply(L,is.list))
  if(any(names(L)=="changelog")){
    rootGrab <- c(rootGrab,which(names(L)=="changelog"))
  }
  for(b in rootGrab){#assign in needed rootlevel stuff
    root[[names(L)[b]]] = L[[b]]
  }
  return(root)
}

extract_funding=function(L,root){
  ### FUNDING
  for(fu in 1:length(L$funding)){
    FU = L$funding[[fu]]
    funGrab = which( (names(FU) %in% names(FU)) & !sapply(FU,is.list))#grab everything here
    for(ffu in funGrab){#assign in needed rootlevel stuff
      root[[paste0("funding",as.character(fu),"_",names(FU)[ffu])]]  = FU[[ffu]]
    }
  }
  return(root)
}

extract_pub=function(L,root){
  ### PUB
  # NOTE - I'm not currently differentiating between pub and dataPub. NPM 4.17.17
  for(pu in 1:length(L$pub)){
    PUB = L$pub[[pu]]
    #pull DOI out if needed
    if(any(names(PUB)=="identifier")){
      if(is.list(PUB$identifier)){
        PUB$doi = PUB$identifier[[1]]$id
      }
    }
    #pull out authors
    if(any(names(PUB)=="author")){
      if(is.list(PUB$author)){
        root[[paste0("pub",as.character(pu),"_author")]] = PUB$author
      }
    }else if(any(names(PUB)=="authors")){#this is here for common misterminology.
      if(is.list(PUB$authors)){
        root[[paste0("pub",as.character(pu),"_author")]] = PUB$authors
      }
    }

    pubGrab = which( (names(PUB) %in% names(PUB)) & !sapply(PUB,is.list))#grab everything here
    for(ppu in pubGrab){#assign in needed rootlevel stuff
      root[[paste0("pub",as.character(pu),"_",names(PUB)[ppu])]]  = PUB[[ppu]]
    }
  }
  return(root)
}

extract_geo=function(L,root){
  ### GEO
  excludeGeo = c("type")
  geoGrab = which(!(names(L$geo) %in% excludeGeo) & !sapply(L$geo,is.list))
  for(g in geoGrab){#assign in needed geo stuff
    root[[paste0("geo_",names(L$geo)[g])]] = L$geo[[g]]
  }
  return(root)
}

#' Split interpretation by scope
#' @description Renames `interpretationN_*` fields to `<scope>InterpretationN_*`
#'   (e.g. `climateInterpretation1_variable`, `isotopeInterpretation1_variable`),
#'   numbering the interpretations of each scope by their position within that
#'   scope. A missing scope counts as "climate".
#'
#'   The number is the interpretation's position, not its importance: it is not
#'   reordered by `rank`. Rank is carried through unchanged as its own field
#'   (`climateInterpretation2_rank`), so an interpretation curated second with
#'   rank 1 stays `climateInterpretation2`.
#' @export
#' @param TS a lipd_ts object
#' @import stringr
#' @return split TS
#' @export
splitInterpretationByScope <- function(TS){

  sTS <- TS

  for(i in 1:length(TS)){
    #how many interpretations?
    mts <- TS[[i]]
    tsNames <- names(mts)
    iNames <- tsNames[which(grepl("^interpretation\\d{1,}_",tsNames))]

    if(length(iNames) > 0){#there are some
      # the interpretation numbers present (they need not run 1..n)
      intNums <- sort(unique(as.numeric(str_match(iNames, "^interpretation(\\d+)_")[, 2])))
      nInt <- length(intNums)

      scopeType <- as.data.frame(matrix(NA,nrow = nInt,ncol = 2))
      for(j in seq_len(nInt)){
        n <- intNums[j]
        thisScope <- as.character(unlist(mts[[str_c("interpretation",as.character(n),"_scope")]]))[1]
        if(length(thisScope) == 0 || is.na(thisScope) || !nzchar(thisScope)){
          thisScope <- "climate"
        }

        scopeType[j,1] <- thisScope
        # count of interpretations so far with this scope
        scopeType[j,2] <- sum(thisScope==scopeType[,1],na.rm = T)

        #loop through all the variables and assign
        sch <- str_c("interpretation",as.character(n))
        # anchored, so interpretation1 doesn't also pick up interpretation10_*
        ti <-  tsNames[startsWith(tsNames, str_c(sch, "_"))]
        #remove scope from this
        # ti <- ti[-which(ti==str_c(sch,"_scope"))]


        #add them in
        for(v in ti){
          thisVar <- str_remove(v,sch)
          mts[[str_c(scopeType[j,1],"Interpretation",as.character(scopeType[j,2]),thisVar)]] <- mts[[v]]
          mts[[v]] <- NULL
        }

      }#end loop through interpretations

    }#end Has interpretations
    sTS[[i]] <- mts
  }#end loop through TS

  return(sTS)
}



#' Combine interpretations by scope
#' @export
#' @importFrom stats na.omit
#' @param sTS an interpretation-split TS object
#' @return a regular Timeseries structure
combineInterpretationByScope <- function(sTS){

  cTS <- sTS
  knownScopes = c('climate','isotope','ecology','chronology');

  for(i in 1:length(sTS)){
    mts <- sTS[[i]]

    fnames <- names(mts)
    # every scope present, known scopes first (so e.g. "environment" isn't dropped)
    found <- unique(na.omit(str_match(fnames, "^(.+?)Interpretation\\d+_")[, 2]))
    scopes <- c(intersect(knownScopes, found), sort(setdiff(found, knownScopes)))
    #remove any preexisting fields
    interpNames <- str_which(fnames,"^interpretation\\d{1,}_")
    if(length(interpNames) > 0){
      print("Removing 'interpretationX_*' fields, which we are about to create...")
      mts[interpNames] <- NULL
    }
    fnames <- names(mts)
    ti <- 0
    for(s in scopes){
      sts <- str_c(s,'Interpretation')

      #how many interpertaions with this scope

      onScope <- fnames[startsWith(fnames, sts)]
      nums <- sort(unique(as.numeric(na.omit(str_match(substring(onScope, nchar(sts) + 1), "^(\\d+)_")[, 2]))))
      if(length(nums) > 0){
        for(ni in nums){
          ti <- ti+1 #new interp number

          pre <- str_c(sts, as.character(ni))
          inames <- fnames[startsWith(fnames, str_c(pre, "_"))]
          for(ini in inames){
            varName <- substring(ini, nchar(pre) + 1)
            newName <- str_c("interpretation",as.character(ti),varName)
            mts[[newName]] <- mts[[ini]]
            mts[[ini]] <- NULL

          }
          mts[[str_c("interpretation",as.character(ti),"_scope")]] <- s

        }
      }

    }
    cTS[[i]] <- mts
  }

  return(cTS)
}
