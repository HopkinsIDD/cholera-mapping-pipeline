#' @export
#' @name time_unit_to_start_function
#' @title time_unit_to_start_function
#' @description Make a function that returns a date at the start of the appropriate time unit
#' @param unit Human readable string for unit of time aggregation
#' @return a function that returns a date at the start of the appropriate time unit
time_unit_to_start_function <- function(unit) {
  unit <- strsplit(unit, split = " ")[[1]]
  # Remove the 's' at the end of the unit
  unit <- gsub("s$", "", unit)
  unit_type <- unit[[2]]
  unit_count <- as.numeric(unit[[1]])
  
  
  changer <- list(year = function(x) {
    x <- x * unit_count
    return(as.Date(paste(x, "01", "01", sep = "-"), format = "%Y-%m-%d"))
  }, month = function(x) {
    x <- x * unit_count
    month <- ((x - 1) %% 12) + 1
    year <- (x - month) / 12
    return(as.Date(paste(year, month, "01", sep = "-"), format = "%Y-%m-%d"))
  }, isoweek = function(x) {
    x <- x * unit_count
    return(stop("Not yet written"))
  })
  return(changer[[unit_type]])
}

#' @export
#' @name time_unit_to_end_function
#' @title time_unit_to_end_function
#' @description Make a function that returns a date at the end of the appropriate time unit
#' @param unit Human readable string for unit of time aggregation
#' @return a function that returns a date at the end of the appropriate time unit
time_unit_to_end_function <- function(unit) {
  unit <- strsplit(unit, split = " ")[[1]]
  # Remove the 's' at the end of the unit
  unit <- gsub("s$", "", unit)
  unit_type <- unit[[2]]
  unit_count <- as.numeric(unit[[1]])
  
  
  changer <- list(year = function(x) {
    x <- x * unit_count
    return(as.Date(paste(x, "12", "31", sep = "-"), format = "%Y-%m-%d"))
  }, month = function(x) {
    x <- x * unit_count
    month <- ((x - 1) %% 12) + 1
    year <- (x - month) / 12
    return(as.Date(paste(year, month, lubridate::days_in_month(month), sep = "-"),
                   format = "%Y-%m-%d"
    ))
  }, isoweek = function(x) {
    x <- x * unit_count
    return(stop("Not yet written"))
  })
  return(changer[[unit_type]])
}

#' @export
#' @name time_unit_to_aggregate_function
#' @title time_unit_to_aggregate_function
#' @description Returns a function that converts dates into the correct time unit
#' @param unit Human readable string for unit of time aggregation
#' @return a function that converts dates into the correct time unit
time_unit_to_aggregate_function <- function(unit) {
  unit <- strsplit(unit, split = " ")[[1]]
  # Remove the 's' at the end of the unit
  unit <- gsub("s$", "", unit)
  unit_type <- unit[[2]]
  unit_count <- as.numeric(unit[[1]])
  
  changer <- list(year = function(x) {
    return(floor(lubridate::year(x) / unit_count))
  }, month = function(x) {
    return(floor((12 * lubridate::year(x) + lubridate::month(x)) / unit_count))
  }, isoweek = function(x) {
    return(stop("Not yet written"))
  })
  return(changer[[unit_type]])
}

#' @export
#' @name case_definition_to_column_name
#' @title case_definition_to_column_name
#' @description Turns human readable types of cholera case definitions into taxdat codes
#' @param type string of type
#' @param database Whether or not we're using the database
#' @param sql logical for whether data is pulled from sql
#' @return string of column names in the data taxonomy data frame.
case_definition_to_column_name <- function(type, database = FALSE, sql = FALSE) {
  if ((!database) & (!sql)) {
    warning("The svn column names are deprecated, please use database column names.")
    changer <- c(suspected = "sCh", confirmed = "cCh", presence = c(
      "sCh", "sCh_R",
      "sCh_L", "cCh", "cCh_L", "cCh_R", "deaths", "deaths_L", "deaths_R"
    ))
  } else if ((database) & (!sql)) {
    changer <- c(
      suspected = "attributes.fields.suspected_cases", confirmed = "attributes.fields.confirmed_cases",
      presence = c(
        "attributes.fields.suspected_cases", "attributes.fields.suspected_cases_R",
        "attributes.fields.suspected_cases_L", "attributes.fields.confirmed_cases",
        "attributes.fields.confirmed_cases_L", "attributes.fields.confirmed_cases_R",
        "attributes.fields.deaths", "attributes.fields.deaths_L", "attributes.fields.deaths_R"
      )
    )
  } else if ((!database) & (sql)) {
    changer <- c(
      suspected = "suspected_cases", confirmed = "confirmed_cases",
      presence = c(
        "suspected_cases", "suspected_cases_R", "suspected_cases_L",
        "confirmed_cases", "confirmed_cases_L", "confirmed_cases_R", "deaths",
        "deaths_L", "deaths_R"
      )
    )
  }
  return(changer[type])
}

#' @export
#' @name reduce_sf_vector
#' @title reduce_sf_vector
#' @description recursively rbind a list of sf objects
#' @param vec a vector/list of sf objects
#' @return a single sf object which contains all the rows bound together
reduce_sf_vector <- function(vec) {
  if (length(vec) == 0) {
    return(sf::st_sf(sf::st_sfc()))
  }
  if (is.null(names(vec))) {
    names(vec) <- 1:length(vec)
  }
  if (length(names(vec)) != length(vec)) {
    names(vec) <- 1:length(vec)
  }
  k <- 1
  all_columns <- unlist(vec, recursive = FALSE)
  split_names <- strsplit(names(all_columns), ".", fixed = TRUE)
  column_names <- sapply(split_names, function(x) {
    x[[2]]
  })
  geom_columns <- which(column_names == "geometry")
  geometry <- sf::st_as_sfc(unlist(all_columns[geom_columns], recursive = FALSE))
  rc <- sf::st_sf(geometry)
  frame_only <- dplyr::bind_rows(lapply(vec, function(x) {
    x <- as.data.frame(x)
    x <- x[-grep("geometry", names(x))]
    return(x)
  }))
  rc <- dplyr::bind_cols(rc, frame_only)
  return(rc)
}

#' @title Rename cholera data columns
#' @description Renames the columns of the data pulled either from the the
#' API staging database or by SQL from taxdat
#'
#' @param database_df Data who's columns are to be modified
#' @param source Whether the source is the staging database (sing the API) or taxdat (using SQL).
#' @details source is one of 'api' or 'sql'
#' @return the renamed dataframe
#' @export
rename_database_fields <- function(database_df, source = "api") {
  if (source == "api") {
    new_database_df <- database_df %>%
      dplyr::rename(
        TL = attributes.time_left, TR = attributes.time_right,
        is_primary = attributes.primary, is_phantom = attributes.phantom,
        locationPeriod_id = attributes.id, OC_UID = relationships.observation_collection.data.id,
        location_name = attributes.location_name
      )
  } else if (source == "sql") {
    new_database_df <- database_df %>%
      dplyr::rename(
        TL = time_left, TR = time_right, is_primary = primary,
        is_phantom = phantom, locationPeriod_id = location_period_id, OC_UID = observation_collection_id,
        location_name = location_name
      )
  } else {
    stop("Source needs to be one of 'api', 'sql', found ", source)
  }
  # names(new_database_df) <- gsub('attributes.fields.', '',
  # names(new_database_df)) names(new_database_df) <- gsub('attributes.', '',
  # names(new_database_df))
  return(new_database_df)
}


#' @description Flatten the result of a json query into an unnested data frame.  Similar to jsonlite::flatten, but with some tweaks to make it work better for our use case.
#' @param json_results A listlike object convertible to a data frame coming from an api query
#' @results a data frame that matches an unrolled version of json_results
flatten_json_result <- function(json_results) {
  if (!is.data.frame(json_results)) {
    json_results <- as.data.frame(json_results)
  }
  json_results <- jsonlite::flatten(json_results)
  for (colname in names(json_results)) {
    if (mode(json_results[[colname]]) == "list") {
      if ((max(sapply(json_results[[colname]], length)) == 1)) {
        json_results[[colname]] <- sapply(json_results[[colname]], function(x) {
          return(ifelse(length(x) == 1, x, NA))
        })
      }
    }
  }
  return(json_results)
}

## JSON API interface to database
#' @name read_taxonomy_data_api
#' @title read_taxonomy_data_api
#' @export read_taxonomy_data_api
#' @description This function accesses the cholera-taxonomy stored
#'   at https://cholera-taxonomy.middle-distance.com pulls
#'   data based on function parameters, links it together, and
#'   transforms it into a simple features object (sf).
#' @param username The username for a user of the database
#' @param api_key A working api.key for the user of the database
#' @param locations A vector of locations to pull observations from (should be in the form who_region::ISO_L1::ISO_A2_...)
#' @param time_left First time for observations
#' @param time_right Last time for observations
#' @param uids unique observation collections ids to pull
#' @param website Which website to pull from (default is cholera-taxonomy.middle-distance.com)
#' @return An sf object containing data pulled from the database
read_taxonomy_data_api <- function(username, api_key, locations = NULL, time_left = NULL,
                                   time_right = NULL, uids = NULL, website = "https://cholera-taxonomy.middle-distance.com/") {
  
  ## First, we want to set up the https POST request.  We make a list
  ## containing the arguments for the request: If the API changes, we will
  ## just need to change this list
  api_type <- ""
  if (is.null(uids)) {
    api_type <- "by_location"
    if (length(locations) == 1) {
      locations <- c(locations, locations)
    }
    
    ## Prevent continents, or too many countries
    if (any(!grepl("::", locations))) {
      stop("Trying to pull data for a continent is not allowed")
    }
    if ((sum(stringr::str_count(string = unique(locations), pattern = "::") ==
             1) > 2)) {
      stop("Trying to pull data for more than 2 countries at a time is not allowed")
    }
    
    https_post_argument_list <- list(email = username, api_key = api_key, locations = gsub(
      "::",
      " ", locations
    ), time_left = time_left, time_right = time_right)
  } else if (is.null(locations) && is.null(time_left) && is.null(time_right)) {
    api_type <- "by_observation_collections"
    https_post_argument_list <- list(email = username, api_key = api_key, observation_collection_ids = uids)
  } else {
    stop("Not supported")
  }
  
  website <- paste0(website, "/api/v1/observations/", api_type)
  
  ## Every object in R is a vector, even the primitives.  For example,
  ## c(1,5,6) is of type integer.  Because of this, we need to explicitly
  ## tell the JSON parser to treat vectors of length 1 differently.  The
  ## option for this is auto_unbox = T
  json <- jsonlite::toJSON(https_post_argument_list, auto_unbox = T)
  ## Message prints a message to the user.  It's somewhere between a warning
  ## and a normal print.  In this case, this function might take a while to
  ## run, so we let the user know up front.
  message("Fetching results from JSON API")
  
  ## This is the line that actually fetches the results.  The syntax for
  ## adding headers is a little weird.  The function add_headers takes named
  ## arguments and returns whatever the arguments to POST are supposed to be.
  ## body is the body encode is the transformation to perform on the body to
  ## make it into text
  results <- httr::POST(website, httr::add_headers(`Content-Type` = "application/json"),
                        body = json, encode = "form"
  )
  
  ## Now we process the status code to make sure that things are working
  ## correctly
  code <- httr::status_code(results)
  ## Right now, anything that isn't correct is an error
  if (code != 200) {
    stop(paste("Error: Status Code", code))
  }
  
  ## Next we extract just the content of the results
  original_results_data <- httr::content(results)
  ## This returns something correct, but the formatting is really odd.  It is
  ## a little messy, but instead of debugging the formatting, for now I'm
  ## converting to json and back, which fixes the problems.
  jsondata <- rjson::toJSON(original_results_data)
  if (!jsonlite::validate(jsondata)) {
    stop("Could not validate json response")
  }
  results_data <- jsonlite::fromJSON(jsondata)
  
  ## Now we have the results of the api data as a nested list.  We want to do
  ## the following in no particular order for the observations, we want to
  ## turn them into a data frame with one row per observation for the
  ## location_periods, we want to turn them into a geometry object and link
  ## them to the observations
  
  ## We start with the observations The | operator is logical or The results
  ## should have observations The observations should have data The data
  ## should be the only thing in observations
  if ((!("observations" %in% names(results_data))) | (!("data" %in% names(results_data[["observations"]]))) |
      (length(results_data[["observations"]]) > 1)) {
    stop("Could not parse results properly.  Contact package maintainer")
  }
  results_data[["observations"]] <- flatten_json_result(results_data[["observations"]][["data"]])
  
  observation_collections_present <- FALSE
  ## The results should have observations The observations should have data
  ## The data should be the only thing in observations
  if (("observation_collections" %in% names(results_data)) && ("data" %in% names(results_data[["observation_collections"]])) &&
      (length(results_data[["observation_collections"]]) == 1)) {
    results_data[["observation_collections"]] <- flatten_json_result(results_data[["observation_collections"]][["data"]])
    observation_collections_present <- TRUE
  }
  
  ## Check to make sure that the number of ids and number of rows match
  if (!length(unique(results_data$observations$id)) == nrow(results_data$observations)) {
    stop("Could not parse results properly.  Contact package maintainer")
  }
  
  ## Now we want to handle the location periods We need to process these
  ## individually, so we'll loop over location periods to extract the
  ## geojsons We use the original_results_data here, since the formatting
  ## transformation we did earlier prevents this code from working
  tmp_results <- original_results_data[["location_periods"]][["data"]]
  all_shape_ids <- sapply(original_results_data$location_periods$included, function(x) {
    x$id
  })
  all_locations <- list() # This will be a list of the geojson objects
  if (length(tmp_results) > 0) {
    for (idx in 1:length(tmp_results)) {
      message(paste(idx, "/", length(tmp_results)))
      
      ## We process the geojson in three pieces.  #1. Extract the json
      ## string #2.  Convert to sf object #3. Add to location list Ignore
      ## NULL elements.  Undefined list elements default to NULL anyway
      
      ## Determine which shape we are working with
      shape_id <- tmp_results[[idx]][["relationships"]][["shape"]][["data"]][["id"]]
      this_shape_index <- match(shape_id, all_shape_ids)
      unformatted_geojson <- original_results_data[["location_periods"]][["included"]][[this_shape_index]][["attributes"]][["simple_shape"]] # 1.
      if (is.null(unformatted_geojson)) {
        all_locations[[idx]] <- sf::st_sf(geometry = sf::st_sfc(sf::st_point()))
        next
      }
      sf_geojson <- geojsonsf::geojson_sf(unformatted_geojson) # 2.
      all_locations[[idx]] <- sf_geojson # 3.
    }
  }
  ## reduce_sf_vector turns a list of sf objects into a single sf object
  ## containing the same information
  locations_sf <- taxdat::reduce_sf_vector(all_locations)
  ## We are going to take our properly formatted geojson files and replace
  ## the badly formatted ones
  results_data$location_periods$data$geojson <- NULL
  results_data$location_periods$data$attributes$geojson <- NULL
  
  results_data$location_periods <- flatten_json_result(results_data$location_periods$data)
  if (nrow(results_data$location_periods) > 0) {
    results_data$location_periods$sf_id <- seq_len(nrow(results_data$location_periods))
  }
  results_data$observations$attributes.location_period_id <- as(
    results_data$observations$attributes.location_period_id,
    class(results_data$location_periods$id)
  )
  
  ## We then join (as in sql) by the location_periods with the observations
  ## by location_period_id
  all_results <- results_data$observations
  if (observation_collections_present && (nrow(all_results) > 0) && (nrow(results_data$observation_collections) >
                                                                     0)) {
    all_results <- dplyr::left_join(results_data$observations, results_data$observation_collections,
                                    by = c(
                                      relationships.observation_collection.data.id = "id" # lhs column name = rhs column name
                                    )
    )
  }
  if ((nrow(all_results) > 0) && (nrow(results_data$location_periods) > 0)) {
    all_results <- dplyr::left_join(all_results, results_data$location_periods,
                                    by = c(
                                      attributes.location_period_id = "id" # lhs column name = rhs column name
                                    )
    )
  }
  
  geoinput <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(1 * c(NA, NA))))$geometry
  if (nrow(all_results) == 0) {
    geoinput <- geoinput[0]
  }
  all_results$geojson <- geoinput
  all_results$geojson[!is.na(all_results$sf_id)] <- locations_sf$geometry[all_results[!is.na(all_results$sf_id), ][["sf_id"]]]
  return(sf::st_sf(all_results, sf_column_name = "geojson"))
}

#' @title Pull taxonomy data
#' @description Pulls data from the taxonomy database
#'
#' @param username taxonomy username
#' @param api_key A working api.key for the user of the database
#' @param password taxonomy password
#' @param locations list of locations to pull. For now this only supports country ISO codes.
#' @param time_left  left bound for observation times (in date format)
#' @param time_right right bound for observation times (in date format)
#' @param uids list of unique observation collection ids to pull
#' @param website Which website to pull from (default is cholera-taxonomy.middle-distance.com)
#' @param source whether to pull data from the website or using sql on idmodeling2.
#' Needs to be one of 'api' or 'sql'.
#'
#' @details This is a wrapper which calls either read_taxonomy_data_api or
#' read_taxonomy_data_sql depending on the source that the user specifies.
#' @return An sf object containing data pulled from the database
#' @export
pull_taxonomy_data <- function(username, password, locations = NULL, time_left = NULL,
                               time_right = NULL, uids = NULL, website = "",
                               source) {
  if (missing(source) | is.null(source)) {
    stop("No source specified to pull taxonomy data, please specify one of 'api' or 'sql'.")
  }
  
  if (source == "api") {
    if (website == "") {
      website <- "https://cholera-taxonomy.middle-distance.com/"
    }
    if (missing(username) | missing(password) | is.null(username) | is.null(password) | (website == "")) {
      stop("Trying to pull data from API, please provide username and api_key.")
    }
    
    if (!is.null(time_left)) {
      time_left <- as.character(time_left)
    }
    
    
    if (!is.null(time_right)) {
      time_right <- as.character(time_right)
    }
    
    # Return API data pull
    rc <- read_taxonomy_data_api(
      username = username, 
      api_key = password, 
      locations = locations,
      time_left = time_left, 
      time_right = time_right,
      uids = uids, website = website
    )
  } else if (source == "sql") {
    if (website == "") {
      website <- "db.cholera-taxonomy.middle-distance.com"
    }
    if (missing(username) | missing(password) | is.null(username) | is.null(password) | (website == "")) {
      stop("Trying to pull data using sql on idemodelin2, please provide database username and password.")
    }
    
    # Return SQL data pull
    rc <- read_taxonomy_data_sql(
      username = username, password = password, locations = locations,
      time_left = time_left, time_right = time_right, uids = uids, host = website
    )
    rc$attributes.fields.suspected_cases <- rc$suspected_cases
    rc$attributes.fields.confirmed_cases <- rc$confirmed_cases
    rc$attributes.fields.location_id <- rc$location_id
    rc$attributes.location_period_id <- rc$location_period_id
  } else {
    stop("Parameter 'source' needs to be one of 'api' or 'sql'.")
  }
  
  if (nrow(rc) == 0) {
    if (!is.null(uids)) {
      err_mssg <- paste("in uids", paste(uids, collapse = ","))
    } else if (!is.null(locations)) {
      err_mssg <- paste("in locations", paste(locations, collapse = ","))
    } else {
      err_mssg <- ""
    }
    stop("Didn't find any data ", err_mssg, " in time range [", ifelse(is.null(time_left),
                                                                       "-Inf", as.character(time_left)
    ), " - ", ifelse(is.null(time_right),
                     "-nf", as.character(time_right)
    ), "]")
  }
  return(rc)
}


#' @title Taxonomy SQL data pull
#' @description Extracts observations for a set of locations from the taxonomy
#' PostgreSQL database using SQL. The database is selected with \code{dbname}:
#' "CholeraTaxonomy_production" (default) or "CholeraTaxonomy_staging".
#'
#' @details Self-contained by design: this function calls no other function of
#' the package. Changes compared with the previous version:
#' \itemize{
#'   \item Geometry: output contract unchanged (sf object, geometry in column
#'     \code{geojson}), but shapes are now fetched ONCE per distinct
#'     location_period_id in a second query and attached in R, instead of
#'     being joined in SQL and transferred again for every observation.
#'     Observations without location_period_id, or whose
#'     shape is NULL in the database, get an empty geometry, as before.
#'   \item CRS: EPSG:4326 as returned by the database (unchanged); set
#'     explicitly only as a safeguard if the database ever stops declaring it.
#'   \item Geography: EXISTS on location_hierarchies instead of a JOIN, so an
#'     observation is returned once even when several requested locations are
#'     nested ancestors of it (previously duplicated).
#'   \item Location name: resolved through location_period_id first (dated,
#'     consistent with administrative boundary changes and with the geometry,
#'     which joins on location_period_id only), then through
#'     observations.location_id as fallback; new column
#'     \code{location_via_fallback}, returned only with \code{metadata = TRUE}.
#'   \item Safeguard: the function stops if an observation is returned more
#'     than once (cannot happen with the current query; would reveal a
#'     schema change).
#'   \item Dates: Date, POSIXt or strict "YYYY-MM-DD" string only (ambiguous
#'     formats such as "04/03/2017" are rejected); bound as query parameters
#'     instead of being pasted into the SQL string.
#'   \item Connection always closed, including on error.
#'   \item Local connection (host = "localhost" with empty password) fixed: the
#'     previous version referenced an undefined variable \code{website}.
#'   \item Rows ordered by observation_collection_id, then id (deterministic).
#'   \item Arguments validated before connecting (ids, dates, bound order,
#'     flags); argument errors have class \code{taxdat_arg_error}. An
#'     unrecognised unified_dataset_behaviour now raises a warning.
#' }
#' Unchanged: filters on time, uids, collection status and unified datasets,
#' and their defaults. Observations without location_id are still excluded
#' (they cannot match the geographic filter).
#'
#' @param username taxonomy database username
#' @param password taxonomy database password (may be empty only when
#'   host = "localhost", for a local socket connection)
#' @param locations numeric vector of location ids (ancestor ids). Mandatory.
#' @param time_left left bound for observation times (Date, POSIXt or
#'   "YYYY-MM-DD"); keeps observations with time_left >= time_left
#' @param time_right right bound for observation times (Date, POSIXt or
#'   "YYYY-MM-DD"); keeps observations with time_right <= time_right
#' @param uids vector of observation_collection ids to restrict the pull to
#' @param discard_incomplete_observation_collections if TRUE (default),
#'   excludes collections with status initialized, validated or inprogress
#' @param unified_dataset_behaviour how to handle unified observation
#'   collections (OCs). Unified OCs are cleaner versions of existing OCs: they
#'   duplicate observations already present in those OCs, so keeping both would
#'   double count them, which is why the default is to drop them. "drop"
#'   (default) excludes unified OCs, "keep" keeps only them, any other value
#'   disables the filter.
#' @param host database host
#' @param dbname name of the taxonomy database to query. Either
#'   "CholeraTaxonomy_production" (default) or "CholeraTaxonomy_staging".
#'   A message tells the user which database is being queried.
#' @param metadata if TRUE, adds the traceability column
#'   \code{location_via_fallback} (TRUE when the location name could only be
#'   resolved through observations.location_id). Default FALSE: not returned.
#' @return An sf object, one row per observation; identifiers as text;
#'   geometry in column \code{geojson}.
#' @seealso \code{\link{pull_taxonomy_data}}
#' @export
read_taxonomy_data_sql <- function(username, password, locations = NULL,
                                   time_left = NULL, time_right = NULL,
                                   uids = NULL,
                                   discard_incomplete_observation_collections = TRUE,
                                   unified_dataset_behaviour = "drop",
                                   host = "db.cholera-taxonomy.middle-distance.com",
                                   dbname = "CholeraTaxonomy_production",
                                   metadata = FALSE) {

  # ---- Argument checks (all done before opening any connection) -------------
  # Every argument error carries the class "taxdat_arg_error", so that callers
  # and tests can tell a bad call apart from a connection or query failure.
  arg_error <- function(...) {
    stop(errorCondition(paste0(...), class = "taxdat_arg_error", call = NULL))
  }

  # Positive whole-number ids, given as numbers or as digit-only strings
  is_valid_ids <- function(x) {
    if (is.numeric(x)) {
      length(x) > 0 && all(is.finite(x)) && all(x > 0) && all(x == round(x))
    } else if (is.character(x)) {
      length(x) > 0 && !anyNA(x) && all(grepl("^[1-9][0-9]*$", x))
    } else {
      FALSE
    }
  }
  is_single_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x)

  # Database selection: only the two known taxonomy databases are accepted, so
  # that a typo cannot silently point the pull at an unintended database.
  allowed_dbnames <- c("CholeraTaxonomy_production", "CholeraTaxonomy_staging")
  if (!is_single_string(dbname) || !(dbname %in% allowed_dbnames)) {
    arg_error("dbname must be one of: ",
              paste0("'", allowed_dbnames, "'", collapse = ", "), ".")
  }
  # Tell the user which database is queried: "production" or "staging"
  message("-- Pulling data from the taxonomy '", sub("^CholeraTaxonomy_", "", dbname),
          "' database (", dbname, ") with SQL")

  # Credentials: single non-missing strings, username non-empty
  if (missing(username) || missing(password) ||
      !is_single_string(username) || !is_single_string(password) ||
      !nzchar(username)) {
    arg_error("Please provide username and password to connect to the taxonomy database.")
  }
  # Empty password is only meaningful for a local socket connection
  use_local_socket <- identical(host, "localhost") && !nzchar(password)
  if (!nzchar(password) && !use_local_socket) {
    arg_error("Empty password is only allowed with host = 'localhost'.")
  }

  # Geography: mandatory numeric location ids
  if (is.null(locations)) {
    arg_error("Please use a containing location as the location. Locations can't be NULL.")
  }
  if (!is.numeric(locations)) {
    arg_error("SQL access by location name is not yet implemented")
  }
  if (!is_valid_ids(locations)) {
    arg_error("locations must be positive whole numbers (location ids), without NA.")
  }

  # Observation collections: optional ids (numbers or digit strings)
  if (!is.null(uids) && !is_valid_ids(uids)) {
    arg_error("uids must be positive whole ids (numbers or digit strings), without NA.")
  }

  # Governance flags
  if (!is.logical(discard_incomplete_observation_collections) ||
      length(discard_incomplete_observation_collections) != 1 ||
      is.na(discard_incomplete_observation_collections)) {
    arg_error("discard_incomplete_observation_collections must be TRUE or FALSE.")
  }
  if (!is.logical(metadata) || length(metadata) != 1 || is.na(metadata)) {
    arg_error("metadata must be TRUE or FALSE.")
  }

  if (!(is.character(unified_dataset_behaviour) &&
        length(unified_dataset_behaviour) == 1 &&
        unified_dataset_behaviour %in% c("drop", "keep"))) {
    # Documented behaviour (any other value disables the filter) is kept for
    # backward compatibility, but made visible: a typo such as "Drop" would
    # otherwise silently include unified datasets.
    warning("unified_dataset_behaviour is neither 'drop' nor 'keep': ",
            "the unified-dataset filter is disabled.")
  }

  # Local date validator, defined inside the function on purpose: it is not a
  # package-level object, so it cannot clash with helpers defined elsewhere.
  # Returns NULL or a "YYYY-MM-DD" string.
  to_iso_date <- function(x, arg_name) {
    if (is.null(x)) return(NULL)
    if (length(x) != 1 || is.na(x)) {
      arg_error(arg_name, " must be a single, non-missing date.")
    }
    if (inherits(x, c("Date", "POSIXt"))) {
      # format() keeps the object's own time zone (as.Date() would use UTC)
      return(format(x, "%Y-%m-%d"))
    }
    if (is.character(x) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) {
      d <- as.Date(x, format = "%Y-%m-%d")  # explicit format: 2017-02-30 -> NA
      if (is.na(d)) arg_error(arg_name, " is not a valid calendar date: ", x)
      return(format(d, "%Y-%m-%d"))
    }
    arg_error(arg_name, " must be a Date, a POSIXt or a 'YYYY-MM-DD' string.")
  }
  time_left  <- to_iso_date(time_left,  "time_left")
  time_right <- to_iso_date(time_right, "time_right")
  if (!is.null(time_left) && !is.null(time_right) &&
      as.Date(time_left) > as.Date(time_right)) {
    arg_error("time_left (", time_left, ") is after time_right (", time_right, ").")
  }
  # Keep the "No time filters" prefix: matched by tests/testthat
  if (is.null(time_left))  warning("No time filters: time_left is NULL.")
  if (is.null(time_right)) warning("No time filters: time_right is NULL.")
  if (is.null(uids))       warning("No uid filters.")

  # ---- Connection, always closed (also on error) ----------------------------
  conn_args <- list(
    RPostgres::Postgres(),
    dbname = dbname,
    user   = username,
    port   = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
  )
  if (!use_local_socket) {
    # Remote connection; without host/password RPostgres uses the local socket
    conn_args <- c(conn_args, list(host = host, password = password))
  }
  conn <- do.call(DBI::dbConnect, conn_args)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  # ---- Filters (user values are bound by glue_sql, never pasted) ------------
  filters <- c(
    # Geography: EXISTS never duplicates rows (a JOIN does with nested ancestors)
    paste("EXISTS (SELECT 1 FROM location_hierarchies h",
          "WHERE h.descendant_id = o.location_id",
          "AND h.ancestor_id IN ({locations*}))"),
    if (!is.null(time_left))  "o.time_left >= {time_left}::date",
    if (!is.null(time_right)) "o.time_right <= {time_right}::date",
    if (!is.null(uids))       "o.observation_collection_id IN ({uids*})",
    if (isTRUE(discard_incomplete_observation_collections)) {
      paste("(oc.status != 'initialized') AND (oc.status != 'validated')",
            "AND (oc.status != 'inprogress')")
    },
    if (identical(unified_dataset_behaviour, "drop")) {
      "((oc.unified IS NULL) OR (oc.unified != 't'))"
    } else if (identical(unified_dataset_behaviour, "keep")) {
      "((oc.unified IS NOT NULL) AND (oc.unified))"
    }
  )

  # ---- Query ------------------------------------------------------------------
  # Location name: location period first, observations.location_id as fallback.
  # No geometry in this query: shapes are fetched once per location period
  # in a second query below, then attached in R.
  query <- paste(
    "SELECT",
    "  o.id::text                        AS id,",
    "  o.observation_collection_id::text AS observation_collection_id,",
    "  o.time_left, o.time_right,",
    "  o.suspected_cases, o.confirmed_cases, o.deaths,",
    "  o.phantom, o.\"primary\" AS \"primary\",",
    "  COALESCE(l_via_lp.qualified_name, l_direct.qualified_name) AS location_name,",
    "  (l_via_lp.qualified_name IS NULL",
    "   AND l_direct.qualified_name IS NOT NULL)                  AS location_via_fallback,",
    "  o.location_id::text        AS location_id,",
    "  o.location_period_id::text AS location_period_id",
    "FROM observations o",
    "JOIN observation_collections oc ON oc.id = o.observation_collection_id",
    "LEFT JOIN location_periods lp   ON lp.id = o.location_period_id",
    "LEFT JOIN locations l_via_lp    ON l_via_lp.id = lp.location_id",
    "LEFT JOIN locations l_direct    ON l_direct.id = o.location_id",
    "WHERE", paste(filters, collapse = " AND "),
    "ORDER BY o.observation_collection_id, o.id"
  )
  query <- glue::glue_sql(query, .con = conn,
                          locations = locations, uids = uids,
                          time_left = time_left, time_right = time_right)

  observations <- DBI::dbGetQuery(conn, query)

  if (nrow(observations) == 0) {
    stop("No observations found for the given filters.")
  }

  # ---- Invariant: one row per observation -----------------------------------
  # Guaranteed by the EXISTS geographic filter and the many-to-one joins;
  # a failure here means the schema has changed.
  if (anyDuplicated(observations$id) > 0) {
    n_dup <- sum(duplicated(observations$id))
    stop(n_dup, " duplicated observation rows: unexpected, check the joins ",
         "on location_periods and locations.")
  }

  # ---- Geometry: one fetch per distinct location period, attached in R ------
  # shapes.location_period_id has a unique index: at most one shape per period.
  # Bound as numbers so that the index on the bigint column is used.
  lp_ids <- unique(observations$location_period_id[!is.na(observations$location_period_id)])
  shapes <- NULL
  if (length(lp_ids) > 0) {
    shape_query <- glue::glue_sql(
      paste("SELECT sh.location_period_id::text AS location_period_id,",
            "sh.shape AS geojson",
            "FROM shapes sh",
            "WHERE sh.location_period_id IN ({lp_ids*})"),
      .con = conn, lp_ids = as.numeric(lp_ids))
    shapes <- suppressWarnings(sf::st_read(conn, query = shape_query))
    # st_read returns a plain data.frame when no row has a geometry
    if (!inherits(shapes, "sf") || nrow(shapes) == 0) shapes <- NULL
  }

  # Geometry vector: fetched shapes + one empty geometry (last position) used
  # for observations without location_period_id or without a shape.
  empty_geom <- sf::st_sfc(sf::st_geometrycollection())
  if (is.null(shapes)) {
    geoms  <- empty_geom
    lp_key <- character(0)
  } else {
    shape_geoms <- sf::st_geometry(shapes)
    sf::st_crs(empty_geom) <- sf::st_crs(shape_geoms)  # c() requires the same CRS
    geoms  <- c(shape_geoms, empty_geom)
    lp_key <- shapes$location_period_id
  }
  idx <- match(observations$location_period_id, lp_key)
  idx[is.na(idx)] <- length(geoms)
  # Subsetting repeats references to the same geometry objects; it does not
  # transfer or decode them again.
  observations <- sf::st_sf(observations, geojson = geoms[idx])

  # ---- CRS: not declared at column level in the database; geometries are WGS84
  if (is.na(sf::st_crs(observations))) {
    sf::st_crs(observations) <- 4326
  }

  # Traceability column: only returned on request (the geometry is kept)
  if (!isTRUE(metadata)) observations$location_via_fallback <- NULL

  observations
}

#' @title Taxonomy SQL data pull
#' @description Extracts data for a given set of country using SQL from the taxonomy
#' postgresql database stored on idmodeling2
#'
#' @param username taxonomy username
#' @param password taxonomy password
#' @param locations list of locations to pull. For now this only supports country ISO codes.
#' @param time_left  left bound for observation times (in date format)
#' @param time_right right bound for observation times (in date format)
#' @param uids list of unique observation collection ids to pull
#' @param discard_incomplete_observation_collections whether to discard incomplete observation collections (default is TRUE)
#' @param unified_dataset_behaviour whether to keep, drop or select unified observation collections (default is drop)
#' @param remove_private whether observations are from public data source
#'
#' @details Code follows taxdat::read_taxonomy_data_sql template.
#' @return A data frame object containing data extracted from the database
#' @export
read_taxonomy_observations_sql <- function(username, password, locations = NULL, time_left = NULL,
                                   time_right = NULL, uids = NULL, 
                                   discard_incomplete_observation_collections = TRUE, 
                                   unified_dataset_behaviour = "drop", 
                                   remove_private = TRUE,
                                   host = "db.cholera-taxonomy.middle-distance.com") {
  if (missing(username) | missing(password)) {
    stop("Please provide username and password to connect to the taxonomy database.")
  }
  
  # Connect to database
  if ((password == "") && (website == "localhost")) {
    print("HERE")
    conn <- RPostgres::dbConnect(RPostgres::Postgres(),
                                 dbname = "CholeraTaxonomy_production", user = username,
                                 port = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
    )
  } else {
    conn <- RPostgres::dbConnect(RPostgres::Postgres(),
                                 host = host,
                                 dbname = "CholeraTaxonomy_production", user = username, password = password,
                                 port = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
    )
  }
  
  # Build query for observations
  obs_query <- paste(
    "SELECT", "observations.observation_collection_id, observations.time_left, observations.time_right,observations.suspected_cases, observations.confirmed_cases, observations.deaths, observations.phantom, observations.primary,observations.tested,observations.location_period_id,observations.location_id,",
    "observation_collections.is_public,observation_collections.unified,observation_collections.status,",
    "locations.qualified_name as location_name",
    "FROM", "observations",
    " left join observation_collections on observations.observation_collection_id = observation_collections.id",
    " left join locations on observations.location_id = locations.id",
    " WHERE"
  ) 
  #observations.data includes the all the columns in observations: CFR, etc but also includes all the other observations)
  
  cat("-- Pulling data from taxonomy database with SQL \n")
  
  if (unified_dataset_behaviour == "drop") {
    unified_filter <- c("((observation_collections.unified is NULL) OR (observation_collections.unified!='t'))") # QZ: updated the operator
  } else if (unified_dataset_behaviour == "keep") {
    unified_filter <- c("((observation_collections.unified is NULL) OR (observation_collections.unified='t'))")
  } else if (unified_dataset_behaviour == "select") {
    unified_filter <- c("(observation_collections.unified ='t')")
  } else {
    unified_filter <- NULL
  }
  
  if (discard_incomplete_observation_collections) {
    oc_filter <- c("(observation_collections.status != 'initialized') AND (observation_collections.status != 'validated') AND (observation_collections.status != 'inprogress')")
  } else {
    oc_filter <- NULL
  }
  
  # Add filters
  if (any(c(!is.null(time_left), !is.null(time_right), !is.null(uids)), !is.null(locations))) {
  } else {
    warning("No filters specified on data pull, pulling all data.")
  }
  
  if (!is.null(time_left)) {
    time_left_filter <- paste0(
      "time_left >= '", format(time_left, "%Y-%m-%d"),
      "'"
    )
  } else {
    time_left_filter <- NULL
    warning("No time filters.")
  }
  
  if (!is.null(time_right)) {
    time_right_filter <- paste0(
      "time_right <= '", format(time_right, "%Y-%m-%d"),
      "'"
    )
  } else {
    time_right_filter <- NULL
    warning("No time filters.")
  }
  
  if (!is.null(uids)) {
    uids_filter <- paste0("observation_collection_id IN ({uids*})")
  } else {
    uids_filter <- NULL
    warning("No uid filters.")
  }
  
  if(remove_private){
    private_filter <- paste0("is_public = TRUE")
  } else {
    private_filter <- NULL
    warning("Observations from private sources are pulled.")
  }
  
  # Combine filters
  filters <- c(time_left_filter, time_right_filter, uids_filter, oc_filter, unified_filter,private_filter) %>%
    paste(collapse = " AND ")
  
  # Run query for observations
  obs_query <- glue::glue_sql(paste(obs_query, filters, ";"), .con = conn)
  observations <- DBI::dbGetQuery(conn, obs_query)
  if (nrow(observations) == 0) {
    stop(paste0("No observations found using query ||", obs_query, "||"))
  }
  
  return(observations)
}


#' @title Taxonomy SQL data pull
#' @description Extracts metadata for observation collections using SQL from the taxonomy
#' postgresql database stored on idmodeling2
#'
#' @param username taxonomy username
#' @param password taxonomy password
#' @param locations list of locations to pull. For now this only supports country ISO codes.
#' @param time_left  left bound for observation times (in date format)
#' @param time_right right bound for observation times (in date format)
#' @param uids list of unique observation collection ids to pull
#' @param discard_incomplete_observation_collections whether to discard incomplete observation collections (default is TRUE)
#' @param unified_dataset_behaviour whether to keep, drop or select unified observation collections (default is drop)
#' @param remove_private remove private data sources
#'
#' @details Code follows taxdat::read_taxonomy_data_sql template.
#' @return A data frame object containing data extracted from the database
#' @export
read_taxonomy_oc_metadata_sql <- function(username, password, locations = NULL, time_left = NULL,
                                           time_right = NULL, uids = NULL, 
                                           discard_incomplete_observation_collections = TRUE, 
                                           unified_dataset_behaviour = "drop", 
                                           remove_private = TRUE,
                                           host = "db.cholera-taxonomy.middle-distance.com") {
  if (missing(username) | missing(password)) {
    stop("Please provide username and password to connect to the taxonomy database.")
  }
  
  # Connect to database
  if ((password == "") && (website == "localhost")) {
    print("HERE")
    conn <- RPostgres::dbConnect(RPostgres::Postgres(),
                                 dbname = "CholeraTaxonomy_production", user = username,
                                 port = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
    )
  } else {
    conn <- RPostgres::dbConnect(RPostgres::Postgres(),
                                 host = host,
                                 dbname = "CholeraTaxonomy_production", user = username, password = password,
                                 port = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
    )
  }
  
  # Build query for observation collection metadata
  oc_query <- paste(
    "SELECT", "id as observation_collection_id, is_public, owner, contact, source, source_url, notes, created_at,unified",
    "FROM", "observation_collections",
    " WHERE"
  ) 

  if (unified_dataset_behaviour == "drop") {
    unified_filter <- c("((observation_collections.unified is NULL) OR (observation_collections.unified!='t'))") # QZ: updated the operator
  } else if (unified_dataset_behaviour == "keep") {
    unified_filter <- c("((observation_collections.unified is NULL) OR (observation_collections.unified='t'))")
  } else if (unified_dataset_behaviour == "select") {
    unified_filter <- c("(observation_collections.unified='t')")
  } else {
    unified_filter <- NULL
  }
  
  if (discard_incomplete_observation_collections) {
    oc_filter <- c("(observation_collections.status != 'initialized') AND (observation_collections.status != 'validated') AND (observation_collections.status != 'inprogress')")
  } else {
    oc_filter <- NULL
  }
  
  if (!is.null(uids)) {
    uids_filter <- paste0("id IN ({uids*})")
  } else {
    uids_filter <- NULL
    warning("No uid filters.")
  }
  
  if(remove_private){
    private_filter <- paste0("is_public = TRUE")
  } else {
    private_filter <- NULL
    warning("Private observation collections are pulled.")
  }
  
  # Combine filters
  filters <- c(uids_filter, unified_filter, oc_filter, private_filter) %>%
    paste(collapse = " AND ")
  
  cat("-- Pulling observation collection metadata from taxonomy database with SQL \n")
  
  # Run query for observation collection metadata
  oc_query <- glue::glue_sql(paste(oc_query, filters, ";"), .con = conn)
  observation_collection <- DBI::dbGetQuery(conn, oc_query)
  if (nrow(observation_collection) == 0) {
    stop(paste0("No observation collection metadata found using query ||", oc_querys, "||"))
  }
  
  return(observation_collection)
}

#' @title Taxonomy SQL data pull
#' @description Extracts data for a given set of country using SQL from the taxonomy
#' postgresql database stored on idmodeling2
#'
#' @param username taxonomy username
#' @param password taxonomy password
#' @param location_period list of location periods to pull.
#'
#' @details Code follows taxdat::read_taxonomy_data_sql template.
#' @return An sf object containing data extracted from the database
#' @export
read_taxonomy_locationperiods_sql <- function(username, password, location_period = NULL,
                                          host = "db.cholera-taxonomy.middle-distance.com") {
  if (missing(username) | missing(password)) {
    stop("Please provide username and password to connect to the taxonomy database.")
  }
  
  # Connect to database
  if ((password == "") && (website == "localhost")) {
    print("HERE")
    conn <- RPostgres::dbConnect(RPostgres::Postgres(),
                                 dbname = "CholeraTaxonomy_production", user = username,
                                 port = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
    )
  } else {
    conn <- RPostgres::dbConnect(RPostgres::Postgres(),
                                 host = host,
                                 dbname = "CholeraTaxonomy_production", user = username, password = password,
                                 port = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
    )
  }
  
  # Build query for location periods and shapefiles
  lp_query <- paste(
    "SELECT DISTINCT", 
    "shape as geojson, location_period_id",
    "FROM shapes",
    " WHERE"
  )

  if (!is.null(location_period)) {
    if (all(is.numeric(location_period))) {
      location_period_filter <- paste0("location_period_id in ({location_period*})")
    } else {
      stop("SQL access by location_period is not yet implemented")
    }
  } else {
    stop("Please use a containing location as the location. Locations can't be NULL.")
  }
  
  cat("-- Pulling location periods and shapefiles from taxonomy database with SQL \n")

  # Run query for location period and shapefiles
  lp_query <- glue::glue_sql(paste(lp_query,location_period_filter," ;"), .con = conn)
  location_periods <- suppressWarnings(sf::st_as_sf(sf::st_read(conn, query = lp_query)))

  if (nrow(location_periods) == 0) {
    stop(paste0("No location periods found using query ||", lp_query, "||"))
  }
  
  return(location_periods)
}

#' @title Raise an argument error
#' @description Error of class "taxdat_arg_error", so that callers and tests
#'   can tell a bad call apart from a connection or query failure. Same class
#'   as in read_taxonomy_data_sql (which keeps a local copy, self-contained).
#' @noRd
.taxdat_arg_error <- function(...) {
  stop(errorCondition(paste0(...), class = "taxdat_arg_error", call = NULL))
}

#' @title Positive whole-number ids, as numbers or digit-only strings
#' @noRd
.is_valid_ids <- function(x) {
  if (is.numeric(x)) {
    length(x) > 0 && all(is.finite(x)) && all(x > 0) && all(x == round(x))
  } else if (is.character(x)) {
    length(x) > 0 && !anyNA(x) && all(grepl("^[1-9][0-9]*$", x))
  } else {
    FALSE
  }
}

#' @title Single non-missing string
#' @noRd
.is_single_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x)

#' @title Validate a date argument (strict ISO)
#' @description Accepts a single Date, POSIXt or "YYYY-MM-DD" string and
#'   returns it as an ISO string. Rejects ambiguous inputs such as
#'   "04/03/2017", which a server with DateStyle = MDY would silently read as
#'   3 April 2017. Errors have class "taxdat_arg_error".
#' @param x A Date, a POSIXt, a character string, or NULL.
#' @param arg_name Argument name, used in error messages.
#' @return NULL, or a "YYYY-MM-DD" string.
#' @noRd
.validate_iso_date <- function(x, arg_name) {
  if (is.null(x)) return(NULL)
  if (length(x) != 1 || is.na(x)) {
    .taxdat_arg_error(arg_name, " must be a single, non-missing date.")
  }
  if (inherits(x, c("Date", "POSIXt"))) {
    # format() keeps the object's own time zone (as.Date() would use UTC)
    return(format(x, "%Y-%m-%d"))
  }
  if (is.character(x) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) {
    d <- as.Date(x, format = "%Y-%m-%d")  # explicit format: 2017-02-30 -> NA
    if (is.na(d)) .taxdat_arg_error(arg_name, " is not a valid calendar date: ", x)
    return(format(d, "%Y-%m-%d"))
  }
  .taxdat_arg_error(arg_name, " must be a Date, a POSIXt or a 'YYYY-MM-DD' string.")
}

# ---- Internal helpers shared by the stratified pulls (age, sex) -------------

#' @title Merge jsonb key variants into one SQL expression
#' @description First non-empty value among the given keys ('' -> NULL).
#'   Key names are hard-coded constants, never user input.
#' @noRd
.sql_merge_keys <- function(keys) {
  parts <- vapply(keys, function(k) sprintf("NULLIF(o.data->>'%s', '')", k), character(1))
  paste0("COALESCE(", paste(parts, collapse = ", "), ")")
}

#' @title SQL select list for the merged age columns (raw text)
#' @noRd
.sql_age_columns <- function() {
  paste0(
    .sql_merge_keys(c("age_L", "ageL", "Age_L", "AgeL")), " AS age_l, ",
    .sql_merge_keys(c("age_R", "ageR", "Age_R", "AgeR")), " AS age_r, ",
    .sql_merge_keys(c("age", "Age")),                     " AS age"
  )
}

#' @title SQL select list for the sex columns (recoded + raw)
#' @description sex: 1 = male, 0 = female (data-entry convention); letters are
#'   recoded case-insensitively; any other value -> NULL. sex_raw: original value.
#' @noRd
.sql_sex_columns <- function() {
  raw <- .sql_merge_keys(c("sex", "Sex", "gender", "Gender"))
  paste0(
    "CASE WHEN lower(", raw, ") IN ('1', 'm', 'male') THEN 1 ",
    "WHEN lower(", raw, ") IN ('0', 'f', 'female') THEN 0 ",
    "ELSE NULL END AS sex, ",
    raw, " AS sex_raw"
  )
}

#' @title Columns defining "identical observations" for the duplicate flags
#' @description Every returned column except id and the columns derived from
#'   others (sex from sex_raw; location_name and location_via_fallback from
#'   the location ids).
#' @noRd
.strata_partition_cols <- c(
  "observation_collection_id", "is_public", "unified", "status",
  "time_left", "time_right", "suspected_cases", "confirmed_cases", "deaths",
  "phantom", "\"primary\"", "age_l", "age_r", "age", "sex_raw",
  "location_id", "location_period_id"
)

#' @title Attach location-period shapes to a pulled data frame
#' @description Fetches the shape of each distinct location_period_id once and
#'   attaches it as an sf geometry column \code{geojson}. Observations without
#'   location_period_id, or whose shape is NULL, get an empty geometry. Same
#'   logic as in read_taxonomy_data_sql, which keeps its own copy on purpose
#'   (self-contained function).
#' @param conn open DBI connection to the taxonomy database
#' @param df data.frame with a character column location_period_id
#' @return sf object, geometry column "geojson", CRS EPSG:4326
#' @noRd
.attach_location_period_shapes <- function(conn, df) {
  lp_ids <- unique(df$location_period_id[!is.na(df$location_period_id)])
  shapes <- NULL
  if (length(lp_ids) > 0) {
    # shapes.location_period_id has a unique index: at most one shape per period.
    # Bound as numbers so that the index on the bigint column is used.
    shape_query <- glue::glue_sql(
      paste("SELECT sh.location_period_id::text AS location_period_id,",
            "sh.shape AS geojson",
            "FROM shapes sh",
            "WHERE sh.location_period_id IN ({lp_ids*})"),
      .con = conn, lp_ids = as.numeric(lp_ids))
    shapes <- suppressWarnings(sf::st_read(conn, query = shape_query))
    # st_read returns a plain data.frame when no row has a geometry
    if (!inherits(shapes, "sf") || nrow(shapes) == 0) shapes <- NULL
  }

  # Geometry vector: fetched shapes + one empty geometry (last position) used
  # for observations without location_period_id or without a shape.
  empty_geom <- sf::st_sfc(sf::st_geometrycollection())
  if (is.null(shapes)) {
    geoms  <- empty_geom
    lp_key <- character(0)
  } else {
    shape_geoms <- sf::st_geometry(shapes)
    sf::st_crs(empty_geom) <- sf::st_crs(shape_geoms)  # c() requires the same CRS
    geoms  <- c(shape_geoms, empty_geom)
    lp_key <- shapes$location_period_id
  }
  idx <- match(df$location_period_id, lp_key)
  idx[is.na(idx)] <- length(geoms)
  out <- sf::st_sf(df, geojson = geoms[idx])

  # CRS: not declared at column level in the database; geometries are WGS84
  if (is.na(sf::st_crs(out))) sf::st_crs(out) <- 4326
  out
}

#' @title Shared engine for the stratified pulls (age, sex)
#' @description Runs the common query and keeps the rows matching
#'   \code{row_filter}, an SQL condition on the subquery alias \code{s}.
#' @noRd
.read_taxonomy_strata_sql <- function(username, password, locations,
                                      time_left, time_right, uids,
                                      discard_incomplete_observation_collections,
                                      unified_dataset_behaviour, host,
                                      row_filter, label,
                                      include_geojson = FALSE,
                                      dbname = "CholeraTaxonomy_production",
                                      public_only = FALSE) {

  # ---- Argument checks (before any connection) ------------------------------
  # Same contract as read_taxonomy_data_sql: every argument error has class
  # "taxdat_arg_error" and is raised before any connection attempt.
  # A missing argument in the calling wrapper is still seen as missing here.

  # Database selection: only the two known taxonomy databases are accepted
  # (same contract as read_taxonomy_data_sql), so that a typo cannot silently
  # point the pull at an unintended database.
  allowed_dbnames <- c("CholeraTaxonomy_production", "CholeraTaxonomy_staging")
  if (!.is_single_string(dbname) || !(dbname %in% allowed_dbnames)) {
    .taxdat_arg_error("dbname must be one of: ",
                      paste0("'", allowed_dbnames, "'", collapse = ", "), ".")
  }
  # Tell the user which database is queried: "production" or "staging"
  message("-- Pulling data from the taxonomy '", sub("^CholeraTaxonomy_", "", dbname),
          "' database (", dbname, ") with SQL")


  # Credentials: single non-missing strings, username non-empty
  if (missing(username) || missing(password) ||
      !.is_single_string(username) || !.is_single_string(password) ||
      !nzchar(username)) {
    .taxdat_arg_error("Please provide username and password to connect to the taxonomy database.")
  }
  # Empty password is only meaningful for a local socket connection
  use_local_socket <- identical(host, "localhost") && !nzchar(password)
  if (!nzchar(password) && !use_local_socket) {
    .taxdat_arg_error("Empty password is only allowed with host = 'localhost'.")
  }

  # Geography: mandatory numeric location ids
  if (is.null(locations)) {
    .taxdat_arg_error("Please use a containing location as the location. Locations can't be NULL.")
  }
  if (!is.numeric(locations)) {
    .taxdat_arg_error("SQL access by location name is not yet implemented")
  }
  if (!.is_valid_ids(locations)) {
    .taxdat_arg_error("locations must be positive whole numbers (location ids), without NA.")
  }

  # Observation collections: optional ids (numbers or digit strings)
  if (!is.null(uids) && !.is_valid_ids(uids)) {
    .taxdat_arg_error("uids must be positive whole ids (numbers or digit strings), without NA.")
  }

  # Flags
  if (!is.logical(discard_incomplete_observation_collections) ||
      length(discard_incomplete_observation_collections) != 1 ||
      is.na(discard_incomplete_observation_collections)) {
    .taxdat_arg_error("discard_incomplete_observation_collections must be TRUE or FALSE.")
  }
  if (!is.logical(include_geojson) || length(include_geojson) != 1 ||
      is.na(include_geojson)) {
    .taxdat_arg_error("include_geojson must be TRUE or FALSE.")
  }
  if (!is.logical(public_only) || length(public_only) != 1 || is.na(public_only)) {
    .taxdat_arg_error("public_only must be TRUE or FALSE.")
  }
  # Same warning as read_taxonomy_data_sql: private sources pulled by default
  if (!public_only) {
    warning("Observations from private sources are pulled ",
            "(public_only = FALSE). Handle the output as confidential.")
  }
  if (!(is.character(unified_dataset_behaviour) &&
        length(unified_dataset_behaviour) == 1 &&
        unified_dataset_behaviour %in% c("drop", "keep"))) {
    # Documented behaviour (any other value disables the filter) is kept, but
    # made visible: a typo such as "Drop" would otherwise silently include
    # unified datasets.
    warning("unified_dataset_behaviour is neither 'drop' nor 'keep': ",
            "the unified-dataset filter is disabled.")
  }

  # Dates: strict format, then bound order
  time_left  <- .validate_iso_date(time_left,  "time_left")
  time_right <- .validate_iso_date(time_right, "time_right")
  if (!is.null(time_left) && !is.null(time_right) &&
      as.Date(time_left) > as.Date(time_right)) {
    .taxdat_arg_error("time_left (", time_left, ") is after time_right (", time_right, ").")
  }

  # Missing filters: one warning per missing bound, as in read_taxonomy_data_sql
  if (is.null(time_left))  warning("No time filters: time_left is NULL.")
  if (is.null(time_right)) warning("No time filters: time_right is NULL.")
  if (is.null(uids))       warning("No uid filters.")

  # ---- Connection, always closed (also on error) ----------------------------
  conn_args <- list(
    RPostgres::Postgres(),
    dbname = dbname,
    user   = username,
    port   = Sys.getenv("CHOLERA_POSTGRES_PORT", "5432")
  )
  if (!use_local_socket) {
    # Remote connection; without host/password RPostgres uses the local socket
    conn_args <- c(conn_args, list(host = host, password = password))
  }
  conn <- do.call(DBI::dbConnect, conn_args)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  # ---- Filters (user values are bound by glue_sql, never pasted) ------------
  filters <- c(
    # geography: EXISTS never duplicates rows (a JOIN does with nested ancestors)
    paste("EXISTS (SELECT 1 FROM location_hierarchies h",
          "WHERE h.descendant_id = o.location_id",
          "AND h.ancestor_id IN ({locations*}))"),
    if (!is.null(time_left))  "o.time_left >= {time_left}::date",
    if (!is.null(time_right)) "o.time_right <= {time_right}::date",
    if (!is.null(uids))       "o.observation_collection_id IN ({uids*})",
    if (isTRUE(discard_incomplete_observation_collections)) {
      paste("(oc.status != 'initialized') AND (oc.status != 'validated')",
            "AND (oc.status != 'inprogress')")
    },
    if (identical(unified_dataset_behaviour, "drop")) {
      "((oc.unified IS NULL) OR (oc.unified != 't'))"
    } else if (identical(unified_dataset_behaviour, "keep")) {
      "((oc.unified IS NOT NULL) AND (oc.unified))"
    },
    # Data access: NULL is_public is treated as private (excluded)
    if (isTRUE(public_only)) "oc.is_public IS TRUE"
  )

  # ---- Query ------------------------------------------------------------------
  # Layer s: one row per observation, shared columns.
  # Layer d: rows kept by row_filter + number of identical observations
  #          (window computed AFTER the row filter; copies are identical on
  #          location, dates, age and sex, so they are always kept together).
  # Outer  : potential_duplicate flag (aggregated strata only).
  partition <- paste(paste0("s.", .strata_partition_cols), collapse = ", ")
  query <- paste(
    "SELECT d.*,",
    "  (d.n_identical_obs > 1",
    "   AND COALESCE(GREATEST(d.suspected_cases, d.confirmed_cases, d.deaths) > 1, FALSE)) AS potential_duplicate",
    "FROM (",
    "  SELECT s.*,",
    "    count(*) OVER (PARTITION BY", partition, ")::int AS n_identical_obs",
    "  FROM (",
    "    SELECT",
    "      o.id::text                        AS id,",
    "      o.observation_collection_id::text AS observation_collection_id,",
    "      oc.is_public, oc.unified, oc.status::text AS status,",
    "      o.time_left, o.time_right,",
    "      o.suspected_cases, o.confirmed_cases, o.deaths,",
    "      o.phantom, o.\"primary\" AS \"primary\",",
    "     ", .sql_age_columns(), ",",
    "     ", .sql_sex_columns(), ",",
    "      COALESCE(l_via_lp.qualified_name, l_direct.qualified_name) AS location_name,",
    "      (l_via_lp.qualified_name IS NULL",
    "       AND l_direct.qualified_name IS NOT NULL)                  AS location_via_fallback,",
    "      o.location_id::text        AS location_id,",
    "      o.location_period_id::text AS location_period_id",
    "    FROM observations o",
    "    JOIN observation_collections oc ON oc.id = o.observation_collection_id",
    "    LEFT JOIN location_periods lp   ON lp.id = o.location_period_id",
    "    LEFT JOIN locations l_via_lp    ON l_via_lp.id = lp.location_id",
    "    LEFT JOIN locations l_direct    ON l_direct.id = o.location_id",
    "    WHERE", paste(filters, collapse = " AND "),
    "  ) s",
    "  WHERE (", row_filter, ")",
    ") d",
    "ORDER BY d.observation_collection_id::bigint, d.id::bigint"
  )
  query <- glue::glue_sql(query, .con = conn,
                          locations = locations, uids = uids,
                          time_left = time_left, time_right = time_right)

  cat("-- Pulling", label, "data from taxonomy database with SQL \n")
  observations <- DBI::dbGetQuery(conn, query)

  if (nrow(observations) == 0) {
    stop("No observations found for the given filters.")
  }
  # Optional geometry: fetched before on.exit() closes the connection
  if (include_geojson) {
    observations <- .attach_location_period_shapes(conn, observations)
  }
  observations
}

#' @title Taxonomy SQL age- and sex-specific data pulls
#'
#' @description \code{read_taxonomy_age_sql} extracts observations carrying at
#' least one usable age value; \code{read_taxonomy_sex_sql} extracts
#' observations carrying a sex value; \code{read_taxonomy_age_sex_sql}
#' extracts observations carrying both. By default (\code{aggregate = TRUE}),
#' the age and sex pulls are aggregated through \code{marginalize_strata}:
#' \code{read_taxonomy_age_sql} returns one row per age group (summed over
#' sex) and \code{read_taxonomy_sex_sql} one row per sex (summed over age).
#' With \code{aggregate = FALSE}, and always for
#' \code{read_taxonomy_age_sex_sql}, the raw observations are returned (same
#' columns for the three functions; only the row selection differs). Interface,
#' filters and defaults mirror \code{read_taxonomy_data_sql}.
#'
#' @details Design decisions (validated against the database before release):
#' \itemize{
#'   \item Governance filters identical to \code{read_taxonomy_data_sql}.
#'   \item Age: no native column. Key variants merged (age_L/ageL/Age_L/AgeL,
#'     age_R/ageR/Age_R/AgeR, age/Age); '' treated as missing; values
#'     returned raw (no trimming, no conversion).
#'   \item Sex: no native column. Key variants merged (sex, Sex, gender,
#'     Gender); '' treated as missing. \code{sex_raw} keeps the original
#'     value; \code{sex} recodes it following the data-entry convention
#'     (male = 1, female = 0): 1/m/male -> 1, 0/f/female -> 0,
#'     case-insensitive; any other value -> NA (row kept). For numerically
#'     coded collections the convention cannot be verified from the values.
#'     The keys male/female are not read (sex-stratified aggregate counts).
#'   \item Age and sex columns are returned by all three functions, NA when absent.
#'   \item Many rows are aggregated strata (primary = FALSE) of a primary
#'     total row, and some collections store zero-filled grids: analyses must
#'     weight by the count columns rather than count rows.
#'   \item Location name: location period first (consistent with geometries,
#'     which join on location_period_id only), observations.location_id as
#'     fallback (\code{location_via_fallback}).
#'   \item Geography: EXISTS on observations.location_id (no duplication with
#'     nested ancestors); observations without any location are excluded.
#'   \item Dates: only observations fully inside [time_left, time_right];
#'     bounds must be Date, POSIXt or strict "YYYY-MM-DD" strings, with
#'     time_left <= time_right.
#'   \item Arguments are validated before any connection, with the same
#'     contract as \code{read_taxonomy_data_sql}: argument errors have class
#'     \code{taxdat_arg_error}; an empty password is only allowed with
#'     host = "localhost" (local socket); a warning is raised for each
#'     missing time bound, for missing uids, and for an unrecognised
#'     unified_dataset_behaviour.
#'   \item Potential duplicates: \code{n_identical_obs} counts the
#'     observations identical on every returned column except id (1 =
#'     unique); \code{potential_duplicate} is TRUE when such copies exist and
#'     at least one count exceeds 1 (aggregated strata, most likely entered
#'     twice). Identical line-list rows (counts <= 1) are expected and not
#'     flagged. Nothing is removed: flagged observations need manual
#'     inspection.
#'   \item Geometry: with \code{include_geojson = TRUE}, an sf object is
#'     returned, built as in \code{read_taxonomy_data_sql}: one shape fetch
#'     per distinct location_period_id, geometry column \code{geojson},
#'     EPSG:4326, empty geometry for observations without location period or
#'     without shape. Default FALSE: plain data.frame, no geometry.
#'   \item Aggregation (age and sex pulls only): see \code{marginalize_strata}.
#'     A stratified observation is paired with a "full" row when one exists
#'     for the same collection, dates, location and \code{primary}: for the
#'     age table, a row without sex is the full row of the sex-stratified rows
#'     of the same age; for the sex table, a row without age is the full row of
#'     the age-stratified rows of the same sex. \code{superseded_strata} says
#'     which side is counted: \code{"reference"} (default) keeps the full
#'     row; \code{"max"} / \code{"min"} keep, for each count column
#'     separately, the larger / smaller of the full row and the sum of its
#'     strata; \code{"sum"} does not pair rows and adds everything (double
#'     counting). Disagreements are flagged, never corrected. The
#'     warning names the observation collections to check and says whether
#'     the strata sum is above the full row (impossible for a true total,
#'     listed first), below it, or whether the full row has no count; with
#'     \code{metadata = TRUE}, columns \code{superseded_exceed},
#'     \code{superseded_below} and \code{superseded_full_missing} locate the
#'     groups and \code{superseded_resolution} says where the strata were
#'     kept instead of the full row. Age values are compared as stored: no normalisation of
#'     notation (clean data assumed). The age and the sex tables are not
#'     nested: an observation with an age but no sex appears only in the age
#'     table, and conversely.
#' }
#'
#' @param username taxonomy username
#' @param password taxonomy password
#' @param locations numeric vector of location ids (ancestor ids). Mandatory.
#' @param time_left left bound for observation times (Date, POSIXt or
#'   "YYYY-MM-DD")
#' @param time_right right bound for observation times (Date, POSIXt or
#'   "YYYY-MM-DD")
#' @param uids list of unique observation collection ids to pull
#' @param discard_incomplete_observation_collections whether to exclude OCs
#'   with status initialized, validated or inprogress
#' @param unified_dataset_behaviour "drop" (default), "keep", or any other
#'   value to disable the filter
#' @param host database host
#' @param include_geojson if TRUE, attach the location-period geometry and
#'   return an sf object (default FALSE)
#' @param dbname name of the taxonomy database to query. Either
#'   "CholeraTaxonomy_production" (default) or "CholeraTaxonomy_staging", as in
#'   \code{read_taxonomy_data_sql}. A message tells which one is queried.
#' @param aggregate if TRUE (default), the age and sex pulls are aggregated
#'   with \code{marginalize_strata} (age table: summed over sex; sex table:
#'   summed over age). If FALSE, raw observations are returned. Ignored by
#'   \code{read_taxonomy_age_sex_sql}, which always returns raw observations.
#' @param na_counts passed to \code{marginalize_strata}: "as_zero" (default)
#'   or "strict". Only used when \code{aggregate = TRUE}.
#' @param drop_exact_duplicates passed to \code{marginalize_strata} (default
#'   FALSE). Only used when \code{aggregate = TRUE}.
#' @param superseded_strata passed to \code{marginalize_strata}: how a full
#'   row and its strata are resolved. One of \code{"reference"} (default: the
#'   full row is kept), \code{"max"}, \code{"min"} (per count column, the
#'   larger / smaller of the full row and the strata sum) or \code{"sum"}
#'   (no pairing: full row and strata are added, double counting). Only used
#'   when \code{aggregate = TRUE}.
#' @param metadata passed to \code{marginalize_strata} (default FALSE). Only
#'   used when \code{aggregate = TRUE}.
#' @param public_only if TRUE, keeps only observations from public observation
#'   collections (\code{observation_collections.is_public IS TRUE}); collections
#'   whose is_public is NULL are treated as private and excluded. If FALSE
#'   (default), private collections are pulled too and a warning is raised, as
#'   in \code{read_taxonomy_data_sql}.
#' @return A data.frame (one row per observation if \code{aggregate = FALSE},
#'   one row per group otherwise); identifiers as text. With
#'   \code{include_geojson = TRUE}, an sf object with geometry column
#'   \code{geojson}.
#' @seealso \code{\link{read_taxonomy_data_sql}}
#' @name taxonomy_strata_pulls
NULL

# Rules accepted by superseded_strata (the first one is the default)
.superseded_rules <- c("reference", "max", "min", "sum")

#' @title Validate superseded_strata
#' @description Like match.arg(), but an invalid value raises an error of class
#'   "taxdat_arg_error". The full default vector gives "reference".
#' @return the rule, a single string
#' @noRd
.match_superseded_rule <- function(x) {
  if (identical(x, .superseded_rules)) return("reference")
  if (!(is.character(x) && length(x) == 1 && !is.na(x) && x %in% .superseded_rules)) {
    .taxdat_arg_error("superseded_strata must be one of ",
                      paste0('"', .superseded_rules, '"', collapse = ", "), ".")
  }
  x
}

#' @title Validate the aggregation arguments of the age/sex pulls
#' @description Called before any connection so that a bad call fails fast.
#'   Argument errors have class "taxdat_arg_error".
#' @param superseded_supplied TRUE when the caller set superseded_strata
#'   explicitly (it has a default, so a warning on the default would be noise).
#' @noRd
.check_aggregation_args <- function(aggregate, drop_exact_duplicates,
                                    superseded_strata, metadata,
                                    superseded_supplied = FALSE) {
  is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)
  if (!is_flag(aggregate))              .taxdat_arg_error("aggregate must be TRUE or FALSE.")
  if (!is_flag(drop_exact_duplicates))  .taxdat_arg_error("drop_exact_duplicates must be TRUE or FALSE.")
  rule <- .match_superseded_rule(superseded_strata)
  if (!is_flag(metadata))               .taxdat_arg_error("metadata must be TRUE or FALSE.")
  # Aggregation options are meaningless on a raw pull: make that visible
  if (!aggregate && (drop_exact_duplicates || metadata || superseded_supplied)) {
    warning("drop_exact_duplicates, superseded_strata and metadata are ",
            "ignored when aggregate = FALSE.")
  }
  rule
}

#' @rdname taxonomy_strata_pulls
#' @export
read_taxonomy_age_sql <- function(username, password, locations = NULL,
                                  time_left = NULL, time_right = NULL,
                                  uids = NULL,
                                  discard_incomplete_observation_collections = TRUE,
                                  unified_dataset_behaviour = "drop",
                                  host = "db.cholera-taxonomy.middle-distance.com",
                                  include_geojson = FALSE,
                                  aggregate = TRUE,
                                  na_counts = c("as_zero", "strict"),
                                  drop_exact_duplicates = FALSE,
                                  superseded_strata = c("reference", "max", "min", "sum"),
                                  metadata = FALSE,
                                  dbname = "CholeraTaxonomy_production",
                                  public_only = FALSE) {
  # Validate aggregation arguments before any connection is opened
  na_counts <- match.arg(na_counts)
  superseded_strata <- .check_aggregation_args(
    aggregate, drop_exact_duplicates, superseded_strata, metadata,
    superseded_supplied = !missing(superseded_strata))

  # Raw pull: observations carrying at least one usable age value
  df <- .read_taxonomy_strata_sql(
    username, password, locations, time_left, time_right, uids,
    discard_incomplete_observation_collections, unified_dataset_behaviour, host,
    row_filter = "s.age_l IS NOT NULL OR s.age_r IS NOT NULL OR s.age IS NOT NULL",
    label      = "age",
    include_geojson = include_geojson,
    dbname = dbname,
    public_only = public_only
  )
  if (!aggregate) return(df)

  # Age table: sum over sex
  marginalize_strata(df, over = "sex", na_counts = na_counts,
                     drop_exact_duplicates = drop_exact_duplicates,
                     superseded_strata = superseded_strata,
                     metadata = metadata)
}

#' @rdname taxonomy_strata_pulls
#' @export
read_taxonomy_sex_sql <- function(username, password, locations = NULL,
                                  time_left = NULL, time_right = NULL,
                                  uids = NULL,
                                  discard_incomplete_observation_collections = TRUE,
                                  unified_dataset_behaviour = "drop",
                                  host = "db.cholera-taxonomy.middle-distance.com",
                                  include_geojson = FALSE,
                                  aggregate = TRUE,
                                  na_counts = c("as_zero", "strict"),
                                  drop_exact_duplicates = FALSE,
                                  superseded_strata = c("reference", "max", "min", "sum"),
                                  metadata = FALSE,
                                  dbname = "CholeraTaxonomy_production",
                                  public_only = FALSE) {
  # Validate aggregation arguments before any connection is opened
  na_counts <- match.arg(na_counts)
  superseded_strata <- .check_aggregation_args(
    aggregate, drop_exact_duplicates, superseded_strata, metadata,
    superseded_supplied = !missing(superseded_strata))

  # Raw pull: observations carrying a sex value
  df <- .read_taxonomy_strata_sql(
    username, password, locations, time_left, time_right, uids,
    discard_incomplete_observation_collections, unified_dataset_behaviour, host,
    row_filter = "s.sex_raw IS NOT NULL",
    label      = "sex",
    include_geojson = include_geojson,
    dbname = dbname,
    public_only = public_only
  )
  if (!aggregate) return(df)

  # Sex table: sum over age
  marginalize_strata(df, over = "age", na_counts = na_counts,
                     drop_exact_duplicates = drop_exact_duplicates,
                     superseded_strata = superseded_strata,
                     metadata = metadata)
}

#' @title Marginalize age/sex strata
#'
#' @description Sums the observations of a stratified pull:
#' \code{over = "sex"} turns the output of \code{read_taxonomy_age_sql} into
#' an age table (all sexes merged); \code{over = "age"} turns the output of
#' \code{read_taxonomy_sex_sql} into a sex table (all ages merged);
#' \code{over = "none"} keeps both age and sex (output of
#' \code{read_taxonomy_age_sex_sql}) and only merges observations identical on
#' the full key (e.g. line-list cases of the same age and sex).
#'
#' @details Rules (validated against an independent SQL implementation):
#' \itemize{
#'   \item Observations are merged only if they share the collection,
#'     governance fields, dates, location, \code{primary}, \code{phantom}
#'     and the kept variables (age columns and/or recoded sex).
#'   \item An observation whose kept variable is missing is never merged
#'     (it is returned alone). A missing value of the summed variable does
#'     not prevent merging (e.g. a case of unknown sex counts in its age).
#'   \item Count columns are summed separately. \code{na_counts = "as_zero"}
#'     (default): in a group where some observations have a count and others
#'     NA, the NAs count as 0 (blank cells at import); a group where all
#'     values are NA stays NA. \code{na_counts = "strict"}: any NA in the
#'     group gives NA.
#'   \item With \code{drop_exact_duplicates = TRUE}, only the lowest id of
#'     each set of potential duplicates (identical aggregated strata) is
#'     summed.
#'   \item Unless \code{superseded_strata = "sum"}, a "full" row is paired
#'     with the stratified rows it contains: for \code{over = "sex"} a row
#'     without sex is the full row of the sex-stratified rows of the same age;
#'     for \code{over = "age"} a row without age is the full row of the
#'     age-stratified rows of the same (recoded) sex. Rows must also be equal
#'     on collection, governance fields, dates, location and \code{primary}
#'     (counts and \code{phantom} are not compared). For each pair and each
#'     count column, the rule decides which side enters the sum:
#'     \code{"reference"} the full row (always, even when it is NA);
#'     \code{"max"} / \code{"min"} the larger / smaller of the full row and
#'     the strata sum (ties: the full row; when one side is NA, the other).
#'     The columns are resolved independently: the suspected cases may come
#'     from the strata and the deaths from the full row. A tied column (equal
#'     values, or both missing) follows the side kept for the other columns,
#'     which has no numeric effect. With \code{"sum"},
#'     nothing is paired and full row and strata are added (double counting).
#'     Disagreements are flagged, never corrected. The warning names the
#'     observation collections to check and the kind of disagreement: strata
#'     sum ABOVE the full row (impossible for a true total, listed first),
#'     BELOW it (strata possibly incomplete), or full row without count while
#'     its strata have one. With \code{metadata = TRUE}, columns
#'     \code{superseded_exceed}, \code{superseded_below} and
#'     \code{superseded_full_missing} locate the groups
#'     (\code{superseded_mismatch}: any of the three) and
#'     \code{superseded_resolution} lists the count columns where the strata
#'     were kept instead of the full row. When the full row and its strata
#'     fall in different groups (different \code{phantom}) and the columns are
#'     resolved differently, each group carries only the columns it won (NA
#'     elsewhere). Age values are compared as stored (no normalisation of
#'     notation: clean data assumed). A sex that is present but unrecognised
#'     is never matched.
#'   \item A message always reports the number of groups where NAs were
#'     counted as 0 and the number of groups containing potential
#'     duplicates, whatever the value of \code{metadata}. A warning is raised
#'     when identical observations (potential duplicates) are actually summed
#'     together, i.e. when \code{drop_exact_duplicates = FALSE}.
#' }
#'
#' @param df output of \code{read_taxonomy_age_sql} (over = "sex"),
#'   \code{read_taxonomy_sex_sql} (over = "age") or
#'   \code{read_taxonomy_age_sex_sql} (over = "none").
#' @param over variable to sum over: "sex", "age", or "none" (keep both).
#' @param na_counts "as_zero" (default) or "strict", see Details.
#' @param drop_exact_duplicates keep one copy of each set of potential
#'   duplicates before summing (default FALSE).
#' @param superseded_strata how a full row and its strata are resolved, see
#'   Details: \code{"reference"} (default: the full row is kept),
#'   \code{"max"}, \code{"min"} (per count column, the larger / smaller of
#'   the full row and the strata sum) or \code{"sum"} (no pairing, everything
#'   is added). With \code{over = "sex"} a full row has no sex value; with
#'   \code{over = "age"} a full row has no age value (an unrecognised sex is
#'   never matched). Counts and phantom are not compared. Not defined for
#'   \code{over = "none"} (ignored, with a warning when set explicitly).
#' @param metadata if TRUE, adds traceability columns: \code{location_via_fallback},
#'   \code{n_source_rows},
#'   \code{sex_values} / \code{age_values} (values of the summed variable;
#'   absent when over = "none"), \code{sex_raw_values} (over = "age" or
#'   "none"), \code{na_as_zero}, \code{potential_duplicate},
#'   \code{n_duplicate_sources}, \code{n_duplicates_dropped},
#'   \code{n_superseded_dropped} (rows excluded from every sum by the rule:
#'   the strata, or the full row when the strata win on every count column),
#'   \code{superseded_mismatch} (any of the
#'   next three), \code{superseded_exceed} (strata sum above the full row),
#'   \code{superseded_below} (strata sum below the full row),
#'   \code{superseded_full_missing} (full row without count, strata with one),
#'   \code{superseded_resolution} (count columns where the strata were kept
#'   instead of the full row, e.g. "suspected_cases:strata"; NA when none)
#'   and \code{source_ids}. Default FALSE: group key
#'   (without \code{location_via_fallback}), kept variables and summed counts only.
#' @return A data.frame, one row per group; an sf object (geometry
#'   column \code{geojson}, one shape per location period) when \code{df} is
#'   an sf object (pulls with \code{include_geojson = TRUE}).
#' @seealso \code{\link{read_taxonomy_age_sql}}, \code{\link{read_taxonomy_sex_sql}},
#'   \code{\link{read_taxonomy_age_sex_sql}}
#' @export
marginalize_strata <- function(df, over = c("sex", "age", "none"),
                               na_counts = c("as_zero", "strict"),
                               drop_exact_duplicates = FALSE,
                               superseded_strata = c("reference", "max", "min", "sum"),
                               metadata = FALSE) {
  over      <- match.arg(over)
  na_counts <- match.arg(na_counts)
  superseded_supplied <- !missing(superseded_strata)
  superseded_strata   <- match.arg(superseded_strata)
  pairing <- superseded_strata != "sum" && over != "none"

  # ---- Input checks -----------------------------------------------------------
  required <- c("id", "observation_collection_id", "is_public", "unified", "status",
                "time_left", "time_right", "suspected_cases", "confirmed_cases", "deaths",
                "phantom", "primary", "age_l", "age_r", "age", "sex", "sex_raw",
                "location_name", "location_via_fallback", "location_id",
                "location_period_id", "n_identical_obs", "potential_duplicate")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    stop("df is not a stratified pull (missing columns: ", paste(missing_cols, collapse = ", "),
         "). Use read_taxonomy_age_sql(), read_taxonomy_sex_sql() or read_taxonomy_age_sex_sql().")
  }
  if (anyDuplicated(df$id) > 0) stop("df contains duplicated ids.")

  # ---- Geometry (sf input): set aside, re-attached per group at the end ------
  # location_period_id is part of every grouping key, so all observations of a
  # group share the same shape: the geometry is restored without loss.
  geom_map <- NULL
  if (inherits(df, "sf")) {
    lp    <- df$location_period_id
    geoms <- sf::st_geometry(df)
    first <- !is.na(lp) & !duplicated(lp)          # one shape per location period
    geom_map <- list(key = lp[first], geoms = geoms[first], crs = sf::st_crs(df))
    df <- sf::st_drop_geometry(df)                 # summarise() must not union shapes
  }

  count_cols <- c("suspected_cases", "confirmed_cases", "deaths")
  # Same key for the three modes: collection, governance, period, location, flags
  common_key <- c("observation_collection_id", "is_public", "unified", "status",
                  "time_left", "time_right", "phantom", "primary",
                  "location_id", "location_period_id", "location_name", "location_via_fallback")
  age_cols <- c("age_l", "age_r", "age")
  kept <- switch(over,
                 sex  = age_cols,              # age table: sum over sex
                 age  = "sex",                 # sex table: sum over age
                 none = c(age_cols, "sex"))    # age x sex table: nothing summed over

  # ---- Rows whose kept variable is missing are never merged (id joins the key)
  no_age <- is.na(df$age_l) & is.na(df$age_r) & is.na(df$age)
  kept_missing <- switch(over,
                         sex  = no_age,
                         age  = is.na(df$sex),
                         none = no_age | is.na(df$sex))
  df$.solo <- ifelse(kept_missing, df$id, NA_character_)

  # ---- Optional: keep one copy (lowest id) of each set of potential duplicates
  df$.dropped <- FALSE
  if (isTRUE(drop_exact_duplicates)) {
    dup_cols <- c("observation_collection_id", "is_public", "unified", "status",
                  "time_left", "time_right", count_cols, "phantom", "primary",
                  "age_l", "age_r", "age", "sex_raw", "location_id", "location_period_id")
    ord <- order(as.numeric(df$id))
    is_extra <- logical(nrow(df))
    is_extra[ord] <- duplicated(df[ord, dup_cols]) & df$potential_duplicate[ord]
    df$.dropped <- is_extra
  }

  # ---- Pair strata with their "full" row and resolve each count -------------
  # over = "sex" (age table): a full row has no sex value at all (sex_raw missing);
  #   it is paired with the sex-stratified rows equal on the age columns.
  # over = "age" (sex table): a full row has no age value at all; it is paired
  #   with the age-stratified rows with the same (recoded) sex.
  # In both cases the rows must also be equal on collection, governance fields,
  # dates, location and primary. Counts and phantom are NOT compared.
  # A sex present but unrecognised (sex NA) is never matched in the sex table.
  # Age values are compared as stored (no normalisation of notation).
  # For each pair and each count column, superseded_strata decides which side
  # enters the sum ("reference": the full row; "max"/"min": the larger/smaller
  # of the full row and the strata sum). The losing side is excluded from that
  # column's sum only, through the per-column masks .drop_<count column>.
  df$.superseded   <- FALSE   # stratified row paired with a full row
  df$.sup_mismatch <- FALSE
  df$.sup_exceed   <- FALSE
  df$.sup_below    <- FALSE
  df$.sup_full_na  <- FALSE
  full_paired <- logical(nrow(df))                   # full row of a pair
  strata_win  <- stats::setNames(rep(list(logical(nrow(df))), length(count_cols)),
                                 count_cols)         # per row: its pair keeps the strata
  strata_better <- strata_win                        # same, strict wins only (traceability)
  if (over == "none" && superseded_supplied && superseded_strata != "sum") {
    warning("superseded_strata is not defined for over = 'none': ignored.")
  }
  if (pairing) {
    key_cols <- c("observation_collection_id", "is_public", "unified", "status",
                  "time_left", "time_right", "primary",
                  "location_id", "location_period_id")
    has_age <- !(is.na(df$age_l) & is.na(df$age_r) & is.na(df$age))
    has_sex <- !is.na(df$sex_raw)
    if (over == "sex") {
      eligible <- has_age                         # rows without age are never matched
      is_full  <- !has_sex                        # full row: no sex value at all
      var_cols <- df[, age_cols, drop = FALSE]    # age must be equal
    } else {
      eligible <- !is.na(df$sex)                  # unrecognised sex is never matched
      is_full  <- !has_age                        # full row: no age value at all
      var_cols <- data.frame(sex = df$sex)        # recoded sex must be equal
    }
    # NA is pasted as "NA", so two NA values compare equal
    key <- do.call(paste, c(df[, key_cols, drop = FALSE], var_cols, sep = "\r"))
    df$.superseded <- eligible & !is_full & (key %in% key[eligible & is_full])

    # Per key and count column: f = full row(s), s = sum of the strata.
    # Exact duplicates dropped above are ignored on both sides.
    if (any(df$.superseded)) {
      dup_dropped <- df$.dropped
      full_rows   <- eligible & is_full & !dup_dropped
      strata_rows <- df$.superseded & !dup_dropped
      sup_keys    <- unique(key[df$.superseded])
      full_paired <- eligible & is_full & (key %in% sup_keys)
      # Sum of a count per key; NA when the key has no non-missing value
      key_sum <- function(x, rows) {
        g <- split(x[rows], factor(match(key[rows], sup_keys), levels = seq_along(sup_keys)))
        vapply(g, function(z) {
          if (length(z) == 0 || all(is.na(z))) NA_real_ else as.numeric(sum(z, na.rm = TRUE))
        }, numeric(1))
      }
      # Three kinds of disagreement, per key (a key can have several, one per
      # count column), flagged whatever the rule:
      #   above   : strata sum > full row. Impossible for a true total
      #             (most likely a coding error)
      #   below   : strata sum < full row. Strata possibly incomplete
      #   full_na : the full row has no count while its strata have one
      above   <- rep(FALSE, length(sup_keys))
      below   <- rep(FALSE, length(sup_keys))
      full_na <- rep(FALSE, length(sup_keys))
      win <- tie <- list()
      for (cc in count_cols) {
        f <- key_sum(df[[cc]], full_rows)
        s <- key_sum(df[[cc]], strata_rows)
        above   <- above   | (!is.na(s) & !is.na(f) & s > f)
        below   <- below   | (!is.na(s) & !is.na(f) & s < f)
        full_na <- full_na | (!is.na(s) & is.na(f))
        # Strict win of the strata for this column, under the rule
        win[[cc]] <- switch(superseded_strata,
                            reference = rep(FALSE, length(sup_keys)),
                            max       = !is.na(s) & (is.na(f) | s > f),
                            min       = !is.na(s) & (is.na(f) | s < f))
        tie[[cc]] <- (is.na(s) & is.na(f)) | (!is.na(s) & !is.na(f) & s == f)
      }
      # A tie (equal values, or both missing) has no numeric effect: it follows
      # the side kept for the other columns, so that a full row and strata in
      # different groups (different phantom) are not split column by column.
      any_win <- Reduce(`|`, win)
      for (cc in count_cols) {
        strata_win[[cc]]    <- key %in% sup_keys[win[[cc]] | (tie[[cc]] & any_win)]
        strata_better[[cc]] <- key %in% sup_keys[win[[cc]]]
      }
      in_pair <- full_paired | df$.superseded
      df$.sup_exceed   <- in_pair & (key %in% sup_keys[above])
      df$.sup_below    <- in_pair & (key %in% sup_keys[below])
      df$.sup_full_na  <- in_pair & (key %in% sup_keys[full_na])
      df$.sup_mismatch <- df$.sup_exceed | df$.sup_below | df$.sup_full_na
    }
  }
  # Exclusion from each column's sum: exact duplicate, or losing side of a pair
  rule_out <- lapply(count_cols, function(cc) {
    (df$.superseded & !strata_win[[cc]]) | (full_paired & strata_win[[cc]])
  })
  names(rule_out) <- count_cols
  for (cc in count_cols) df[[paste0(".drop_", cc)]] <- df$.dropped | rule_out[[cc]]
  df$.rule_out_all <- Reduce(`&`, rule_out)          # excluded from every sum by the rule
  # Columns where the strata were kept instead of the full row (traceability)
  in_any_pair <- full_paired | df$.superseded
  df$.resolution <- ""
  for (cc in count_cols) {
    hit <- in_any_pair & strata_better[[cc]]
    df$.resolution[hit] <- ifelse(nzchar(df$.resolution[hit]),
                                  paste0(df$.resolution[hit], " | ", cc, ":strata"),
                                  paste0(cc, ":strata"))
  }

  # ---- Label of the summed variable, per observation (traceability only)
  df$.value <- switch(over,
    sex  = ifelse(is.na(df$sex), "NA", as.character(df$sex)),
    age  = apply(as.matrix(df[, age_cols]), 1, function(r) {
             if (all(is.na(r))) "NA" else paste(r[!is.na(r)], collapse = "-")
           }),
    none = rep(NA_character_, nrow(df)))   # nothing summed over

  # ---- Per-group helpers -------------------------------------------------------
  sum_count <- function(x, keep) {
    x <- x[keep]
    if (all(is.na(x))) return(NA_integer_)                  # all NA: no information
    if (na_counts == "strict" && anyNA(x)) return(NA_integer_)
    as.integer(sum(x, na.rm = TRUE))                         # "as_zero": NAs count as 0
  }
  na_detail <- function(sch, cch, dth, keep_s, keep_c, keep_d) {
    if (na_counts == "strict") return(NA_character_)         # nothing imputed in strict mode
    vals  <- list(suspected_cases = sch, confirmed_cases = cch, deaths = dth)
    keeps <- list(suspected_cases = keep_s, confirmed_cases = keep_c, deaths = keep_d)
    parts <- character(0)
    for (nm in count_cols) {
      x <- vals[[nm]][keeps[[nm]]]
      n_na <- sum(is.na(x))
      if (n_na > 0 && n_na < length(x)) parts <- c(parts, paste0(nm, ":", n_na))
    }
    if (length(parts) == 0) NA_character_ else paste(parts, collapse = " | ")
  }

  # ---- Grouping and summaries ---------------------------------------------------
  # Output columns get temporary names (prefixed with ".") so that no summary
  # column masks an input column: in summarise(), a column created earlier is
  # visible to later expressions, including through .data$.
  grouped <- dplyr::group_by(df, dplyr::across(dplyr::all_of(c(common_key, kept, ".solo"))))
  out <- dplyr::summarise(
    grouped,
    .sex_raw_values       = paste(sort(unique(.data$sex_raw)), collapse = ","),
    .suspected_cases      = sum_count(.data$suspected_cases, !.data$.drop_suspected_cases),
    .confirmed_cases      = sum_count(.data$confirmed_cases, !.data$.drop_confirmed_cases),
    .deaths               = sum_count(.data$deaths,          !.data$.drop_deaths),
    .n_source_rows        = dplyr::n(),
    .values               = paste(sort(unique(.data$.value)), collapse = ","),
    .na_as_zero           = na_detail(.data$suspected_cases, .data$confirmed_cases,
                                      .data$deaths, !.data$.drop_suspected_cases,
                                      !.data$.drop_confirmed_cases, !.data$.drop_deaths),
    .potential_duplicate  = any(.data$potential_duplicate),
    .n_duplicate_sources  = sum(.data$potential_duplicate),
    .n_duplicates_dropped = sum(.data$.dropped & !.data$.superseded),
    .n_superseded_dropped = sum(.data$.rule_out_all),
    .superseded_mismatch  = any(.data$.sup_mismatch),
    .superseded_exceed    = any(.data$.sup_exceed),
    .superseded_below     = any(.data$.sup_below),
    .superseded_full_missing = any(.data$.sup_full_na),
    .superseded_resolution = {
      r <- sort(unique(unlist(strsplit(.data$.resolution, " | ", fixed = TRUE))))
      if (length(r) == 0) NA_character_ else paste(r, collapse = " | ")
    },
    # internal: identical observations actually summed together (>= 2 copies kept)
    .dup_summed           = sum(.data$potential_duplicate & !.data$.dropped & !.data$.rule_out_all) > 1,
    .source_ids           = paste(.data$id[order(as.numeric(.data$id))], collapse = ","),
    .groups = "drop"
  )
  out <- as.data.frame(out)
  out$.solo <- NULL
  # Final names: drop the temporary "." prefix (group columns never start with ".")
  names(out) <- sub("^\\.", "", names(out))
  if (over == "none") {
    out$values <- NULL                       # nothing summed over: no *_values column
  } else {
    names(out)[names(out) == "values"] <- if (over == "sex") "sex_values" else "age_values"
  }
  if (over == "sex") out$sex_raw_values <- NULL   # sex_values is enough in the age table

  # Groups whose rows are all excluded from every sum by the rule disappear: the
  # side kept sits in another group (e.g. when phantom differs, which is not
  # part of the rule key)
  out <- out[out$n_superseded_dropped < out$n_source_rows, , drop = FALSE]

  out <- out[order(as.numeric(out$observation_collection_id), out$time_left, out$location_name), ]
  rownames(out) <- NULL

  # ---- Message: always shown, whatever `metadata` ----------------------------
  message(sprintf(paste0(
    "marginalize_strata(over = '%s'): %d groups from %d observations; ",
    "%d groups with NA counted as 0; %d groups containing potential duplicates%s.%s"),
    over, nrow(out), nrow(df), sum(!is.na(out$na_as_zero)), sum(out$potential_duplicate),
    if (isTRUE(drop_exact_duplicates)) paste0(" (", sum(out$n_duplicates_dropped), " copies dropped)") else "",
    if (!isTRUE(metadata)) " Use metadata = TRUE to see which groups." else ""))

  # ---- Warning: identical observations summed together --------------------------
  # Only when copies were actually summed (drop_exact_duplicates = FALSE, or
  # copies not flagged as potential duplicates are irrelevant here).
  if (any(out$dup_summed)) {
    fl     <- out[out$dup_summed, , drop = FALSE]
    n_oc   <- tapply(rep(1L, nrow(fl)), fl$observation_collection_id, sum)
    oc_ids <- names(n_oc)[order(-as.integer(n_oc), suppressWarnings(as.numeric(names(n_oc))))]
    shown  <- utils::head(oc_ids, 10)
    warning(paste0(
      "marginalize_strata: ", nrow(fl), " group(s) where identical observations ",
      "(potential duplicates) were summed together:\n",
      paste(sprintf("  OC %s: %d group(s)", shown, as.integer(n_oc[shown])), collapse = "\n"),
      if (length(oc_ids) > length(shown)) sprintf("\n  ... and %d more", length(oc_ids) - length(shown)) else "",
      "\nUse drop_exact_duplicates = TRUE to keep one copy",
      if (!isTRUE(metadata)) ", metadata = TRUE (columns potential_duplicate, n_duplicate_sources, source_ids) to locate the groups."
      else "; see columns potential_duplicate, n_duplicate_sources and source_ids."),
      call. = FALSE)
  }

  # ---- Warning: full row and its discarded strata disagree ---------------------
  if (pairing) {
    n_sup  <- sum(df$.superseded)
    n_mism <- sum(out$superseded_mismatch)
    txt <- if (superseded_strata == "reference") {
      sprintf(paste0("marginalize_strata: %d stratified observation(s) discarded in favour of a full row; ",
                     "%d group(s) where the full row and the sum of its discarded strata disagree."),
              n_sup, n_mism)
    } else {
      sprintf(paste0("marginalize_strata (superseded_strata = '%s'): %d stratified observation(s) paired with a full row; ",
                     "%d group(s) where the full row and the sum of its strata disagree; ",
                     "the strata were kept instead of the full row in %d group(s)."),
              superseded_strata, n_sup, n_mism, sum(!is.na(out$superseded_resolution)))
    }
    rule_txt <- switch(superseded_strata,
      reference = "The full row is kept in every case (nothing is corrected). ",
      max = paste0("For each count column, the LARGER of the full row and the strata sum is kept ",
                   "(ties: the full row; a missing side: the other one). "),
      min = paste0("For each count column, the SMALLER of the full row and the strata sum is kept ",
                   "(ties: the full row; a missing side: the other one). "))
    nofull_txt <- if (superseded_strata == "reference") "the full row is kept (NA)" else "the strata sum is kept"
    if (n_mism > 0) {
      # One line per observation collection and kind of disagreement; the
      # impossible case (strata sum above the full row) comes first
      fl <- out[out$superseded_mismatch, , drop = FALSE]
      n_kind <- function(col) tapply(as.integer(fl[[col]]), fl$observation_collection_id, sum)
      n_above <- n_kind("superseded_exceed")
      n_below <- n_kind("superseded_below")
      n_nofull <- n_kind("superseded_full_missing")
      oc_ids <- names(n_above)
      oc_ids <- oc_ids[order(-as.integer(n_above[oc_ids]), -as.integer(n_below[oc_ids] + n_nofull[oc_ids]),
                             suppressWarnings(as.numeric(oc_ids)))]
      shown <- utils::head(oc_ids, 10)
      oc_lines <- unlist(lapply(shown, function(oc) {
        c(if (n_above[oc] > 0)
            sprintf("  OC %s: %d group(s) where the strata sum is ABOVE the full row: impossible for a true total (possible coding error, e.g. a sex or an age entered wrongly)",
                    oc, as.integer(n_above[oc])),
          if (n_below[oc] > 0)
            sprintf("  OC %s: %d group(s) where the strata sum is BELOW the full row: strata possibly incomplete",
                    oc, as.integer(n_below[oc])),
          if (n_nofull[oc] > 0)
            sprintf("  OC %s: %d group(s) where the full row has no count but its strata do: %s",
                    oc, as.integer(n_nofull[oc]), nofull_txt))
      }))
      txt <- paste0(
        txt,
        "\n", rule_txt,
        "Observation collections to check in the source data:\n",
        paste(oc_lines, collapse = "\n"),
        if (length(oc_ids) > length(shown)) sprintf("\n  ... and %d more", length(oc_ids) - length(shown)) else "",
        "\n",
        if (!isTRUE(metadata)) "Use metadata = TRUE (columns superseded_exceed, superseded_below, superseded_full_missing, superseded_resolution, source_ids) to locate the groups."
        else "See columns superseded_exceed, superseded_below, superseded_full_missing, superseded_resolution and source_ids.")
      warning(txt, call. = FALSE)
    } else {
      message(txt)
    }
  }
  out$dup_summed <- NULL   # internal only

  # ---- Default output: group key, kept variables and summed counts only -------
  # location_via_fallback stays in the grouping key but is a traceability column:
  # only returned with metadata = TRUE
  if (!isTRUE(metadata)) {
    out <- out[, c(setdiff(common_key, "location_via_fallback"), kept, count_cols)]
  }

  # ---- Re-attach geometry (sf input only) -------------------------------------
  if (!is.null(geom_map)) {
    empty_geom <- sf::st_sfc(sf::st_geometrycollection(), crs = geom_map$crs)
    geoms <- c(geom_map$geoms, empty_geom)        # empty geometry in last position
    idx <- match(out$location_period_id, geom_map$key)
    idx[is.na(idx)] <- length(geoms)
    out <- sf::st_sf(out, geojson = geoms[idx])
  }
  out
}

#' @rdname taxonomy_strata_pulls
#' @export
read_taxonomy_age_sex_sql <- function(username, password, locations = NULL,
                                      time_left = NULL, time_right = NULL,
                                      uids = NULL,
                                      discard_incomplete_observation_collections = TRUE,
                                      unified_dataset_behaviour = "drop",
                                      host = "db.cholera-taxonomy.middle-distance.com",
                                      include_geojson = FALSE,
                                      dbname = "CholeraTaxonomy_production",
                                      public_only = FALSE) {
  .read_taxonomy_strata_sql(
    username, password, locations, time_left, time_right, uids,
    discard_incomplete_observation_collections, unified_dataset_behaviour, host,
    # age AND sex present (intersection of the age and sex pulls)
    row_filter = paste("(s.age_l IS NOT NULL OR s.age_r IS NOT NULL OR s.age IS NOT NULL)",
                       "AND s.sex_raw IS NOT NULL"),
    label      = "age and sex",
    include_geojson = include_geojson,
    dbname = dbname,
    public_only = public_only
  )
}
