# Settings ----------------------------------------------------------------
# includes all fuctions,colors,patterns,groupings
source("settings.R")
# calls functions.R code

### Set DB connection (if no preexisting project file) --------------------------
# ## devtools::install_github('JGCRI/rgcam', build_vignettes=TRUE)

# # Define Filepaths
load.new.dbs <- T    # IMPORTANT : CHANGE TO TRUE IF ADDING NEW DBS!!


dbs_filepath <- './dbs/'
queries_filepath <- './queries/'

date <- Sys.Date()

if (load.new.dbs == TRUE) {

  try(unlink('prj'))

  # List databases
  db_list <- list.files(dbs_filepath, full.names = FALSE)

  # Extract suffix from folder names

  query <- file.path(queries_filepath, 'batch_states.xml')

  prj <- NULL

  for (db in db_list) {
    scenario_label <- sub("^database_basexdb_", "", db)

    conn <- localDBConn(dbs_filepath, db)
    tmp_prj <- addScenario(conn,
                           paste('prj'),
                           queryFile = query,
                           clobber = TRUE,
                           saveProj = F)

    # Rename scenario column in every query result for this scenario
    tmp_prj <- lapply(tmp_prj, function(query_list) {
      lapply(query_list, function(df) {
        if ("scenario" %in% names(df)) {
          df$scenario <- scenario_label
        }
        df
      })
    })

    # Rename the top-level scenario name
    names(tmp_prj) <- scenario_label

    # Append
    prj <- c(prj, tmp_prj)
    rm(tmp_prj)
  }

  saveProject(prj, 'prj')

} else {
  prj <- loadProject('prj')
}


rename_scenarios <- function(nested_list) {
  if (is.null(names(nested_list))) {
    names(nested_list) <- paste0("scenario_", seq_along(nested_list))
  }

  new_names <- character(length(nested_list))

  for (i in seq_along(nested_list)) {
    group_name <- names(nested_list)[i]

    # show current name
    cat("Current group:", group_name, "\n")
    flush.console()  # ensure prompt appears in RStudio when sourcing

    # ask user
    new_name <- readline(prompt = "Enter new scenario name (leave blank to keep): ")
    if (new_name == "") {
      new_name <- group_name
    }

    # update scenario column inside each dataframe
    nested_list[[i]] <- lapply(
      nested_list[[i]],
      function(df) {
        if ("scenario" %in% names(df)) {
          df$scenario <- new_name
        }
        df
      }
    )

    # store new top-level name
    new_names[i] <- new_name
  }

  # rename the outer list
  names(nested_list) <- new_names

  return(nested_list)
}

prj <- rename_scenarios(prj)

scenarios <- listScenarios(prj)

base_years <- numeric(length(scenarios))

scenario_base_year_df <- data.frame(
  scenario = scenarios,
  base_year = 2021
)

cat("\n Base year selection complete:\n")
print(scenario_base_year_df)

scenarios <- listScenarios(prj)
nscenarios <- length(scenarios)



# Electricity generation --------------------------------------------------

# Elecgen by IAMC grouping
# outputs 2020 comparative diagnostics and faceted 51 region figure
plot_path <- file.path("plots", date, "electricity_generation")
output_path <- file.path("outputs", date, "electricity_generation")
dir.create(plot_path, recursive = TRUE, showWarnings = FALSE)
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)


source("src/usa-iamc-elecgen_v2.R")


# Electricity consumption  --------------------------------------------------


plot_path <- file.path("plots", date, "elec-demand")
output_path <- file.path("outputs", date, "elec-demand")
dir.create(plot_path, recursive = TRUE, showWarnings = FALSE)
dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

source("src/elec-demand.R")
