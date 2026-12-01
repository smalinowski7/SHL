# R/data_helpers.R
# Shared loading / saving / live-combining for every season-partitioned dataset.
# Layout assumed:  Data/<league>/<dataset>/S<season>.parquet
# Usage in analysis scripts:  source("R/data_helpers.R")

library(arrow)
library(dplyr)

scraper_env <- new.env()
source("R/scraper_functions.R", local = scraper_env) 



# ---------------------------------------------------------------------------
# League name -> numeric ID, for endpoints that want 1/2 instead of "league1"
# ---------------------------------------------------------------------------
league_ids <- c("shl" = 0, "smjhl" = 1)


# ---------------------------------------------------------------------------
# Scraper registry
# - Names on the LEFT must match the dataset folder names exactly.
# - Every entry is a wrapper taking (leagues, seasons), with "league1"/"league2".
# - Each wrapper fixes `type` and converts the league format if its endpoint needs it.
# - Scrapers must NOT return a `league` column.
# - Type defaults to regular season in the scraper functions, must create new wrappers here if that changes
# ---------------------------------------------------------------------------


scrapers <- list(
  
  # endpoint takes the league name
  file_boxscores = function(seasons, league) {
    scraper_env$file_boxscores(seasons, league)
  },
  
  file_goalie_summary = function(seasons, league) {
    scraper_env$file_goalie_summary(seasons, league)
  },
  
  file_lines = function(seasons, league) {
    scraper_env$file_team_lines(seasons, league)
  },
  
  file_scoring_summary = function(seasons, league) {
    scraper_env$file_scoring_summary(seasons, league)
  },
  
  # endpoint takes a numeric league ID (1)
  index_goalie_ratings = function(seasons, league) {
    scraper_env$index_goalie_ratings(seasons, unname(league_ids[league]))
  },
  
  index_goalie_stats = function(seasons, league) {
    scraper_env$index_goalie_stats(seasons, unname(league_ids[league]))
    
  },
  
  index_player_ratings = function(seasons, league) {
    scraper_env$index_player_ratings(seasons, unname(league_ids[league]))
  },
  
  index_player_stats = function(seasons, league) {
    scraper_env$index_player_stats(seasons, unname(league_ids[league]))
  },
  
  index_schedule = function(seasons, league) {
    scraper_env$index_schedule(seasons, unname(league_ids[league]))
  },
  
  index_standings = function(seasons, league) {
    scraper_env$index_standings(seasons, unname(league_ids[league]))
  },
  
  index_team_meta = function(seasons, league) {
    scraper_env$index_meta(seasons, unname(league_ids[league]))
  },
  
  playoffs_index_goalie_stats = function(seasons, league) {
    scraper_env$index_goalie_stats(seasons, unname(league_ids[league]), type = "playoffs")
  },
  
  playoffs_index_player_stats = function(seasons, league) {
    scraper_env$index_player_stats(seasons, unname(league_ids[league]), type = "playoffs")
  },
  
  playoffs_index_schedule = function(seasons, league) {
    scraper_env$index_schedule(seasons, unname(league_ids[league]), type = "playoffs")
  }
  
)

# ---------------------------------------------------------------------------
# Load all saved seasons of one dataset as a single table
# ---------------------------------------------------------------------------
get_dataset <- function(dataset, league = "shl") {
  path <- file.path("Data", league, dataset)
  
  if (!dir.exists(path)) {
    stop("No dataset folder at '", path, "'. Available: ",
         paste(basename(list.dirs(dirname(path), recursive = FALSE)), collapse = ", "))
  }
  
  open_dataset(path, unify_schemas = TRUE) |> collect()
}

# ---------------------------------------------------------------------------
# Saved seasons + a fresh scrape of the in-progress season (never written to disk)
# ---------------------------------------------------------------------------
get_dataset_live <- function(dataset, current_season, league) {
  historical <- get_dataset(dataset, league) |>
    filter(season != current_season)          # avoids double-counting if the file exists
  
  current <- scrapers[[dataset]](current_season, league) |>
    mutate(season = as.integer(season))
  
  bind_rows(historical, current)
}

# ---------------------------------------------------------------------------
# Scrape one finished season and write it as Data/<league>/<dataset>/S<season>.parquet
# Re-running overwrites that one file; other seasons are never touched.
# ---------------------------------------------------------------------------


save_season <- function(dataset, season, league) {
  out_dir  <- file.path("Data", league, dataset)
  out_file <- file.path(out_dir, paste0("S", season, ".parquet"))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  new_data <- scrapers[[dataset]](seasons = season, league = league) |>
    mutate(season = as.integer(season))
  
  # Match the existing seasons' column types (excluding the file being replaced)
  existing <- setdiff(list.files(out_dir, pattern = "\\.parquet$", full.names = TRUE), out_file)
  if (length(existing) > 0) {
    template <- open_dataset(existing, unify_schemas = TRUE) |> head(0) |> collect()
    new_data <- bind_rows(template, new_data)
  }
  
  write_parquet(new_data, out_file)
}



# -----------------------------------------------------------
# Helpful one line code to save all datasets for a new season
# -----------------------------------------------------------
save_new_seasons <- function(season, leagues = c("shl", "smjhl")) {
  for (ds in names(scrapers)) {
    for (lg in leagues) {
      ok <- tryCatch({ get_dataset(ds, lg); TRUE }, error = \(e) FALSE)
      message(ds, " / ", lg, ": ", if (ok) "OK" else "FAILED")
      message("Saving ", ds, " / ", lg, " / ", season)
      save_season(ds, season, lg)
    }
  }
}


check_datasets <- function(leagues = c("shl", "smjhl")) {
  for (ds in names(scrapers)) {
    for (lg in leagues) {
      msg <- tryCatch({ get_dataset(dataset = ds, league = lg); "OK" },
                      error = \(e) conditionMessage(e))
      message(ds, " / ", lg, ": ", msg)
    }
  }
}


