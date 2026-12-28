# Step 3: load data/tsla_daily.csv into a SQLite database (data/tsla.sqlite).
#
# Run from the project root:
#   Rscript R/01_load_to_sqlite.R
#
# The database is rebuilt from the CSV on every run, so it is safe to re-run
# after downloading fresh data.

library(DBI)
library(RSQLite)
library(readr)

csv_file <- "data/tsla_daily.csv"
db_file  <- "data/tsla.sqlite"

# ---- 1. Read the CSV ---------------------------------------------------------
prices <- read_csv(
  csv_file,
  col_types = cols(
    date      = col_date(),
    adj_close = col_double(),
    close     = col_double(),
    high      = col_double(),
    low       = col_double(),
    open      = col_double(),
    volume    = col_double()
  )
)

# (The download script already leaves out the current, unfinished day.)

# ---- 2. Basic checks before storing ------------------------------------------
stopifnot(
  "missing values in data"   = !anyNA(prices),
  "duplicate dates"          = !anyDuplicated(prices$date),
  "high below low"           = all(prices$high >= prices$low),
  "non-positive prices"      = all(prices$low > 0)
)

# SQLite has no date type, so store dates as ISO text (YYYY-MM-DD),
# which still sorts and compares correctly.
prices$date <- format(prices$date, "%Y-%m-%d")
prices <- prices[order(prices$date),
                 c("date", "open", "high", "low", "close", "adj_close", "volume")]

# ---- 3. Write to SQLite ------------------------------------------------------
con <- dbConnect(SQLite(), db_file)
on.exit(dbDisconnect(con), add = TRUE)

# Define the table explicitly so the schema is documented and the date is
# a primary key (SQLite then refuses duplicate dates).
invisible(dbExecute(con, "DROP TABLE IF EXISTS prices"))
invisible(dbExecute(con, "
  CREATE TABLE prices (
    date      TEXT PRIMARY KEY,
    open      REAL NOT NULL,
    high      REAL NOT NULL,
    low       REAL NOT NULL,
    close     REAL NOT NULL,
    adj_close REAL NOT NULL,
    volume    INTEGER NOT NULL
  )
"))
dbWriteTable(con, "prices", prices, append = TRUE)

# ---- 4. Confirm with a SQL query ---------------------------------------------
summary <- dbGetQuery(con, "
  SELECT COUNT(*)  AS n_days,
         MIN(date) AS first_day,
         MAX(date) AS last_day
  FROM prices
")
print(summary)
