

# This script uses the ipumsr package to extract microdata for use in analysis.

if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  tidyverse,
  DBI,
  RPostgres,
  ipumsr,
)

# Set up and save api key in environment. 

# Use edit_r_environ() to edit your .Renviron file. 
#usethis::edit_r_environ()

# Inside the .Renviron file add a line:
# IPUMS_API_KEY=your_api_key

# After setting up the API key in the environment file you must restart R to load
# changes. 

#Read the value in .Renviron file
api_key <- Sys.getenv("IPUMS_API_KEY")

# Stop with a clear error if the API key is missing.
if (!nzchar(api_key)) {
  stop("IPUMS_API_KEY is not set. Add it to your .Renviron and restart R.")
}
# If prompted with an error message, it is possible that the API key has not 
# been properly loaded in the environment. If changes have been made to the 
# .Renviron file and the user has already restarted R, it is possible that 
# the project is not recognizing the .Renviron file. 
# Use readRenviron(~/.Renviron) to directly link the environment to your 
# project. 

# Register the API key for authentication with the IPUMS USA API.
set_ipums_api_key(api_key, save = TRUE, overwrite = TRUE)

# Stop with a clear error if the API key is missing.
if (!nzchar(api_key)) {
  stop("IPUMS_API_KEY is not set. Add it to your .Renviron and restart R.")
}


# Now we cam set up samples and variables for our Data Extract. 

# Identify the samples to include:
# - Decennial census samples from 1950 through 2010
# - Five-year ACS samples ending in 2015, 2019, and 2024
samples <- c(
  "us1950a",
  "us1960a",
  "us1970a",
  "us1980a",
  "us1990a",
  "us2000a",
  "us2010a",
  "us2015b",
  "us2019b",
  "us2024b"
)

# Identify variables to include

variables <- c(
  "YEAR",
  "OWNERSHP",
  "MORTGAGE",
  "SEX",
  "AGE",
  "RACE",
  "HISPAN",
  "BPL",
  "ANCESTR1",
  "CITIZEN",
  "LANGUAGE",
  "EMPSTAT",
  "LABFORCE",
  "OCC",
  "IND",
  "FTOTINC",
  "POVERTY",
  "MIGPLAC1",
  "VETSTAT",
  "PWSTATE2",
  "OCC2010",
  "HHINCOME",
  "EDUC",
  "SPEAKENG",
  "UHRSWORK",
  "DEGFIELD",
  "SCHOOL",
  "INCWAGE",
  "IND1990",
  "CPI99"
  )


# Create an IPUMS USA extract description, selected samples, and variables.
# The extract description does not actually download the data, but establishes
# the parameters to be used to create the data extract. 
# Arguments commented out are left as default and are only shown for 
# purposes of indicating other parameters that can be used. 

extract <- define_extract_micro(
  collection = "usa",
  description = "Age, sex, and race: decennial and ACS samples",
  samples = samples,
  variables = variables,
  # time_use_variables = NULL,
  # sample_members = NULL,
  # data_format = "fixed_width",
  # data_structure = "rectangular",
  # rectangular_on = NULL,
  # case_select_who = "individuals",
  # data_quality_flags = NULL
)


# Submit the extract request to the IPUMS USA API. This will generate an 
# ipums_extract object with the extract definition indicated above and an 
# extract request number. 
submited_extract <- submit_extract(extract)

# Wait until IPUMS finishes preparing the requested extract. 
# When an extract is generated, IPUMS generates and pulls the data from its 
# internal servers. This may take a few minutes to generate depending on the 
# size of the extract. 
# When the extracts is ready for download a message in the console will appear
# indicating so. 
downloadable_extract <- wait_for_extract(submited_extract)

# Download the completed extract into the specified local directory.
extract_xml_file <- download_extract(downloadable_extract)

# We will create a new database in PostgreSQL. To do so we will first 
# connect to an existing data base. For this exercise we will use the default 
# data base in PGAdmin, postgres.
# If a data base was already created in PgAdmin you can directly call it and
# skip this step. 

temp_con <- dbConnect(
  RPostgres::Postgres(),
  dbname = 'postgres',
  host = "localhost",
  port = 5432,
  user = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD")
)

# Once that connection is established we will create a new database. 

dbExecute(temp_con, 
          "CREATE DATABASE ipums_workforce_data")

# Check that data base was created.

dbGetQuery(
  temp_con,
  "SELECT datname
   FROM pg_database
   WHERE datistemplate = FALSE
   ORDER BY datname;"
)

# After creating the new database we can disconnect from the server. 

dbDisconnect(temp_con)

# Now that we have created our new database we can connect to to it directly. 

con <- dbConnect(
  RPostgres::Postgres(),
  dbname = 'ipums_workforce_data',
  host = "localhost",
  port = 5432,
  user = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD")
)

# Load file metadata
ddi <- read_ipums_ddi("usa_00132.xml")

# Write data to database in chunks
read_ipums_micro_chunked(
  ddi,
  callback = readr::SideEffectChunkCallback$new(
    function(x, pos) {
      
      if (pos == 1) {
        
        # First chunk creates the table
        dbWriteTable(
          con,
          name = "decennial",
          value = x,
          row.names = FALSE,
          overwrite = TRUE
        )
        
      } else {
        
        # Remaining chunks are appended
        dbWriteTable(
          con,
          name = "decennial",
          value = x,
          row.names = FALSE,
          append = TRUE
        )
      }
      
      message(
        "Loaded rows ",
        format(pos, big.mark = ","),
        " through ",
        format(pos + nrow(x) - 1, big.mark = ",")
      )
    }
  ),
  chunk_size = 10000,
  verbose = FALSE
)


dbDisconnect(con)