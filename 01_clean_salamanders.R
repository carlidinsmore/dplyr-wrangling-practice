################################################################################
##        Data Wrangling with dplyr: Getting Your Data Analysis-Ready         ##
################################################################################
## Goal: turn data/raw/salamander_captures_raw.csv into an analysis-ready file,
## data/clean/salamander_captures_clean.csv, with a script anyone can re-run.
##
## Ground rules for a reproducible raw -> clean pipeline:
##   1. NEVER edit the raw file by hand. Every fix happens here, in code.
##   2. LOOK before you change anything. Count, summarize, glimpse.
##   3. FLAG suspicious values and decide on purpose -- don't silently delete.
##   4. Write down every decision in README.md (your future self will thank you).
##
##
## Tidy data, the 3 rules (from R 4 data scientists):
##   - each VARIABLE is a column
##   - each OBSERVATION is a row
##   - each VALUE is a cell
##
## Lines marked ## YOUR TURN have blanks (___) for you to fill in.
################################################################################


## ---- 0. Setup ----------------------------------------------------------------
## Open this project by double-clicking the .Rproj file (or File > Open Project)
## so file paths like "data/raw/..." work without setwd().
library(dplyr)
library(tidyr)
library(readr)

raw <- read_csv("data/raw/salamander_captures_raw.csv", show_col_types = FALSE)
species <- read_csv("data/raw/species_lookup.csv", show_col_types = FALSE)


################################################################################
## 1: Look before you touch
################################################################################
## Run each line. In the Zoom chat, post ONE problem you notice.
glimpse(raw)            # What TYPE is each column? Anything surprising?
count(raw, Sex)         # How many different ways is sex recorded?
count(raw, Habitat)
count(raw, `Sp code`)   # backticks `` are needed when a name has spaces
summary(raw)            # Look at the min and max of each numeric column
sum(duplicated(raw))    # How many rows are exact copies of another row?

## Which capture rows have a species code that ISN'T in the lookup table?
## anti_join() keeps rows from the left table with NO match in the right one.
anti_join(raw, species, by = c("Sp code" = "sp_code"))


################################################################################
## 2: Clean names & select columns
##   rename(new_name = old_name)   select(columns, in, the, order, you, want)
################################################################################
## Names with spaces and parentheses are painful to type. Rename to
## snake_case with units in the name (svl_mm, mass_g).
clean <- raw %>%
  rename(
    date     = Date,
    id       = ID,
    svl_mm   = `SVL (mm)`,
    tl_mm    = `TL (mm)`,
    sex      = Sex,
    habitat  = Habitat,
    mass_g   = Mass,
    sp_code  = ___            ## YOUR TURN
  ) %>%
  select(id, date, sp_code, sex, habitat, svl_mm, tl_mm, mass_g)

glimpse(clean)


################################################################################
## 3: Fix values with mutate()
##   mutate() changes a column or makes a new one; case_when() is a
##   multi-way if/else: condition ~ value
################################################################################
clean <- clean %>%
  distinct() %>%                                   # drop exact duplicate rows
  mutate(
    sp_code = toupper(trimws(sp_code)),            # "ambma" -> "AMBMA"
    habitat = tools::toTitleCase(tolower(trimws(habitat))),
    sex = case_when(
      tolower(sex) %in% c("f", "female") ~ "F",
      tolower(sex) %in% c(___, ___)      ~ "M",    ## YOUR TURN
      TRUE                               ~ NA_character_   # U and blanks -> NA
    ),
    mass_g = as.numeric(mass_g)   # Read the warning! What happened to "-"?
  ) %>%
  ## "Spring 2024" holds TWO variables in one cell -- not tidy! Split it:
  separate(date, into = c("season", "year"), sep = " ", remove = FALSE) %>%
  mutate(year = as.integer(year))

## Re-check: did the fixes work?
count(clean, sex)
count(clean, ___)                ## YOUR TURN: check habitat


################################################################################
## 4: Flag impossible values (don't silently delete!)
################################################################################
clean <- clean %>%
  mutate(
    flag_svl  = svl_mm > 150,          # no salamander here is 15 cm SVL
    flag_tail = ___ < ___,             ## YOUR TURN: total length can't be shorter than SVL
    flag_any  = flag_svl | flag_tail   # | means OR
  )

clean %>% filter(flag_any)             # look at them BEFORE deciding

## DISCUSS: For each flagged row -- fix it, set it to NA, or drop the row?
## Whatever we decide goes in README.md under "Cleaning decisions".
clean <- clean %>%
  mutate(
    svl_mm = if_else(flag_svl, svl_mm / 10, svl_mm),   # 845 -> 84.5 entry error
    tl_mm  = if_else(flag_tail, NA_real_, tl_mm)       # can't fix -> NA
  ) %>%
  select(-starts_with("flag_"))        # drop helper columns when done


################################################################################
## 5: Join the species lookup table
##   left_join(x, y, by = "key") keeps every row of x and adds y's columns
################################################################################
## Step 1: check for rows that WON'T match (should be 0 now -- why?)
anti_join(clean, species, by = "sp_code")

## Step 2: join, and confirm the row count didn't change
n_before <- nrow(clean)
clean <- clean %>% left_join(___, by = "sp_code")     ## YOUR TURN
n_after <- nrow(clean)
n_before == n_after


################################################################################
## 6: Debugging breakout rooms
################################################################################
## Goal: mean mass and sample size for each species, Vernal Pool captures only.
## This chunk has FOUR bugs. Fix them one at a time; run after each fix.
## Strategy: read the error message, then run the pipe one line at a time
## (highlight up to -- but not including -- a %>% and press Ctrl/Cmd+Enter).

clean %>%
  filter(habitat = "Vernal Pool")
  group_by(commonname) %>%
  summarise(mean_mass = mean(mass_g), n = n())

## Bug log -- what was each error, and how did you find it?
## 1.
## 2.
## 3.
## 4.


################################################################################
## 7: Data checks -- the script should STOP if something is wrong
################################################################################
## stopifnot() errors if any statement is FALSE. If someone adds new raw data
## with a typo, your script will catch it instead of passing it along.
stopifnot(
  !any(duplicated(clean)),
  all(clean$sex %in% c("F", "M", NA)),
  all(clean$habitat %in% c("Vernal Pool", "Upland Forest", "Stream", "Wetland")),
  all(clean$svl_mm < 150, na.rm = TRUE),
  all(clean$tl_mm >= clean$svl_mm, na.rm = TRUE),
  !any(is.na(clean$CommonName))
)


################################################################################
## 8: Save the analysis-ready file
################################################################################
dir.create("data/clean", showWarnings = FALSE)
write_csv(clean, "data/clean/salamander_captures_clean.csv")

## 
clean %>%
  group_by(CommonName, sex) %>%
  summarise(mean_svl = mean(svl_mm), n = n(), .groups = "drop")

## Last step: commit & push (RStudio Git tab -> check files -> Commit -> Push)
## Commit message idea: "Add cleaning script and clean salamander data"
################################################################################
