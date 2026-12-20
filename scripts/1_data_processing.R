# packages ---------------------------------------------------------------------
library(tidyverse)
library(janitor)
library(readxl)

# read data files --------------------------------------------------------------
species_df_raw <- read_csv("data/20251201_LinusBlomqvis_CBC_Data_Request/20251201_LinusBlomqvis_CBC_Circle_Species_Report.csv")
aba_checklist_raw <- read_csv("data/ABA_Checklist-8.18.csv")
effort_raw <- read_csv("data/20251201_LinusBlomqvis_CBC_Data_Request/20251201_LinusBlomqvis_CBC_Effort_Many_Types_Report.csv")

if (max(effort_raw$count_yr) != max(species_df_raw$count_yr)) {
  stop("Effort data and species data end in different years")
}

# 2025 count (Audubon count 126, winter 2025-26), from the local compiler's
# submission, since it isn't in the Audubon data request yet. The sheet has no
# effort data, so party-hours are NA for 2025. When a new data request includes
# this count, delete this section, the 2025 junco correction, and the mentions
# of 2025 in species_notes and cbc_shiny/ui.R.
compiler_count_yr <- 126

if (compiler_count_yr %in% species_df_raw$count_yr) {
  stop("The Audubon data now includes the 2025 count; remove the compiler's file")
}

# Columns: row type (slash, issf, form), species, count, and the compiler's
# tallies. Rows without a species name are blank or totals. As in the Audubon
# data, a 0 is a count-week bird, and subspecies rows are additional to the
# species row, not included in it.
compiler_raw <- read_excel("data/2026 count submit 2-20-26.xlsx",
                           skip = 3,
                           col_names = c("row_type", "com_name", "how_many", "tally", "subtotal"),
                           col_types = c("text", "text", "numeric", "numeric", "numeric")) %>%
  filter(!is.na(com_name), com_name != "SPECIES TOTAL") %>%
  # Not counted in the compiler's species total. The compiler's 2023 sheet had 8,
  # which Audubon left out of its data, so leave them out here too.
  filter(com_name != "Swinhoe's White-eye") %>%
  mutate(count_yr = compiler_count_yr) %>%
  select(count_yr, com_name, how_many)

species_df_raw <- bind_rows(species_df_raw, compiler_raw)

# years ------------------------------------------------------------------------
# CBC count_yr 1 is the 1900 count. first_year is a placeholder year with no
# data, so graph axes start on a round number. last_year is the latest count
# in the data, so a new data request needs no changes here.
first_year <- 1960
last_year  <- max(1900 - 1 + species_df_raw$count_yr)
years      <- first_year:last_year

# clean aba_checklist  ---------------------------------------------------------

aba_checklist <- aba_checklist_raw %>%
  slice(4:1295) %>%
  clean_names() %>%
  filter(!is.na(names(.)[2])) %>%
  select(common_name = names(.)[2])

# Splits the ABA checklist (8.18) doesn't have yet. Use the current AOS names,
# as Birds of Santa Barbara County (2026 update) does: it links to this app by
# species name. The raw-data names are mapped in name_fixes below.
aba_checklist <- aba_checklist %>%
  mutate(common_name = recode(common_name,
                              "Whimbrel"       = "Hudsonian Whimbrel",
                              "Yellow Warbler" = "Northern Yellow Warbler"))

# Non-species taxa kept as their own series, as in the old dataset. They
# aren't on the ABA checklist, so insert them there to set their place in the
# taxonomic order: slash taxa and spuhs right after the last of their member
# species, subspecies groups right after their species (and not merged into
# it). All are left out of the species totals, as in the old 4_total_sp.R.
extra_taxa <- tribble(
  ~common_name,                          ~after,
  "Green-winged Teal (Eurasian)",        "Green-winged Teal",
  "Western/Clark's Grebe",               "Clark's Grebe",
  "jaeger sp.",                          "Long-tailed Jaeger",
  "Sooty/Short-tailed Shearwater",       "Sooty Shearwater",
  "Rufous/Allen's Hummingbird",          "Allen's Hummingbird",
  "Yellow-bellied/Red-naped Sapsucker",  "Red-naped Sapsucker",
  "Yellow-bellied/Red-naped/Red-breasted Sapsucker", "Red-breasted Sapsucker",
  "Northern Flicker (Yellow-shafted)",   "Northern Flicker",
  "Dark-eyed Junco (Slate-colored)",     "Dark-eyed Junco",
  "Dark-eyed Junco (Gray-headed)",       "Dark-eyed Junco (Slate-colored)",
  "Rose-breasted/Black-headed Grosbeak", "Black-headed Grosbeak"
)

for (i in seq_len(nrow(extra_taxa))) {
  pos <- match(extra_taxa$after[i], aba_checklist$common_name)
  if (is.na(pos)) stop("Not in ABA checklist: ", extra_taxa$after[i])
  aba_checklist <- aba_checklist %>%
    add_row(common_name = extra_taxa$common_name[i], .after = pos)
}

# clean species_df  ------------------------------------------------------------


species_df <- species_df_raw %>%
  type_convert() %>%
  mutate(year = 1900 - 1 + count_yr) %>%
  select(common_name = com_name, year, count = how_many) %>%
  filter(year >= first_year)

# Sapsuckers: "Yellow-bellied Sapsucker" covered all three forms until
# Red-breasted was split off (it has its own rows from the 1982 count), and
# Yellow-bellied plus Red-naped until Red-naped was split in 1985. Move those
# counts to the slash taxon that matches what the name meant at the time. The
# species themselves are set to NA for those years in the corrections below.
# Grebes: "Western Grebe" included Clark's until the 1985 split. The raw data
# calls the lumped species "Western/Clark's Grebe" in 1962-1971 and "Western
# Grebe" in the other years up to 1984; treat them all as the slash taxon.
# Solitary Vireo was split into Cassin's, Plumbeous and Blue-headed Vireo in
# 1997. Three of the four birds entered as "solitary vireo sp." match a record
# that Lehman lists under one species: Cassin's in Santa Barbara 31 December
# 1966 (the count day), and Plumbeous at Manning Park, Montecito, 29 December
# 1979 (the count day) and 30 December 1980-17 January 1981 (count on 3
# January). They are counted as that species, like the 2008 Winter Wren. The
# fourth (1983) matches nothing he itemises and is dropped with the spuhs.
solitary <- species_df %>% filter(common_name == "solitary vireo sp.", count > 0)
if (!identical(sort(solitary$year), c(1966, 1979, 1980, 1983)) || any(solitary$count != 1)) {
  stop("The 'solitary vireo sp.' records have changed; check the vireo assignments")
}
species_df <- species_df %>%
  mutate(common_name = case_when(
    common_name == "solitary vireo sp." & year == 1966 ~ "Cassin's Vireo",
    common_name == "solitary vireo sp." & year %in% c(1979, 1980) ~ "Plumbeous Vireo",
    common_name == "Western Grebe" & year <= 1984 ~ "Western/Clark's Grebe",
    common_name == "Yellow-bellied Sapsucker" & year <= 1981 ~
      "Yellow-bellied/Red-naped/Red-breasted Sapsucker",
    common_name == "Yellow-bellied Sapsucker" & year %in% 1982:1984 ~
      "Yellow-bellied/Red-naped Sapsucker",
    TRUE ~ common_name
  ))

# Merge older lumped names and spuhs into the species they now belong to,
# as sum_ssp() did in the old script (scripts/old/1_CBC_data_fcn.R). Without
# this, e.g. California Scrub-Jay would be 0 before 1996 because earlier
# birds were reported as "jay sp.". Targets use the raw-data names, which
# name_fixes below updates (e.g. Western Scrub-Jay -> California Scrub-Jay).
lumped_names <- tibble(
  old_name = c("Glossy/White-faced Ibis",
               "Wilson's/Common Snipe",
               "Pacific-slope/Cordilleran Flycatcher (Western Flycatcher)",
               "Tropical/Couch's Kingbird",
               "Oak/Juniper Titmouse (Plain Titmouse)",
               "Sagebrush/Bell's Sparrow (Sage Sparrow)",
               "Spotted/Eastern Towhee (Rufous-sided Towhee)",
               "jay sp.",
               "Pacific/Winter Wren",
               "towhee sp.",
               "screech-owl sp.",
               "Selasphorus sp.",
               "Short-billed Dowitcher",
               "Short-billed/Long-billed Dowitcher",
               "Manx Shearwater",
               # the lumped species of the time, counted as the one that occurs here in winter
               "American/Pacific Golden-Plover (Lesser Golden-Plover)",
               "Scripps's/Guadalupe Murrelet (Xantus's Murrelet)"),
  new_name = c("White-faced Ibis",
               "Wilson's Snipe",
               "Pacific-slope Flycatcher",
               "Tropical Kingbird",
               "Oak Titmouse",
               "Bell's Sparrow",
               "Spotted Towhee",
               "Western Scrub-Jay",
               "Pacific Wren",
               "California Towhee",
               "Western Screech-Owl", # reported as "screech-owl sp." 1961-1981
               "Rufous/Allen's Hummingbird", # same birds under the older name; the only other Selasphorus here, Broad-tailed, has three single records
               "Long-billed Dowitcher", # Lehman: Short-billed is very rare here in winter and was "erroneously but regularly reported" on the count (17 years, 1961-1981)
               "Long-billed Dowitcher", # dowitchers not identified to species (35 birds, 1972-1979); same reasoning
               "Black-vented Shearwater", # part of Manx until the early 1980s; all Manx here are from before that (1977-1981), and Lehman's first definite Manx in the county is from 2002
               "Pacific Golden-Plover", # Lehman: "only Pacific is found in winter"; he lists the birds of all six counts (1966-1978) as Pacific
               "Scripps's Murrelet") # Lehman: Guadalupe is a "late-summer and fall visitor well offshore", with dated records from July to October only
)

species_df <- species_df %>%
  left_join(lumped_names, by = c("common_name" = "old_name")) %>%
  mutate(common_name = coalesce(new_name, common_name)) %>%
  select(-new_name)

# Remove spuhs, slash taxa and hybrids, except those kept in extra_taxa
species_df <- species_df %>%
  filter(common_name %in% extra_taxa$common_name |
           !(str_detect(common_name, "sp\\.") |
               str_detect(common_name, "/") |
               str_detect(common_name, "hybrid")))

species_df <- species_df %>%
  mutate(
    species_base = if_else(common_name %in% extra_taxa$common_name,
                           common_name, # subspecies groups kept separate
                           str_replace(common_name, " \\(.*\\)$", ""))
    # e.g. "Bushtit (Pacific)" -> "Bushtit"
  ) %>%
  group_by(year, species_base) %>%   # add other grouping vars here if needed
  summarise(
    count = sum(count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(common_name = species_base)

# Raw-data names that differ from the ABA checklist, paired explicitly so the
# mapping doesn't depend on the order names appear in the data. The compiler's
# 2025 sheet already uses the new names, so those rows pass through unchanged
# and continue the same series.
name_fixes <- tribble(
  ~old_name,                    ~new_name,
  "Black-crowned Night-Heron",  "Black-crowned Night Heron",
  "Herring Gull",               "American Herring Gull",
  "House Wren",                 "Northern House Wren",
  "Mew Gull",                   "Short-billed Gull",
  "Barn Owl",                   "American Barn Owl",
  "African Collared-Dove",      "African Collared-Dove (1969-1994)",
  "Warbling Vireo",             "Western Warbling-Vireo",
  "Cattle Egret",               "Western Cattle-Egret",
  "Northern Goshawk",           "American Goshawk",
  "Thayer's Gull",              "Iceland Gull",
  "Common Ground-Dove",         "Common Ground Dove",
  "Ruddy Ground-Dove",          "Ruddy Ground Dove",
  "Pacific-slope Flycatcher",   "Western Flycatcher",
  "Western Scrub-Jay",          "California Scrub-Jay",
  "Yellow-crowned Night-Heron", "Yellow-crowned Night Heron",
  "Whimbrel",                   "Hudsonian Whimbrel",
  "Yellow Warbler",             "Northern Yellow Warbler"
)

# Stop if a raw name is neither on the checklist nor in name_fixes, since it
# would otherwise be dropped silently in the taxonomic join below
unmatched <- setdiff(unique(species_df$common_name),
                     c(aba_checklist$common_name, name_fixes$old_name))
if (length(unmatched) > 0) {
  stop("Names not in ABA checklist or name_fixes: ", paste(unmatched, collapse = ", "))
}

species_df <- species_df %>%
  left_join(name_fixes, by = c("common_name" = "old_name")) %>%
  mutate(common_name = coalesce(new_name, common_name)) %>%
  select(-new_name)

# Stop if a year has the same species under both its old and new name, which
# would give it two rows
if (anyDuplicated(species_df[c("year", "common_name")]) > 0) {
  stop("A species appears under two names in the same year")
}

# species_df in taxonomic order  -----------------------------------------------

species_df <- aba_checklist %>%
  left_join(species_df, 
            by = "common_name",
            relationship = "many-to-many") %>%
  filter(!is.na(count)) %>%
  mutate(common_name = factor(common_name, levels = unique(common_name)))

species_df <- data.frame(year = years) %>%
  left_join(species_df, by = "year")

df <- species_df %>%
  expand(common_name, year) %>%
  left_join(species_df, 
            by = c("year", "common_name"),
            relationship = "many-to-many") %>%
  mutate(count = ifelse(year != first_year & is.na(count), 0, count)) %>%
  mutate(common_name = as.character(common_name),
         common_name = if_else(common_name %in% extra_taxa$common_name,
                               common_name,
                               str_replace(common_name, " \\(.*\\)$", ""))) %>%
  filter(!is.na(common_name)) # drop the empty placeholder rows created by the year join above

# Manually fix apparent errors -------------------------------------------------
# Ported from the pre-2024 script (scripts/old/2_count_by_sp.R), one line per
# fix, with its original comments. Lines starting "# Note:" were added when
# the script moved to the 2025 data request. The erroneous values in that
# request are identical to the old dataset, so every fix still applies.

# Stop if a corrected species is missing from df (e.g. after a name change),
# so a correction can't silently do nothing.
corrected_species <- c("American Crow", "Common Raven", "Northern Flicker (Yellow-shafted)",
                       "Orange-crowned Warbler",
                       "California Thrasher", "White-crowned Sparrow",
                       "Cackling Goose", "Spotted Sandpiper", "Lesser Yellowlegs",
                       "Glaucous Gull", "Glaucous-winged Gull", "Vaux's Swift", "Yellow-bellied Sapsucker",
                       "Red-naped Sapsucker", "Red-breasted Sapsucker",
                       "Yellow-bellied/Red-naped Sapsucker",
                       "Yellow-bellied/Red-naped/Red-breasted Sapsucker",
                       "Western Grebe", "Clark's Grebe",
                       "Winter Wren", "Pacific Wren", "Cassin's Vireo", "Plumbeous Vireo",
                       "Dark-eyed Junco (Slate-colored)",
                       "American Herring Gull", "Ring-billed Gull", "Double-crested Cormorant",
                       "Common Tern", "Black-chinned Hummingbird", "Ash-throated Flycatcher")
missing_species <- setdiff(corrected_species, df$common_name)
if (length(missing_species) > 0) {
  stop("Species to correct not found in df: ", paste(missing_species, collapse = ", "))
}

df$count[df$common_name == "American Crow" & df$year == 1967] <- df$count[df$common_name == "Common Raven" & df$year == 1967]
df$count[df$common_name == "Common Raven" & df$year == 1967] <- NA
# Note: the old script only set Yellow-shafted 1967 to NA. The 230 are moved
# to Northern Flicker instead: Yellow-shafted is 0-1 in all other years, and
# 1967 has no other flicker record (Red-shafted was 270 in 1966, 200 in 1968),
# so they look like Red-shafted entered as Yellow-shafted.
df$count[df$common_name == "Northern Flicker" & df$year == 1967] <- df$count[df$common_name == "Northern Flicker (Yellow-shafted)" & df$year == 1967]
df$count[df$common_name == "Northern Flicker (Yellow-shafted)" & df$year == 1967] <- NA
# 2020: the local compiler's figures replace Audubon's for two species.
# `audubon` is what the Audubon data has (subspecies rows included; Orange-
# crowned Warbler has no row at all). These are the only corrections that
# also go into the total individuals, further down.
compiler_2020 <- tribble(
  ~common_name,             ~count, ~audubon,
  "Orange-crowned Warbler", 288,    0,
  "White-crowned Sparrow",  1728,   48
)
for (i in seq_len(nrow(compiler_2020))) {
  is_record <- df$common_name == compiler_2020$common_name[i] & df$year == 2020
  if (df$count[is_record] != compiler_2020$audubon[i]) {
    stop("The Audubon 2020 count has changed for ", compiler_2020$common_name[i],
         "; check whether the compiler's figure is still needed")
  }
  df$count[is_record] <- compiler_2020$count[i]
}
df$count[df$common_name == "California Thrasher" & df$year == 1979] <- NA # was 900; Lehman: "certainly in error"
# Note: Cackling Goose is 0 (not a count) in 1961-2003 in both datasets, so
# this turns "none seen" into "no data". Cackling was part of Canada Goose
# until the split in July 2004 (AOU 45th supplement), so it could first be
# reported on the 2004 count. The pre-split birds stay under Canada Goose, not
# in a slash series like the grebes: Lehman has only about 12 county records
# of Cackling Goose for 1983-1994, with an increase from the late 1990s, so
# it was a rarity for nearly all of those years, as Winter Wren is among the
# Pacific/Winter Wrens. A slash is kept where both species were regular.
df$count[df$common_name == "Cackling Goose" & df$year %in% 1961:2003] <- NA
df$count[df$common_name == "Spotted Sandpiper" & df$year == 1978] <- NA # Lehman: "doubtfully correct"
df$count[df$common_name == "Glaucous-winged Gull" & df$year == 1963] <- NA # was 240; Lehman: "very likely in error"
df$count[df$common_name == "Lesser Yellowlegs" & df$year == 1971] <- NA # Lehman: past reports of large numbers on the count "almost certainly erroneous"
# Glaucous Gull 1967: 19 reported and no Glaucous-winged Gull (38 in 1966, 64
# in 1968). Lehman has no such record and calls 5 Glaucous Gulls in one area
# "an unprecedented concentration", so they look like Glaucous-winged entered
# under the wrong name, like the ravens and flickers of the same count.
if (df$count[df$common_name == "Glaucous-winged Gull" & df$year == 1967] != 0) {
  stop("Glaucous-winged Gull now has a 1967 count; check the Glaucous Gull correction")
}
df$count[df$common_name == "Glaucous-winged Gull" & df$year == 1967] <- df$count[df$common_name == "Glaucous Gull" & df$year == 1967]
df$count[df$common_name == "Glaucous Gull" & df$year == 1967] <- NA
df$count[df$common_name == "Vaux's Swift" & df$year == 1976] <- NA # not among the winter records Lehman lists

# More records that Lehman rejects, found by going through every mention of
# the Santa Barbara count in Birds of Santa Barbara County (December 2026).
# `was` is the count in the Audubon data; the species notes quote Lehman.
# - Gulls and cormorants: he calls the count an error or probably one.
# - Common Tern, Black-chinned Hummingbird, Ash-throated Flycatcher: winter
#   reports he does not accept. The years kept are those with a bird he lists
#   as documented on or around the count day.
# Counts he only hints at doubting ("if correct") are left as reported, with a
# note: see "Doubted but unchanged" in species_notes.
lehman_rejected <- tribble(
  ~common_name,                ~year, ~was,
  "American Herring Gull",     1966,  140,  # "certainly in error"
  "Ring-billed Gull",          1966,  2100, # "likely in error"
  "Double-crested Cormorant",  1962,  1200, # "probably in error", partly Brandt's
  "Double-crested Cormorant",  1979,  1049,
  "Common Tern",               1963,  1,    # others "likely involved Forster's Terns"
  "Common Tern",               1965,  7,
  "Common Tern",               1966,  5,
  "Common Tern",               1969,  1,
  "Common Tern",               1971,  1,
  "Common Tern",               1975,  2,
  "Black-chinned Hummingbird", 1971,  1,    # only the January 1982 bird is documented
  "Black-chinned Hummingbird", 1974,  2,
  "Ash-throated Flycatcher",   1963,  2,    # no documented bird for these counts
  "Ash-throated Flycatcher",   1966,  1,
  "Ash-throated Flycatcher",   1969,  1
)
# Stop if a count is no longer what the notes say it was
for (i in seq_len(nrow(lehman_rejected))) {
  is_record <- df$common_name == lehman_rejected$common_name[i] & df$year == lehman_rejected$year[i]
  if (!isTRUE(df$count[is_record] == lehman_rejected$was[i])) {
    stop("Count has changed: ", lehman_rejected$common_name[i], " ", lehman_rejected$year[i])
  }
  df$count[is_record] <- NA
}

# Ash-throated Flycatcher 1972: 2 reported, but Lehman gives "only 1
# individual" for that count day (23 December 1972)
if (df$count[df$common_name == "Ash-throated Flycatcher" & df$year == 1972] != 2) {
  stop("The 1972 Ash-throated Flycatcher count is no longer 2; check the correction")
}
df$count[df$common_name == "Ash-throated Flycatcher" & df$year == 1972] <- 1

# Sapsuckers: the pre-split counts were moved to slash taxa above. A sapsucker
# that could not be reported separately in a year is NA there, not 0. The two
# Red-naped identified before the split (1981 and 1984) are kept.
# Note: the old script moved Yellow-bellied to the two-way slash for all of
# 1961-1985 (Lehman only mentions 12 records 1978-1994). The 1985 bird now
# stays as Yellow-bellied, since all three were separate species by then.
df$count[df$common_name == "Yellow-bellied Sapsucker" & df$year %in% 1961:1984] <- NA
df$count[df$common_name == "Red-naped Sapsucker" & df$year %in% c(1961:1980, 1982:1983)] <- NA
df$count[df$common_name == "Red-breasted Sapsucker" & df$year %in% 1961:1981] <- NA
df$count[df$common_name == "Yellow-bellied/Red-naped Sapsucker" & df$year %in% 1961:1981] <- NA # part of the three-way slash then

# Grebes: likewise, the pre-split counts were moved to Western/Clark's Grebe
# above. The Clark's identified before the split (1983 and 1984) are kept.
df$count[df$common_name == "Western Grebe" & df$year %in% 1961:1984] <- NA
df$count[df$common_name == "Clark's Grebe" & df$year %in% 1961:1982] <- NA

# Scripps's Murrelet and Pacific Golden-Plover are not blanked before their
# splits (July 2012, AOU 53rd supplement; July 1993, 39th supplement): the
# birds reported as Xantus's Murrelet and Lesser Golden-Plover are counted as
# these species (see lumped_names), since Guadalupe Murrelet and American
# Golden-Plover are not winter birds here. So a zero in those years means none
# of the lumped species was reported, as for Canada Goose and Pacific Wren.

# Winter Wren: one species with Pacific Wren until the split in July 2010 (AOU
# 51st supplement). Those birds are counted as Pacific Wren (see lumped_names).
df$count[df$common_name == "Winter Wren" & df$year %in% 1961:2009] <- NA

# One of the 2 birds on the 3 January 2009 count (2008) was a Winter Wren: it is
# pictured in Audubon's report for that season (American Birds, 109th CBC), in
# Lehman (Montecito, 3-21 January 2009), and accepted by the California Bird
# Records Committee (35th report, record 2010-078).
if (df$count[df$common_name == "Pacific Wren" & df$year == 2008] != 2) {
  stop("The 2008 Pacific/Winter Wren count is no longer 2; check the Winter Wren correction")
}
df$count[df$common_name == "Winter Wren" & df$year == 2008] <- 1
df$count[df$common_name == "Pacific Wren" & df$year == 2008] <- 1

# Cassin's and Plumbeous Vireo: part of Solitary Vireo until the split in 1997
# (AOU 41st supplement). The single birds identified before then are kept, and
# so are the Solitary Vireos assigned from Lehman's records (see above).
df$count[df$common_name == "Cassin's Vireo" & df$year %in% setdiff(1961:1996, c(1966, 1987, 1988))] <- NA
df$count[df$common_name == "Plumbeous Vireo" & df$year %in% setdiff(1961:1996, c(1979, 1980, 1986, 1987, 1989, 1994))] <- NA

# The compiler's 2025 sheet lists "Dark-eyed Junco (Slate-colored/cismontanus)"
# with no number, so whether there were any is unknown: NA, not 0
df$count[df$common_name == "Dark-eyed Junco (Slate-colored)" & df$year == 2025] <- NA

# Drop species with no birds in any year (count-week-only records are
# reported as 0), as cbc_tidy_data_fcn() did in the old script
df <- df %>%
  group_by(common_name) %>%
  filter(any(count > 0, na.rm = TRUE)) %>%
  ungroup()

# Total species by year --------------------------------------------------------

# Species certainly present in a year whose count was set to NA above because
# the reported number was implausible. They count towards the total; their
# graphs still show NA. This is a named list, not a rule: the sapsuckers and
# grebes are also NA in the years before their splits, and stay out of the
# total. Lesser Yellowlegs 1971 and Common Raven 1967 are left out because
# the data can't show the species was there that year, and so are the winter
# Common Terns, Black-chinned Hummingbirds and Ash-throated Flycatchers that
# Lehman does not accept, where the bird's presence is what is in doubt.
present_count_unknown <- tribble(
  ~common_name,              ~year,
  "California Thrasher",      1979,
  "Spotted Sandpiper",        1978,
  "Glaucous-winged Gull",     1963, # a regular winter gull, counted in all the years around it
  "American Herring Gull",    1966, # likewise regular; only the number is doubted
  "Ring-billed Gull",         1966,
  "Double-crested Cormorant", 1962,
  "Double-crested Cormorant", 1979
)

# Stop if a listed record isn't an NA in df, so the list can't go stale
listed <- df %>% semi_join(present_count_unknown, by = c("common_name", "year"))
if (nrow(listed) != nrow(present_count_unknown) || any(!is.na(listed$count))) {
  stop("present_count_unknown has a record that is missing from df or not NA")
}

tot_sp_by_year <- df %>%
  filter(!common_name %in% extra_taxa$common_name) %>% # not species; excluded as in old 4_total_sp.R
  left_join(mutate(present_count_unknown, count_unknown = TRUE),
            by = c("common_name", "year")) %>%
  filter((!is.na(count) & count != 0) | !is.na(count_unknown)) %>%
  group_by(year) %>%
  summarize(tot_sp_by_year = n())

tot_sp_df <- data.frame(year = years)

tot_sp_df <- tot_sp_df %>%
  left_join(tot_sp_by_year, by = "year")

# Species notes ----------------------------------------------------------------

# Short notes shown under a species' graph in the app, one per series that the
# steps above change: splits and lumps, merged names, subspecies groups shown
# separately, and corrected records. Each note describes what this script does
# to that series, so update the note when the code changes. Plain renames
# (name_fixes) have no note, except Iceland Gull, where the old name says
# which birds they were. The notes under "Doubted but unchanged" are on counts
# the script leaves alone: they pass on Lehman's doubt about a count shown as
# reported.
species_notes <- tribble(
  ~common_name, ~note,

  # Splits and lumps
  "Western/Clark's Grebe",
  "Western and Clark's Grebe were counted as one species, 'Western Grebe,' until Clark's was split off in 1985. All of those birds, through 1984, are shown here. From 1985 on, this series is birds not identified as either species. None were reported until 2006, possibly because unidentified birds were entered as Western Grebe.",
  "Western Grebe",
  "Blank through 1984. Until Clark's Grebe was split off in 1985 the two were counted as one species, and those counts are shown under 'Western/Clark's Grebe.' Counts from 1985 to 2005 may include some birds not identified to species.",
  "Clark's Grebe",
  "Counted as part of Western Grebe until it was split off in 1985. Earlier years are blank, except for birds identified as Clark's in 1983 and 1984. The combined counts through 1984 are shown under 'Western/Clark's Grebe.'",
  "Yellow-bellied/Red-naped/Red-breasted Sapsucker",
  "Through 1981 these three were counted as one species, 'Yellow-bellied Sapsucker.' All birds reported under that name from 1961 to 1981 are shown here.",
  "Yellow-bellied/Red-naped Sapsucker",
  "From 1982 to 1984 Red-breasted Sapsucker was reported separately but Red-naped was not yet split off, so birds reported as 'Yellow-bellied Sapsucker' in those years are shown here. Blank through 1981, when all three were counted together (see 'Yellow-bellied/Red-naped/Red-breasted Sapsucker'). The 2013 bird was reported as not identified to species.",
  "Yellow-bellied Sapsucker",
  "Blank through 1984. Until then the name 'Yellow-bellied Sapsucker' also covered Red-naped Sapsucker and, through 1981, Red-breasted Sapsucker. Those counts are shown under 'Yellow-bellied/Red-naped/Red-breasted Sapsucker' (1961-1981) and 'Yellow-bellied/Red-naped Sapsucker' (1982-1984).",
  "Red-naped Sapsucker",
  "Counted as part of Yellow-bellied Sapsucker until it was split off in 1985. Earlier years are blank, except for single birds identified as Red-naped in 1981 and 1984. The combined counts are shown under 'Yellow-bellied/Red-naped/Red-breasted Sapsucker' (1961-1981) and 'Yellow-bellied/Red-naped Sapsucker' (1982-1984).",
  "Red-breasted Sapsucker",
  "Blank through 1981. It was first reported separately in 1982; before that it was counted as part of Yellow-bellied Sapsucker, and those counts are shown under 'Yellow-bellied/Red-naped/Red-breasted Sapsucker.'",
  "Winter Wren",
  "Counted as one species with Pacific Wren until 2010. Years through 2009 are blank, except for one bird in 2008 (the count on 3 January 2009), which was photographed, accepted by the California Bird Records Committee and listed in Lehman's Birds of Santa Barbara County (Montecito, 3-21 January 2009). All others from those years are shown under Pacific Wren.",
  "Cassin's Vireo",
  "Counted as part of Solitary Vireo until it was split off in 1997. Years through 1996 are blank, except for single birds identified as Cassin's in 1987 and 1988 and one bird in 1966. That bird was reported only as Solitary Vireo; Lehman's Birds of Santa Barbara County lists a Cassin's Vireo in Santa Barbara on the count day, 31 December 1966. A Solitary Vireo reported in 1983 could not be assigned to a species and is not shown.",
  "Plumbeous Vireo",
  "Counted as part of Solitary Vireo until it was split off in 1997. Years through 1996 are blank, except for single birds identified as Plumbeous in 1986, 1987, 1989 and 1994 and single birds in 1979 and 1980. Those two were reported only as Solitary Vireo; Lehman's Birds of Santa Barbara County lists a Plumbeous Vireo at Manning Park, Montecito, on 29 December 1979 and from 30 December 1980 to 17 January 1981, which covers both count days. A Solitary Vireo reported in 1983 could not be assigned to a species and is not shown.",
  "Cackling Goose",
  "Counted as part of Canada Goose until it was split off in 2004. Earlier years are blank, and any Cackling Geese from those years are included under Canada Goose.",
  "Canada Goose",
  "Counts through 2003 may include a few Cackling Geese, which were part of this species until 2004. According to Lehman's Birds of Santa Barbara County, Cackling Goose was very rare here before the late 1990s, with only about 12 county records between 1983 and 1994.",

  # Merged names
  "Western Screech-Owl",
  "Birds listed as 'screech-owl sp.' in the Audubon data (every year through 1981) are counted here. Western and Eastern Screech-Owl were one species, 'Screech Owl,' until the early 1980s, and Eastern Screech-Owl is not known from Santa Barbara County.",
  "California Scrub-Jay",
  "Birds listed as 'jay sp.' in the Audubon data (through 1995) and as Western Scrub-Jay (1996 to 2024) are counted here. The first are the former Scrub Jay, which was split into Western, Island and Florida Scrub-Jay in 1995; Western Scrub-Jay was in turn split into California and Woodhouse's Scrub-Jay in 2016. Only California Scrub-Jay occurs on the mainland of Santa Barbara County.",
  "California Towhee",
  "Birds listed as 'towhee sp.' in the Audubon data (through 1988) are counted here. They are the former Brown Towhee, which was split into California and Canyon Towhee in 1989, and Canyon Towhee is not known from Santa Barbara County.",
  "Spotted Towhee",
  "Birds reported as Rufous-sided Towhee (through 1985) are counted here. Rufous-sided Towhee was split into Spotted and Eastern Towhee in 1995, and Eastern Towhee is not known from Santa Barbara County.",
  "Oak Titmouse",
  "Birds reported as Plain Titmouse (through 1996) are counted here. Plain Titmouse was split into Oak and Juniper Titmouse in 1997, and Juniper Titmouse is not known from Santa Barbara County.",
  "Bell's Sparrow",
  "All records were reported as Sage Sparrow, which was split into Bell's and Sagebrush Sparrow in 2013. They are counted here as Bell's: according to Lehman's Birds of Santa Barbara County, Bell's Sparrows are resident in chaparral in the Santa Ynez Mountains, where the count has found them, while Sagebrush Sparrow is a casual visitor first recorded in the county in 2006.",
  "Pacific Wren",
  "Birds listed as 'Pacific/Winter Wren' in the Audubon data are counted here: all records through 2009, before the two were split, and one bird in 2022. One of the two birds reported in 2008 was a Winter Wren and is shown there.",
  "Black-vented Shearwater",
  "Includes 43 birds reported as Manx Shearwater in 1977, 1978, 1979 and 1981. Black-vented was counted as part of Manx Shearwater until the early 1980s, and according to Lehman's Birds of Santa Barbara County the first definite Manx Shearwater in the county was not seen until 2002, so they are counted as Black-vented.",
  "Wilson's Snipe",
  "Birds listed as 'Wilson's/Common Snipe' in the Audubon data (through 2001) are counted here. Wilson's Snipe was split from Common Snipe in 2002, and Common Snipe is not known from Santa Barbara County.",
  "White-faced Ibis",
  "Includes 15 birds reported as 'Glossy/White-faced Ibis' in 2016.",
  "Western Flycatcher",
  "Includes birds reported as Pacific-slope Flycatcher and as 'Pacific-slope/Cordilleran Flycatcher.' The two were merged back into Western Flycatcher in 2023.",
  "Tropical Kingbird",
  "Includes 3 birds reported as 'Tropical/Couch's Kingbird' in 1971.",
  "Rufous/Allen's Hummingbird",
  "Birds not identified as either Rufous or Allen's Hummingbird. Includes those listed as 'Selasphorus sp.' in the Audubon data, the name used in most years.",
  "Long-billed Dowitcher",
  "Includes every bird reported as Short-billed Dowitcher (17 years between 1961 and 1981) and 35 dowitchers not identified to species (five years between 1972 and 1979). According to Lehman's Birds of Santa Barbara County, Short-billed Dowitcher is very rare here in winter and was 'erroneously but regularly reported' on Santa Barbara counts. A few of those reports may have been correct, since he adds that Short-billeds 'probably did winter in larger numbers when tidal mudflats were more extensive.' The 230 shown for 1978 is the 218 that Lehman gives as the winter maximum plus that year's 10 'Short-billed' and 2 unidentified dowitchers.",
  "Pacific Golden-Plover",
  "Includes 11 birds reported as Lesser Golden-Plover in six years between 1966 and 1978, before that species was split into American and Pacific Golden-Plover in 1993. According to Lehman's Birds of Santa Barbara County, 'only Pacific is found in winter,' and the birds of all six counts are among the winter records he lists as 'all assumed to involve Pacific.'",
  "Scripps's Murrelet",
  "Includes 13 birds reported as Xantus's Murrelet in five years between 1965 and 2011, before that species was split into Scripps's and Guadalupe Murrelet in 2012. They are counted as Scripps's because Guadalupe Murrelet is, according to Lehman's Birds of Santa Barbara County, a 'late-summer and fall visitor well offshore.' The 4 and 6 reported in 1965 and 1966 are shown as reported, though Lehman does not mention them and calls Scripps's Murrelet very rare in early winter and very rare or casual from shore.",
  "Iceland Gull",
  "All records through 2024 were reported as Thayer's Gull, which was merged into Iceland Gull in 2017.",

  # Subspecies groups shown separately
  "Northern Flicker",
  "Does not include birds reported as Yellow-shafted, which are shown separately. The exception is 1967, when 230 Yellow-shafted and no other flickers were reported: they are counted here.",
  "Northern Flicker (Yellow-shafted)",
  "Shown separately and not included in Northern Flicker. 1967 is blank: the 230 reported that year, with no other flickers, are counted as Northern Flicker.",
  "Dark-eyed Junco",
  "Does not include birds reported as Slate-colored or Gray-headed, which are shown separately.",
  "Dark-eyed Junco (Slate-colored)",
  "Shown separately and not included in Dark-eyed Junco. 2025 is blank: the local count compiler's list has an entry for Slate-colored, combined with the 'cismontanus' form, but no number.",
  "Dark-eyed Junco (Gray-headed)",
  "Shown separately and not included in Dark-eyed Junco.",
  "Green-winged Teal",
  "Does not include birds reported as Eurasian, which are shown separately. The 1969 count (590) is shown as reported; it is far above the highest count listed in Lehman's Birds of Santa Barbara County (245, in 1977), which does not mention it.",
  "Green-winged Teal (Eurasian)",
  "Shown separately and not included in Green-winged Teal.",

  # Corrected records
  "American Crow",
  "In 1967, 450 Common Ravens and no American Crows were reported. They are counted here as American Crows. Lehman's Birds of Santa Barbara County calls the raven count 'certainly in error' (dated there to December 1968; the count was on 30 December 1967).",
  "Common Raven",
  "1967 is blank: the 450 reported that year, with no American Crows, are counted as American Crow. Lehman's Birds of Santa Barbara County calls the 450 'certainly in error' (dated there to December 1968; the count was on 30 December 1967).",
  "Orange-crowned Warbler",
  "The 2020 count (288) is from the local count compiler. The Audubon data has no record for that year.",
  "White-crowned Sparrow",
  "The 2020 count (1,728) is from the local count compiler. The Audubon data has 48.",
  "California Thrasher",
  "1979 is blank: the 900 reported that year are 'certainly in error' according to Lehman's Birds of Santa Barbara County. The species still counts towards that year's total species.",
  "Spotted Sandpiper",
  "1978 is blank: the 190 reported that year are probably incorrect according to Lehman's Birds of Santa Barbara County. The species still counts towards that year's total species.",
  "Lesser Yellowlegs",
  "1971 is blank. The 21 reported that year are far more than in any other year (at most 4), and Lehman's Birds of Santa Barbara County calls past reports of large numbers on Santa Barbara counts 'almost certainly erroneous.'",
  "Glaucous Gull",
  "1967 is blank: the 19 reported that year, with no Glaucous-winged Gulls, are counted as Glaucous-winged Gull. They do not appear in Lehman's Birds of Santa Barbara County, which calls 5 in one area 'an unprecedented concentration.'",
  "Glaucous-winged Gull",
  "1963 is blank: the 240 reported that year are 'very likely in error' according to Lehman's Birds of Santa Barbara County. The species still counts towards that year's total species. This casts some doubt on the 190 reported in 1964, which Lehman does not mention and which are shown as reported. In 1967, 19 Glaucous Gulls and no Glaucous-winged Gulls were reported; they are counted here as Glaucous-winged Gulls.",
  "Vaux's Swift",
  "1976 is blank: the 35 reported that year are not among the winter records listed in Lehman's Birds of Santa Barbara County, so they were seemingly treated as an error there.",

  "American Herring Gull",
  "1966 is blank: the 140 reported that year are 'certainly in error' according to Lehman's Birds of Santa Barbara County, which says counts usually find fewer than 12. The species still counts towards that year's total species.",
  "Ring-billed Gull",
  "1966 is blank: the 2,100 reported that year were 'likely in error' according to Lehman's Birds of Santa Barbara County. The species still counts towards that year's total species. This casts some doubt on the 2,000 reported in 1965, which Lehman does not mention and which are shown as reported.",
  "Double-crested Cormorant",
  "1962 and 1979 are blank: the 1,200 and 1,049 reported in those years 'were probably in error and partly involved misidentified Brandt's Cormorants' according to Lehman's Birds of Santa Barbara County. The species still counts towards those years' total species. This casts some doubt on the 1,000 reported in each of 1965 and 1966, which Lehman does not mention and which are shown as reported.",
  "Common Tern",
  "1963, 1965, 1966, 1969, 1971 and 1975 are blank. According to Lehman's Birds of Santa Barbara County, only a few winter records were adequately documented and most, if not all, of the others 'likely involved Forster's Terns.' The birds reported in those years (between 1 and 7) are not counted towards total species. Lehman accepts records on the count days of 1974 and 1995 and in the winter of 1990-91. Those counts are shown as reported, though his record may not cover all 4 birds of 1974.",
  "Black-chinned Hummingbird",
  "1971 and 1974 are blank: according to Lehman's Birds of Santa Barbara County, only one winter record has been 'properly documented,' a bird in Hope Ranch from 2 January to 20 February 1982, which matches the one shown for 1981 (the count on 2 January 1982). The birds reported in 1971 (1) and 1974 (2) are not counted towards total species.",
  "Ash-throated Flycatcher",
  "1963, 1966 and 1969 are blank: Lehman's Birds of Santa Barbara County says many winter reports 'lack sufficient details' and lists no documented bird for those counts, when 2, 1 and 1 were reported. They are not counted towards total species. 1972 is shown as 1, not the 2 reported, because Lehman gives 'only 1 individual' for that count day. In 1974, 2 were reported and he lists one. The counts from 1975 on are consistent with the wintering birds he lists.",

  # Doubted but unchanged
  "European Starling",
  "The 1964 count (10,000) is shown as reported. In Birds of Santa Barbara County, Lehman expresses some skepticism about it, noting that it would be 'a very high count if correct.'",
  "Pelagic Cormorant",
  "The 1965 count (57) is shown as reported. Lehman's Birds of Santa Barbara County says it 'may be in error and have partly involved misidentified Brandt's Cormorants.'",
  "Western Gull",
  "The 1966 count (4,900) is shown as reported. Lehman's Birds of Santa Barbara County says it 'would be exceptional if correct' and gives 1,800 as the highest count otherwise, though the Audubon data has more than that in a number of other years.",
  "American Coot",
  "The 1965 count (6,000) is shown as reported. Lehman's Birds of Santa Barbara County says it 'may or may not be correct.'",
  "Dunlin",
  "The 1972 and 1977 counts (117 and 147) are shown as reported. Lehman's Birds of Santa Barbara County cites them with the caveat 'if correct.'",
  "Least Sandpiper",
  "The 1977 count (471) is shown as reported. Lehman's Birds of Santa Barbara County says it 'would be exceptionally high if correct.'",
  "Hooded Oriole",
  "The 1971 count (4) is shown as reported. Lehman's Birds of Santa Barbara County calls it 'somewhat suspect': before the 1970s yellowish orioles in winter were mostly reported as Hooded, and many such birds are in fact Orchard Orioles.",
  "Allen's Hummingbird",
  "According to Lehman's Birds of Santa Barbara County, many birds reported as Allen's on recent counts were not adult males but female and immature Rufous/Allen's Hummingbirds. This makes recent trends harder to read, although numbers have clearly increased greatly."
)

# Stop if a note names a series that isn't in df (e.g. after a name change) or
# a series has two notes, so a note can't be orphaned or shadowed
orphan_notes <- setdiff(species_notes$common_name, df$common_name)
if (length(orphan_notes) > 0) {
  stop("Species notes for series not in df: ", paste(orphan_notes, collapse = ", "))
}
if (anyDuplicated(species_notes$common_name) > 0) {
  stop("More than one note for: ",
       paste(unique(species_notes$common_name[duplicated(species_notes$common_name)]), collapse = ", "))
}

# Notes that cite Birds of Santa Barbara County link to the species account
# they draw on, in the online edition (the bosbc app, which takes the species
# in its URL). The app turns the book's title in the note into the link.
# bosbc_species is the account's name there; a slash series has no account of
# its own, so it names the species whose account has the passage.
bosbc_title <- "Birds of Santa Barbara County"
bosbc_links <- tribble(
  ~common_name,                         ~bosbc_species,
  "European Starling",                  "European Starling",
  "Spotted Sandpiper",                  "Spotted Sandpiper",
  "Lesser Yellowlegs",                  "Lesser Yellowlegs",
  "Long-billed Dowitcher",              "Short-billed Dowitcher", # both quotes are in the Short-billed account
  "California Thrasher",                "California Thrasher",
  "Common Raven",                       "Common Raven",
  "American Crow",                      "Common Raven", # the passage is in the raven account
  "Winter Wren",                        "Winter Wren",
  "Glaucous Gull",                      "Glaucous Gull",
  "Glaucous-winged Gull",               "Glaucous-winged Gull",
  "Vaux's Swift",                       "Vaux's Swift",
  "American Herring Gull",              "American Herring Gull",
  "Ring-billed Gull",                   "Ring-billed Gull",
  "Double-crested Cormorant",           "Double-crested Cormorant",
  "Common Tern",                        "Common Tern",
  "Black-chinned Hummingbird",          "Black-chinned Hummingbird",
  "Ash-throated Flycatcher",            "Ash-throated Flycatcher",
  "Pelagic Cormorant",                  "Pelagic Cormorant",
  "Western Gull",                       "Western Gull",
  "American Coot",                      "American Coot",
  "Dunlin",                             "Dunlin",
  "Least Sandpiper",                    "Least Sandpiper",
  "Hooded Oriole",                      "Hooded Oriole",
  "Green-winged Teal",                  "Green-winged Teal",
  "Allen's Hummingbird",                "Allen's Hummingbird",
  "Canada Goose",                       "Cackling Goose", # the passage is in the Cackling Goose account
  "Pacific Golden-Plover",              "Pacific Golden-Plover",
  "Scripps's Murrelet",                 "Guadalupe Murrelet", # the quoted status is in the Guadalupe account
  "Cassin's Vireo",                     "Cassin's Vireo",
  "Plumbeous Vireo",                    "Plumbeous Vireo",
  "Black-vented Shearwater",            "Manx Shearwater", # the 2002 record is in the Manx account
  "Bell's Sparrow",                     "Bell's Sparrow"
)

# Stop if the notes that name the book and the notes with a link aren't the
# same set, so a citation can't go without a link or a link without its text
cites_book <- species_notes$common_name[str_detect(species_notes$note, fixed(bosbc_title))]
if (!setequal(cites_book, bosbc_links$common_name)) {
  stop("Notes citing the book and bosbc_links differ: ",
       paste(union(setdiff(cites_book, bosbc_links$common_name),
                   setdiff(bosbc_links$common_name, cites_book)), collapse = ", "))
}

species_notes <- species_notes %>%
  left_join(bosbc_links, by = "common_name") %>%
  mutate(link_text = if_else(is.na(bosbc_species), NA_character_, bosbc_title),
         link_url = if_else(is.na(bosbc_species), NA_character_,
                            str_c("https://linusblomqvist.shinyapps.io/bosbc/?species=",
                                  map_chr(coalesce(bosbc_species, ""), URLencode, reserved = TRUE)))) %>%
  select(-bosbc_species)

# Total individuals by year ----------------------------------------------------

# From the raw data, as in the old 5_total_count.R: every individual reported,
# including spuhs, slash taxa and hybrids, before the corrections above. This
# matches Audubon's raw totals (2025: the compiler's total less 5 Swinhoe's
# White-eyes), with one exception: 2020 uses the compiler's figures for
# Orange-crowned Warbler and White-crowned Sparrow (compiler_2020 above), which
# adds 1,968 birds. It is the only correction where the true numbers are known
# and differ from Audubon's; the others rename or move birds, or blank a count
# without a figure to put in its place.
tot_count_by_year <- species_df_raw %>%
  type_convert() %>%
  mutate(year = 1900 - 1 + count_yr) %>%
  filter(year >= first_year) %>%
  group_by(year) %>%
  summarize(sum_by_year = sum(how_many, na.rm = TRUE)) %>%
  mutate(sum_by_year = sum_by_year +
           if_else(year == 2020, sum(compiler_2020$count - compiler_2020$audubon), 0))

tot_count_by_year <- data.frame(year = years) %>%
  left_join(tot_count_by_year, by = "year")

# Effort -----------------------------------------------------------------------

effort_df <- effort_raw %>%
  mutate(year = 1900 - 1 + count_yr) %>%
  filter(year >= first_year) %>%
  group_by(year) %>%
  summarize(hours = sum(hours))

effort_df <- data.frame(year = years) %>%
  left_join(effort_df, by = "year")

# Save -------------------------------------------------------------------------
saveRDS(df, "cbc_shiny/sb_cbc_df.rds")
saveRDS(tot_sp_df, "cbc_shiny/tot_sp_df.rds")
saveRDS(tot_count_by_year, "cbc_shiny/tot_count_by_year.rds")
saveRDS(effort_df, "cbc_shiny/df_effort.rds")
saveRDS(species_notes, "cbc_shiny/species_notes.rds")
