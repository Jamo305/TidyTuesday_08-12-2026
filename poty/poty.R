# Using R
# Option 1: tidytuesdayR R package 
## install.packages("tidytuesdayR")

# Loading packages
library(tidyverse)
library(cli)

tuesdata <- tidytuesdayR::tt_load('2026-12-15')
## OR
tuesdata <- tidytuesdayR::tt_load(2026, week = 50)

clean_table <- tuesdata$clean_table

# Option 2: Read directly from GitHub

poy <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-15/clean_table.csv')

# Creating occupation column


# Wraps terms in word boundaries; each term is a regex (e.g. "kings?" allows the plural)
pat <- function(x) str_c("\\b(?:", str_c(x, collapse = "|"), ")\\b")

politician_pat <- pat(c(
  "presidents?", "presidential", "presidium", "prime ministers?", "mayors?",
  "chancellors?", "senators?", "governors?", "congress", "kings?", "queens?",
  "emperors?", "dictators?", "premiers?", "secretary of state", "politicians?",
  "republic", "paramount leader", "supreme leader", "head of state",
  "party leader", "communist party", "parliament",
  "leader of the opposition", "opposition leader",
  "speaker of the house", "house of representatives", "congress(?:man|woman)",
  "republican party", "democratic party", "representatives?"
))

military_pat <- pat(c(
  "generals?", "admirals?", "military", "army", "commanders?", "war heroe?s?",
  "servicem[ae]n", "servicewom[ae]n", "fighters?", "warriors?", "combatants?",
  "troops?", "infantry(?:man|men)", "veterans?", "colonel", "captain",
  "marshal", "armed forces", "soldiers?"
))

religious_pat <- pat(c(
  "popes?", "archbishop", "bishop", "cardinal", "ayatollah", "dalai lama",
  "religio\\w*", "preachers?", "evangelists?"
))

scientist_pat <- pat(c(
  "astronauts?", "scientists?", "physicists?", "physicians?", "doctors?",
  "researchers?", "inventors?", "nobel", "engineers?", "orbiting"
))

activist_pat <- pat(c(
  "activists?", "civil rights", "reformers?", "campaigners?", "organizers?",
  "protest(?:s|ers?|ing)?", "trade union", "labou?r leader", "solidarity",
  "dissidents?", "rebels?", "opposition leader", "resistance"
))

business_pat <- pat(c(
  "ceo", "founders?", "co-?founded", "company", "corporation",
  "businessm[ae]n", "businesswom[ae]n", "industrialists?", "financiers?",
  "entrepreneurs?", "chairman", "bankers?", "tycoons?"
))

explorer_pat <- pat(c(
  "pilot(?:ed|ing)?", "aviators?", "transatlantic", "explorers?",
  "expedition", "athletes?"
))

arts_pat <- pat(c(
  "singers?", "actors?", "actress(?:es)?", "musicians?", "artists?",
  "authors?", "writers?", "journalists?", "filmmakers?", "entertainers?",
  "internet", "content creators?"
))


legal_pat <- pat(c("lawyers?", "attorneys?", "judges?"))

# ---- 2. Rule-based classification ---------------------------------------
# Order matters: the first matching rule wins
poy <- poy |>
  mutate(
    notes_lc = str_to_lower(notes),
    occupation = case_when(
      gender == "Group, idea or object"       ~ "Group / Idea / Object",
      str_detect(notes_lc, politician_pat)    ~ "Politician / Government leader",
      str_detect(notes_lc, military_pat)      ~ "Military leader",
      str_detect(notes_lc, religious_pat)     ~ "Religious leader",
      str_detect(notes_lc, scientist_pat)     ~ "Scientist / Inventor",
      str_detect(notes_lc, activist_pat)      ~ "Activist",
      str_detect(notes_lc, business_pat)      ~ "Business leader",
      str_detect(notes_lc, explorer_pat)      ~ "Explorer / Aviator",
      str_detect(notes_lc, arts_pat)          ~ "Arts / Media",
      str_detect(notes_lc, legal_pat)         ~ "Lawyer",
      TRUE ~ NA_character_
    )
  ) |>
  select(-notes_lc)

poy |> 
  count(occupation, sort = TRUE)

#  How many were left unclassified?
poy |> 
  count(is.na(occupation))

# Inspecting the misses, then adding keywords to the rules above

# poy |>
#   filter(is.na(occupation)) |> 
#   select(year, gender, name, notes) |>
#   print(n = Inf)

poy |> 
  filter(is.na(occupation)) |> 
  mutate(out = str_c(year, " | ", name, "\n", str_wrap(notes, 200), "\n")) |> 
  pull(out) |> 
  writeLines()

#  Summary 
poy |>
  count(occupation, sort = TRUE) |>
  mutate(pct = round(100 * n / sum(n), 2)) |>
  bind_rows(
    tibble(occupation = "Total", n = nrow(poy), pct = 100)
  )



# Inspecting cases when one is an opposition

patterns <- list(
  "Politician / Head of state" = politician_pat,
  "Military leader"            = military_pat,
  "Religious leader"           = religious_pat,
  "Scientist / Inventor"       = scientist_pat,
  "Activist"                   = activist_pat,
  "Business leader"            = business_pat,
  "Arts / Media"               = arts_pat,
  "Lawyer"                     = legal_pat
)

show_notes <- function(data, occ) {
  pat <- patterns[[occ]] |> str_replace_all(" ", "\\\\s+")  # let multi-word terms match across line breaks
  
  data |>
    filter(occupation == occ) |>
    mutate(
      wrapped = str_wrap(notes, 100),
      wrapped = str_replace_all(
        wrapped,
        regex(pat, ignore_case = TRUE),
        \(m) bg_yellow(col_black(m))
      ),
      out = str_c(year, " | ", name, "\n", wrapped, "\n")
    ) |>
    pull(out) |>
    writeLines()
}

show_notes(poy, "Politician / Head of state")
show_notes(poy, "Military leader")
show_notes(poy, "Religious leader")
show_notes(poy, "Scientist / Inventor")
show_notes(poy, "Business leader")
show_notes(poy, "Activist")
show_notes(poy, "Explorer / Athlete")
show_notes(poy, "Arts / Media")
show_notes(poy, "Group / Collective")
show_notes(poy, "Opposition")
show_notes(poy, "lawyer")


############### Generating Profession column ##########################################


# Lookup table of profession
profession_lookup <- tribble(
  ~category,                         ~regex,                              ~profession,
  # Politician / Government leader
  "Politician / Government leader",  "paramount leader|supreme leader",   "Paramount / supreme leader",
  "Politician / Government leader",  "presidents?|presidential|presidium", "President",
  "Politician / Government leader",  "prime ministers?",                  "Prime minister",
  "Politician / Government leader",  "chancellors?",                      "Chancellor",
  "Politician / Government leader",  "premiers?",                         "Premier",
  "Politician / Government leader",  "mayors?",                           "Mayor",
  "Politician / Government leader",  "governors?",                        "Governor",
  "Politician / Government leader",  "senators?",                         "Senator",
  "Politician / Government leader",  "kings?|queens?|emperors?",          "Monarch",
  "Politician / Government leader",  "dictators?",                        "Dictator",
  "Politician / Government leader",  "secretary of state",                "Secretary of state",
  "Politician / Government leader",  "politicians?|congress|parliament|party leader|communist party|republic|revolutionary", "Politician",
  "Politician / Government leader", "speaker of the house",                      "Speaker of the House",
  "Politician / Government leader", "congress(?:man|woman)|house of representatives|representatives?", "Legislator",
  # Military leader
  "Military leader",                 "generals?",                         "General",
  "Military leader",                 "admirals?",                         "Admiral",
  "Military leader",                 "marshal|colonel|captain|commanders?", "Military commander",
  "Military leader",                 "soldiers?|troops?|veterans?|servicem[ae]n|servicewom[ae]n|fighters?|warriors?|combatants?", "Soldier / Fighter",
  # Religious leader
  "Religious leader",                "popes?",                            "Pope",
  "Religious leader",                "archbishop|bishop|cardinal",        "Bishop / Cardinal",
  "Religious leader",                "ayatollah|dalai lama",              "Spiritual leader",
  "Religious leader",                "preachers?|evangelists?|religio\\w*", "Preacher / Religious figure",
  # Scientist / Inventor
  "Scientist / Inventor",            "astronauts?",                       "Astronaut",
  "Scientist / Inventor",            "physicists?|scientists?|researchers?|nobel", "Scientist",
  "Scientist / Inventor",            "physicians?|doctors?",              "Physician",
  "Scientist / Inventor",            "inventors?|engineers?",             "Inventor / Engineer",
  # Activist
  "Activist",                        "trade union|labou?r leader|solidarity", "Labor leader",
  "Activist",                        "dissidents?|rebels?|resistance|opposition leader", "Dissident",
  "Activist",                        "activists?|civil rights|campaigners?|organizers?|reformers?|protest(?:s|ers?|ing)?", "Activist",
  # Business leader
  "Business leader",                 "ceo|CEO",                               "CEO",
  "Business leader",                 "chairman",                          "Chairman",
  "Business leader",                 "founders?|co-?founded",             "Founder",
  "Business leader",                 "financiers?|bankers?",              "Financier",
  "Business leader",                 "industrialists?|tycoons?|businessm[ae]n|businesswom[ae]n|entrepreneurs?", "Entrepreneur / Industrialist",
  # Explorer / Aviator
  "Explorer / Aviator",              "pilot(?:ed|ing)?|aviators?|transatlantic", "Aviator",
  "Explorer / Aviator",              "explorers?|expedition",             "Explorer",
  "Explorer / Aviator",              "athletes?",                         "Athlete",
  # Arts / Media
  "Arts / Media",                    "singers?|musicians?",               "Musician",
  "Arts / Media",                    "actors?|actress(?:es)?",            "Actor",
  "Arts / Media",                    "authors?|writers?",                 "Writer",
  "Arts / Media",                    "journalists?",                      "Journalist",
  "Arts / Media",                    "filmmakers?",                       "Filmmaker",
  "Arts / Media",                    "artists?|entertainers?|internet|content creators?", "Artist / Entertainer",
  # Lawyer
  "Lawyer",                          "lawyers?|attorneys?",               "Lawyer",
  "Lawyer",                          "judges?",                           "Judge"
)

# A function of profession column
get_profession <- function(notes, occ, all = FALSE) {
  if (is.na(occ) || is.na(notes)) return(NA_character_)
  lk <- filter(profession_lookup, category == occ)
  if (nrow(lk) == 0) return(NA_character_)
  
  txt <- str_to_lower(notes) # all otes to lower case
  pos <- map_int(lk$regex, \(r) {
    as.integer(str_locate(txt, str_c("\\b(?:", r, ")\\b"))[1, "start"])
  })
  hit <- which(!is.na(pos))
  if (length(hit) == 0) return(NA_character_)
  
  if (all) {
    hit <- hit[order(pos[hit])]                       # order of appearance in the text
    str_c(unique(lk$profession[hit]), collapse = "; ")
  } else {
    lk$profession[hit[1]]                             # first match in lookup order = priority
  }
}


group_involvement <- tribble(
  ~year, ~name,                          ~involvement,
  1950,  "The American fighting-man",    "Military service",
  1956,  "The Hungarian freedom fighter","Uprising / resistance",
  1960,  "U.S. Scientists",              "Science / research",
  1966,  "The Inheritor",                "Generational",
  1968,  "The Apollo 8 astronauts",      "Space exploration",
  1969,  "The Middle Americans",         "Political bloc",
  1975,  "American women",               "Women's rights movement",
  1982,  "The Computer",                 "Technology",
  1988,  "The Endangered Earth",         "Environmental",
  1993,  "The Peacemakers",              "Peacemaking / diplomacy",
  2002,  "The Whistleblowers",           "Whistleblowing",
  2003,  "The American soldier",         "Military service",
  2005,  "The Good Samaritans",          "Philanthropy",
  2006,  "You",                          "Online content creation",
  2011,  "The Protester",                "Protest movement",
  2014,  "Ebola fighters",               "Public health / healthcare",
  2017,  "The Silence Breakers",         "Speaking out on harassment / abuse",
  2018,  "The Guardians",                "Journalism / press freedom",
  2022,  "The Spirit of Ukraine",        "Resistance and humanitarian aid",
  2025,  "The Architects of AI",         "Technology (AI)"
)

# Creating an override for the categories that do not match
# adding the profession categories that did not match with the profession column

overrides <- tribble(
  ~name,              ~occupation_override,             ~profession_override,
  "Peter Ueberroth",  "Business leader",                "Event organizer / Executive",
  "Walter Chrysler",  "Business leader",                "Automaker / Industrialist",
  "Owen D. Young",    "Business leader",                "Industrialist / Diplomat",
  "Winston Churchill","Politician / Government leader", "Prime minister / Statesman"
)


# Creating profession and all_profession column

poy <- poy |>
  left_join(group_involvement, by = c("year", "name")) |>
  left_join(overrides, by = "name") |>
  mutate(
    occupation      = coalesce(occupation_override, occupation),  # override first
    profession      = map2_chr(notes, occupation, get_profession),
    all_professions = map2_chr(notes, occupation, get_profession, all = TRUE),
    profession      = coalesce(profession_override, profession, involvement)
  ) |>
  select(-c(involvement, occupation_override, profession_override))



# poy <- poy |>
#   left_join(group_involvement, by = c("year", "name")) |>
#   mutate(profession = coalesce(profession, involvement)) |>
#   select(-involvement)





# Inspecting the results
poy |> select(year, name, occupation, profession, all_professions)

# Inspecting the total count per profession
poy |>
  count(occupation, profession, sort = TRUE) |> 
  print(n=26)

# Checking business occupation that did not match a profession
poy |> filter( occupation == "Business leader", is.na(profession)) |> 
  select(name,notes,profession)

   
# Working on the group category
# Viewing the name, notes for the "Group / Idea / Object" occupation
poy |> 
  filter(occupation == "Group / Idea / Object") |> 
  mutate(out = str_c(year, " | ", name, "\n", str_wrap(notes, 200), "\n")) |> 
  pull(out) |> 
  writeLines()


poy |>
  filter(is.na(profession)) |>
  select(year, gender, name, occupation,profession, notes)

poy |>
  filter(is.na(occupation)) |>
  select(year, gender, name, occupation,profession, notes)



#==============================================================================================================#
 #--------------Inspecting the professions from the notes to spot a mismatch----------------------------------# 
#==============================================================================================================#

#
# Building  profession patterns from the look-up table

# profession_patterns <- profession_lookup&group_involvement&overrides |>
#   group_by(profession) |>
#   summarise(regex = str_c(regex, collapse = "|"), .groups = "drop") |>
#   mutate(regex = str_c("\\b(?:", regex, ")\\b")) |>
#   (\(d) set_names(as.list(d$regex), d$profession))()

# Stack all sources of professions into one table with the same two columns.
# Hand-labelled rows (groups, overrides) have no keywords, so their regex is NA.
all_professions_tbl <- bind_rows(
  profession_lookup |> select(profession, regex),
  group_involvement |> transmute(profession = involvement,          regex = NA_character_),
  overrides         |> transmute(profession = profession_override,  regex = NA_character_)
)

profession_patterns <- all_professions_tbl |>
  group_by(profession) |>
  summarise(regex = str_c(na.omit(regex), collapse = "|"), .groups = "drop") |>
  filter(regex != "") |>   # drop professions with no keywords; an empty pattern would match everywhere
  mutate(regex = str_c("\\b(?:", regex, ")\\b")) |>
  (\(d) set_names(as.list(d$regex), d$profession))()

# show_profession() helper with yellow highlighting
#The header line shows both the category and the profession, to catch mismatch quickly
show_profession <- function(data, prof) {
  pat_p <- profession_patterns[[prof]] |> str_replace_all(" ", "\\\\s+")
  
  data |>
    filter(profession == prof) |>
    mutate(
      wrapped = str_wrap(notes, 200),
      wrapped = str_replace_all(
        wrapped, regex(pat_p, ignore_case = TRUE),
        \(m) bg_yellow(col_black(m))
      ),
      out = str_c(year, " | ", name, " [", occupation, " > ", profession, "]\n",
                  wrapped, "\n")
    ) |>
    pull(out) |>
    writeLines()
}

# Reviewing evrything at once
walk(names(profession_patterns), \(p) {
  cat(cli::rule(left = p), "\n")
  show_profession(poy, p)
})


## Generating Date of birth from lifestime
str(poy$lifetime)

current_year <- as.integer(format(Sys.Date(), "%Y"))

poy <- poy |>
  mutate(
    span = str_match(lifetime, "(\\d{4})\\s*[–—-]\\s*(\\d{4})"),   # "1878–1953"
    born = str_match(lifetime, "[Bb]orn\\s+(\\d{4})"),             # "Born 1937"
    
    dob = coalesce(as.integer(span[, 2]), as.integer(born[, 2])),
    
    status = case_when(
      !is.na(span[, 3]) ~ "Deceased",
      !is.na(born[, 2]) ~ "Alive",
      TRUE              ~ NA_character_
    ),
    
    # death year if deceased, current year if still alive
    dod_live = case_when(
      status == "Deceased" ~ as.integer(span[, 3]),
      status == "Alive"    ~ current_year,
      TRUE                 ~ NA_integer_
    ),
    
    age_when_named  = year - dob,
    lifespan_or_age = dod_live - dob   # age at death, or current age if alive
  ) |>
  select(-span, -born)

# Checking the results
poy |> select(year, name, gender, lifetime, dob,  dod_live, status, age_when_named) |> 
  view()

# Checking the results that failed to purse
poy |> filter(!is.na(lifetime), is.na(dob)) |>
  select(year, name, lifetime)



#===============================================================================================================#
#Exploratory Data Analysis
#===============================================================================================================#

# Counting the total number of people who were less that 30 years when they were mentioned poty
poy |> 
  filter(age_when_named < 30) |> 
  nrow()

# Checking the number of people mentioned when they were more that 40 year of age

poy |> 
  filter(age_when_named < 40) |> 
  summarise(n = n())

summary(poy$age_when_named)
  
# Creating an age category when one was named

age_levels <- c("Under_30", "30_to_39", "40_to_49", "50_to_59",
                "60_to_69", "70_to_79", "above_80")

poy <- poy |> 
  mutate(
    age_cat_when_named = case_when(
      age_when_named <  30 ~ "Under_30",
      age_when_named >= 30 & age_when_named < 40 ~ "30_to_39",
      age_when_named >= 40 & age_when_named < 50 ~ "40_to_49",
      age_when_named >= 50 & age_when_named < 60 ~ "50_to_59",
      age_when_named >= 60 & age_when_named < 70 ~ "60_to_69",
      age_when_named >= 70 & age_when_named < 80 ~ "70_to_79",
      age_when_named >= 80 ~ "above_80"
      
    ),
    age_cat_when_named = factor(age_cat_when_named, levels = age_levels, ordered = TRUE)
  )


# Inspecting the age distribution when the individuals were named
poy |> count(age_cat_when_named) |> 
  mutate(pct = round(100 * n / sum(n), 1))

# a bar plot of age cat
poy |> 
  filter(!is.na(age_cat_when_named)) |> 
ggplot(
  aes(x = fct_rev(fct_infreq(age_cat_when_named))))+
  geom_bar( fill = "steelblue")+
  geom_text(stat = "count", aes(label = after_stat(count)), hjust = -0.2)+
  coord_flip()+
    labs(
      title = "Age of Time Person of the year when named",
      x = "Age group",
      y = "Number of people"
    )+
  theme_minimal()



##################### age distribution ##########################
# age summary statistics
poy |> 
  filter(!is.na(age_when_named)) |> 
  select(age_when_named) |> 
  summary()

# histogram & density plot of age
poy |>
  filter(!is.na(age_when_named)) |>
  ggplot(aes(x = age_when_named)) +
  geom_histogram(aes(y = after_stat(density)),
                 binwidth = 5, boundary = 0,
                 fill = "steelblue", colour = "white", alpha = 0.7) +
  geom_density(colour = "firebrick", linewidth = 1.2) + 
  geom_vline(aes(xintercept = mean(age_when_named)),
             linetype = "dashed", colour = "black") +
  labs(
    title    = "Age of Time Person of the Year when named",
    subtitle = "Dashed line = mean",
    x = "Age (years)", y = "Density"
  ) +
  theme_minimal()


# General Age Distribution
ages <- poy |> filter(!is.na(age_when_named))

# Summary statistics
stats <- ages |>
  summarise(
    min    = min(age_when_named),
    q1     = quantile(age_when_named, 0.25),
    median = median(age_when_named),
    mean   = mean(age_when_named),
    q3     = quantile(age_when_named, 0.75),
    max    = max(age_when_named)
  )

# Labels, alternating above/below the box so they don't overlap
label_df <- stats |>
  pivot_longer(everything(), names_to = "stat", values_to = "value") |>
  mutate(
    label = str_c(str_to_title(stat), "\n", round(value, 1)),
    y     = rep(c(0.6, -0.6), length.out = n())
  )

ggplot(ages, aes(x = age_when_named)) +
  # whiskers with end caps
  stat_boxplot(geom = "errorbar", orientation = "y",
               width = 0.3, linewidth = 0.8, colour = "grey30") +
  geom_boxplot(orientation = "y", fill = "steelblue", alpha = 0.7, width = 0.5,
               outlier.colour = "firebrick", outlier.size = 2.5) +
  # mean as a gold diamond
  geom_point(data = stats, aes(x = mean, y = 0), inherit.aes = FALSE,
             shape = 23, size = 4, fill = "gold", colour = "black") +
  # statistic labels
  geom_text(data = label_df,
            aes(x = value, y = y, label = label, vjust = if_else(y > 0, 0, 1)),
            inherit.aes = FALSE, size = 3.5, lineheight = 0.9) +
  scale_y_continuous(limits = c(-1, 1)) +
  labs(
    title    = "Age of Time Person of the Year when named",
    subtitle = str_c("n = ", nrow(ages), " people  |  gold diamond = mean, red dots = outliers"),
    x = "Age (years)", y = NULL
  ) +
  theme_minimal() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())



############################## Age Distribution by gender ###################################

ages_g <- poy |>
  filter(!is.na(age_when_named), !is.na(gender), gender != "Group, idea or object") |>
  mutate(
    gender = fct_reorder(gender, age_when_named, .fun = median),
    ypos   = as.numeric(gender)
  )

# Summary statistics per group
stats_g <- ages_g |>
  group_by(gender, ypos) |>
  summarise(
    n      = n(),
    min    = min(age_when_named),
    q1     = quantile(age_when_named, 0.25),
    median = median(age_when_named),
    mean   = mean(age_when_named),
    q3     = quantile(age_when_named, 0.75),
    max    = max(age_when_named),
    .groups = "drop"
  )

# Labels: alternate above and below each box so they don't collide
label_df <- stats_g |>
  pivot_longer(c(min, q1, median, mean, q3, max), names_to = "stat", values_to = "value") |>
  mutate(
    above = stat %in% c("min", "median", "q3"),
    y     = ypos + if_else(above, 0.32, -0.32),
    vj    = if_else(above, 0, 1),
    label = str_c(recode(stat, q1 = "Q1", q3 = "Q3", .default = str_to_title(stat)),
                  "\n", round(value, 1))
  )

ggplot(ages_g, aes(x = age_when_named, y = ypos, group = gender)) +
  # whiskers with end caps
  stat_boxplot(geom = "errorbar", orientation = "y",
               width = 0.25, linewidth = 0.8, colour = "grey30") +
  geom_boxplot(orientation = "y", aes(fill = gender), alpha = 0.7, width = 0.5,
               outlier.colour = "firebrick", outlier.size = 2.5, show.legend = FALSE) +
  # mean as a gold diamond
  geom_point(data = stats_g, aes(x = mean, y = ypos), inherit.aes = FALSE,
             shape = 23, size = 4, fill = "gold", colour = "black") +
  # statistic labels
  geom_text(data = label_df, aes(x = value, y = y, label = label, vjust = vj),
            inherit.aes = FALSE, size = 3.2, lineheight = 0.9) +
  scale_y_continuous(
    breaks = stats_g$ypos,
    labels = str_c(stats_g$gender, "\n(n = ", stats_g$n, ")"),
    expand = expansion(add = 0.7)
  ) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Age of Time Person of the Year when named, by gender",
    subtitle = "Gold diamond = mean, red dots = outliers",
    x = "Age (years)", y = NULL
  ) +
  theme_minimal() +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())


# what profession is the oldest person
poy |> 
  filter(age_when_named == 81) |> 
  select(year, name,age_when_named, gender,lifetime, notes, profession) |> 
  print(width = Inf)


# the youngest man profession and recognition
poy |> 
  filter(gender == "Man") |> 
  filter(age_when_named == min(age_when_named)) |> 
  select(name, age_when_named, year, profession,notes) |> 
  print(width = Inf)

# men recognized under 30 years
poy |> 
  filter(gender == "Man") |> 
  filter(age_when_named < 30) |> 
  select(name, age_when_named, year, profession,notes) |> 
  print(width = Inf)


# The youngest woman recognition 
 poy |> 
   filter(gender == "Woman", age_when_named == 16) |> 
   select(year, name,age_when_named, gender,lifetime, notes, profession) |> 
   print(width = Inf)



 # the oldest woman profession and recognition
 
 poy |> 
   filter(gender == "Woman") |> 
   filter(age_when_named == max(age_when_named)) |> 
   select(name, age_when_named, year, profession,notes) |> 
   print(width = Inf)
 
 length(unique(poy$year))
 
 
 

# The distribution of status
poy |> pull(status) |> table(useNA = "ifany")

# adding percentages to it
poy |> count(status) |> 
  mutate(pct = round(100 * n / sum(n), 1))



# Viewing non_missing lifespan
poy |>
  filter(status == "Deceased") |>
  select(lifespan_or_age) |> 
  print(width = Inf, n = 60)

# Checking the mean and median age for the people who were recognized and are already dead
poy |>
  filter(status == "Deceased") |>
  summarise(mean_lifespan = mean(lifespan_or_age), median_lifespan = median(lifespan_or_age))


# Who gets recognized every year?

poy |>
  mutate(decade = floor(year / 10) * 10) |>
  count(decade, occupation) |>
  ggplot(aes(factor(decade), n, fill = occupation)) +
  geom_col(position = "fill") +
  labs(x = "Decade", y = "Share", fill = NULL) +
  theme_minimal()

# Are honorees getting younger or older?

poy |>
  filter(!is.na(age_when_named)) |>
  ggplot(aes(year, age_when_named)) +
  geom_point() + 
  geom_smooth()

 # Who has been named more than once?
poy |>
  filter(gender != "Group, idea or object") |>
  group_by(name) |>
  summarise(
    times      = n(),
    first      = min(year),
    last       = max(year),
    profession = paste(unique(na.omit(profession)), collapse = "; "),
    .groups    = "drop"
  ) |>
  filter(times > 1) |>
  arrange(desc(times))

#  Firsts: when did each category first appear?
poy |>
  filter(!is.na(occupation)) |>
  group_by(occupation) |>
  slice_min(year, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(occupation, year, name) |>
  arrange(year)

# A timeline of categories
poy |>
  filter(!is.na(occupation)) |>
  ggplot(aes(year, occupation, colour = gender)) +
  geom_point(size = 3, alpha = 0.7) +
  labs(x = "Year", y = NULL, colour = NULL) +
  theme_minimal()

# Who wore most hats
poy |>
  filter(!is.na(all_professions)) |>
  mutate(roles = str_count(all_professions, ";") + 1) |>
  slice_max(roles, n = 10) |>
  select(year, name, roles, all_professions)

# Gaps in years between wins
gaps <- poy |>
  filter(gender != "Group, idea or object") |>
  arrange(name, year) |>
  group_by(name) |>
  mutate(gap = year - lag(year)) |>
  ungroup() |>
  filter(!is.na(gap)) |>
  select(name, year, gap)

gaps |> arrange(desc(gap))
summary(gaps$gap)


# ________________Nationality_____________
# 
countries <- tribble(
  ~name, ~country,
  "Charles Lindbergh", "United States",
  "Walter Chrysler", "United States",
  "Owen D. Young", "United States",
  "Mahatma Gandhi", "India",
  "Pierre Laval", "France",
  "Franklin D. Roosevelt", "United States",
  "Hugh S. Johnson", "United States",
  "Haile Selassie", "Ethiopia",
  "Wallis Simpson", "United States",
  "Chiang Kai-shek", "China",
  "Soong Mei-ling", "China",
  "Adolf Hitler", "Germany",
  "Joseph Stalin", "Soviet Union",
  "Winston Churchill", "United Kingdom",
  "George C. Marshall", "United States",
  "Dwight D. Eisenhower", "United States",
  "Harry S. Truman", "United States",
  "James F. Byrnes", "United States",
  "The American fighting-man", "United States",
  "Mohammad Mosaddegh", "Iran",
  "Elizabeth II", "United Kingdom",
  "Konrad Adenauer", "West Germany",
  "John Foster Dulles", "United States",
  "Harlow Curtice", "United States",
  "The Hungarian freedom fighter", "Hungary",
  "Nikita Khrushchev", "Soviet Union",
  "Charles de Gaulle", "France",
  "U.S. Scientists", "United States",
  "John F. Kennedy", "United States",
  "John XXIII", "Italy",
  "Martin Luther King Jr.", "United States",
  "Lyndon B. Johnson", "United States",
  "William Westmoreland", "United States",
  "The Inheritor", "United States",
  "The Apollo 8 astronauts", "United States",
  "The Middle Americans", "United States",
  "Willy Brandt", "West Germany",
  "Richard Nixon", "United States",
  "Henry Kissinger", "United States",
  "John Sirica", "United States",
  "Faisal", "Saudi Arabia",
  "American women", "United States",
  "Jimmy Carter", "United States",
  "Anwar Sadat", "Egypt",
  "Deng Xiaoping", "China",
  "Ruhollah Khomeini", "Iran",
  "Ronald Reagan", "United States",
  "Lech Wałęsa", "Poland",
  "The Computer", "Not applicable",
  "Yuri Andropov", "Soviet Union",
  "Peter Ueberroth", "United States",
  "Corazon Aquino", "Philippines",
  "Mikhail Gorbachev", "Soviet Union",
  "The Endangered Earth", "Not applicable",
  "George H. W. Bush", "United States",
  "Ted Turner", "United States",
  "Bill Clinton", "United States",
  "The Peacemakers", "Multiple",
  "John Paul II", "Poland",
  "Newt Gingrich", "United States",
  "David Ho", "United States",
  "Andrew Grove", "United States",
  "Ken Starr", "United States",
  "Jeff Bezos", "United States",
  "George W. Bush", "United States",
  "Rudy Giuliani", "United States",
  "The Whistleblowers", "United States",
  "The American soldier", "United States",
  "The Good Samaritans", "Multiple",
  "You", "Not applicable",
  "Vladimir Putin", "Russia",
  "Barack Obama", "United States",
  "Ben Bernanke", "United States",
  "Mark Zuckerberg", "United States",
  "The Protester", "Multiple",
  "Francis", "Argentina",
  "Ebola fighters", "Multiple",
  "Angela Merkel", "Germany",
  "Donald Trump", "United States",
  "The Silence Breakers", "United States",
  "The Guardians", "Multiple",
  "Greta Thunberg", "Sweden",
  "Joe Biden", "United States",
  "Kamala Harris", "United States",
  "Elon Musk", "United States",
  "Volodymyr Zelenskyy", "Ukraine",
  "The Spirit of Ukraine", "Ukraine",
  "Taylor Swift", "United States",
  "The Architects of AI", "United States",
  "Dario Amodei", "United States"
)

poy <- poy |>
  left_join(countries, by = "name")

poy |> filter(is.na(country))   # should return no rows
poy |> count(country, sort = TRUE)


poy |>
  mutate(decade = floor(year / 10) * 10,
         origin = if_else(country == "United States", "US", "Non-US")) |>
  count(decade, origin) |>
  ggplot(aes(factor(decade), n, fill = origin)) +
  geom_col(position = "fill") +
  labs(x = "Decade", y = "Share", fill = NULL)

# The distribution of people mentioned by country
poy |> 
  filter(!is.na(country)) |> 
  ggplot(
    aes(x = fct_rev(fct_infreq(country))))+
  geom_bar( fill = "steelblue")+
  geom_text(stat = "count", aes(label = after_stat(count)), hjust = -0.2)+
  coord_flip()+
  labs(
    title = "Age of Time Person of the year when named",
    x = "Age group",
    y = "Number of people"
  )+
  theme_minimal()



model_data <- poy |>
  filter(gender %in% c("Man", "Woman")) |>
  mutate(woman = as.integer(gender == "Woman"),
         decade_num = (year - min(year)) / 10)

fit <- glm(woman ~ decade_num, family = binomial, data = model_data)
summary(fit)
exp(cbind(OR = coef(fit), confint(fit)))


saveRDS(poy, "C:/Users/user/Documents/Tidytuesday/tidytuesday/poty/poy.rds")

