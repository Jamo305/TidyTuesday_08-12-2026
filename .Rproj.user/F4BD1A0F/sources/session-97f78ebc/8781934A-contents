# Using R
# Option 1: tidytuesdayR R package 
##install.packages("tidytuesdayR")
# install.packages("usmap")
 
#loading libraries
library(tidytuesdayR)
library(tidyverse)
library(usmap)
library(scales)

tuesdata <- tidytuesdayR::tt_load('2026-12-08')
## OR
tuesdata <- tidytuesdayR::tt_load(2026, week = 49)

shelter_lifesaving <- tuesdata$shelter_lifesaving

# Option 2: Read directly from GitHub

shelter_lifesaving <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/shelter_lifesaving.csv')

# checking the structure of the data
str(shelter_lifesaving)

# summary
summary(shelter_lifesaving)

# a glimpse of the columns in the dataset
colnames(shelter_lifesaving)

# counting the total number of ranks in the data
length(unique(shelter_lifesaving$rank))

# a checking the different states 
unique(shelter_lifesaving$state)

# the total counts of the unique states
length(unique(shelter_lifesaving$state))

# Counting the gaps in the bounds to  confirm the share of us gap percentage
shelter_lifesaving %>%
      mutate(has_lt = str_detect(share_of_us_gap_pct, "<")) %>%
      count(gap_is_upper_bound, has_lt)

# --------------Data Cleaning------------------

shelter_lifesaving<- shelter_lifesaving %>%
  mutate(
    # "<0.1" style entries: flag them, strip the "<", then use half the limit
    below_limit = str_detect(share_of_us_gap_pct, "^\\s*<"),
    share_num   = as.numeric(str_remove(share_of_us_gap_pct, "^\\s*<")),
    share_num   = if_else(below_limit, share_num / 2, share_num),
    
    # share calculated from the numeric gap (used as a cross-check)
    share_calc  = round(gap / sum(gap, na.rm = TRUE) * 100,2),
    
    # make save_rate a percentage whether it is stored as 0-1 or 0-100
    save_num = readr::parse_number(as.character(save_rate)),
    save_pct = if (max(save_num, na.rm = TRUE) <= 1) save_num * 100 else save_num  )

# Cross-checking reported share vs calculated share (should be close)
shelter_lifesaving %>%
  filter(!below_limit) %>%
  summarise(max_abs_diff = max(abs(share_num - share_calc), na.rm = TRUE)) %>%
  print()

# Checking any rows that failed to convert?
shelter_lifesaving %>% filter(is.na(share_num)) %>% select(state, share_of_us_gap_pct) %>% print()


# ----  Pareto chart: where is the gap concentrated? -------------------------
pareto <- shelter_lifesaving %>%
  arrange(desc(gap)) %>%
  mutate(
    cum_share = cumsum(gap) / sum(gap, na.rm = TRUE) * 100,
    state = fct_inorder(state)
  ) %>%
  slice_head(n = 12)

p_pareto <- ggplot(pareto, aes(x = state)) +
  geom_col(aes(y = gap), fill = "#2a6f97") +
  geom_line(aes(y = cum_share / 100 * max(gap), group = 1), colour = "#d1495b", linewidth = 1) +
  geom_point(aes(y = cum_share / 100 * max(gap)), colour = "#d1495b") +
  scale_y_continuous(
    name = "Additional pets to save (gap)",
    labels = comma,
    sec.axis = sec_axis(~ . / max(pareto$gap) * 100, name = "Cumulative share of US gap (%)")
  ) +
  labs(
    title = "A few states account for most of the US shelter lifesaving gap",
    subtitle = "Top 12 states by additional pets that must be saved to reach a 90% save rate",
    x = NULL,
    caption = "Source: Best Friends Animal Society 2025 rankings via TidyTuesday"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("pareto_gap.png", p_pareto, width = 9, height = 5.5, dpi = 300, bg = "white")


# ----  Per-capita map -------------------------------------------------------
pop_col <- tail(grep("^pop_", names(statepop), value = TRUE), 1)   # latest population column

map_data <- shelter_lifesaving %>%
  left_join(statepop %>% select(full, pop = all_of(pop_col)), by = c("state" = "full")) %>%
  mutate(gap_per_1000 = gap / pop * 1000)

# States that did not match 
map_data %>% filter(is.na(pop)) %>% select(state) %>% print()

p_map <- plot_usmap(data = map_data, values = "gap_per_1000", regions = "states") +
  scale_fill_viridis_c(
    option = "magma", direction = -1, name = "Pets to save\nper 1,000 people",
    na.value = "grey85"
  ) +
  labs(
    title = "Shelter lifesaving gap relative to population, 2025",
    subtitle = "Raw counts mostly reflect state size; per-capita shows where the burden is heaviest",
    caption = "Source: Best Friends Animal Society 2025 rankings via TidyTuesday; US Census population"
  ) +
  theme(legend.position = "right")

ggsave("gap_per_capita_map.png", p_map, width = 9, height = 5.5, dpi = 300, bg = "white")

# ----  No-kill states vs the rest ------------------------------------------
p_nokill <- ggplot(shelter_lifesaving, aes(x = save_pct, y = gap, colour = no_kill_statewide)) +
  geom_point(aes(shape = gap_is_upper_bound), size = 3, alpha = 0.85) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                     labels = c("Exact gap", "Gap is an upper bound"), name = NULL) +
  scale_colour_manual(values = c(`TRUE` = "#2a9d8f", `FALSE` = "#6c757d"),
                      labels = c("Not no-kill", "No-kill statewide"), name = NULL) +
  scale_y_continuous(labels = comma) +
  ggrepel::geom_text_repel(
    data = ~ filter(.x, gap >= quantile(gap, 0.9, na.rm = TRUE) | no_kill_statewide),
    aes(label = state), size = 3, show.legend = FALSE
  ) +
  labs(
    title = "Save rate and the size of the no-kill gap",
    x = "Save rate (%)", y = "Additional pets to save (gap)",
    caption = "Hollow points: gap reported only as an upper bound"
  ) +
  theme_minimal(base_size = 12)

ggsave("nokill_scatter.png", p_nokill, width = 9, height = 5.5, dpi = 300, bg = "white")

# ----  Simple descriptive statistics ----------------------------------------
shelter_lifesaving %>%
  group_by(no_kill_statewide) %>%
  summarise(states = n(), median_save_pct = median(save_pct, na.rm = TRUE),
            total_gap = sum(gap, na.rm = TRUE))

# Rank correlation between save rate and per-capita gap (descriptive only, n ~ 51)
cor.test(map_data$save_pct, map_data$gap_per_1000, method = "spearman", exact = FALSE)

