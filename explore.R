library(tidyverse)
library(ggplot2)

# ---- load and inspect data ----
inst_data <- read_csv('dashboard/data/institutions_cleaned.csv')
programs_data <- read_csv('dashboard/data/programs_cleaned.csv',
                          col_types = cols(CIPCODE = col_character()))

glimpse(inst_data)
glimpse(programs_data)

# ---- plot 1 ----
ggplot(inst_data, aes(x = GRAD_DEBT_MDN, y = MD_EARN_WNE_P10, color = school_type)) + 
  geom_point(alpha = 0.2) + 
  labs(
    title = 'Earnings vs Debt By School Type',
    x = 'Debt ($)',
    y = 'Earnings ($)',
    color = 'School Types'
  )

count(inst_data, GRAD_DEBT_MDN, sort=TRUE)

# ---- plot 2 ----
inst_filtered_degree <- inst_data |>
  filter(!degree_awarded %in% c('Graduate Only', 'Not Classified'))

ggplot(inst_filtered_degree, aes(x = factor(degree_awarded, levels = c('Certificate',  "Associate's", "Bachelor's")), 
                          y = debt_vs_earning, fill = school_type)) +
  geom_boxplot() +
  labs(
    title = 'Payoff Ratio By Degree Level and School Type',
    x = 'Degree Levels',
    y = 'Debt:Earning Ratio',
    fill = 'School Type'
  )

inst_new_data <- inst_data |>
  group_by(degree_awarded, school_type) |>
  summarize(median_ratio = median(debt_vs_earning), n = n())

inst_new_data

# ---- plot 3 ----
tb <- programs_data |>
  filter(CREDDESC == "Bachelor's Degree") |>
  group_by(CIPDESC) |>
  summarize(median_earn = median(EARN_MDN_1YR), n_schools = n()) |>
  filter(n_schools >= 30)

nrow(tb)

bottom_ten <- tb |>
  arrange(median_earn) |>
  head(10) |>
  mutate(group = 'Lowest earnings')

top_ten <- tb |>
  arrange(desc(median_earn)) |>
  head(10) |>
  mutate(group = 'Highest earnings')

bottom_ten
top_ten

combined <- bind_rows(top_ten, bottom_ten)

ggplot(combined, aes(x = reorder(CIPDESC, median_earn), 
                     y = median_earn,
                     fill = group)) +
  geom_col() +
  coord_flip() + 
  labs(
    title = "Highest and Lowest Earning Bachelor's Fields",
    x = NULL,
    y = 'Median Earnings ($)',
    fill = NULL
  )
  

