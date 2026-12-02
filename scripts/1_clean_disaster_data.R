# Load packages
library(tidyverse)

# Load data
data <- read_csv(file = "data/raw/Fishery Resource Disaster Determinations - Editted Sheet.csv")

annual_summaries <- data |> 
  mutate(year = year(date_requested)) |> 
  group_by(year) |> 
  summarize(n = n_distinct(identification_number),
            costs = sum())

ggplot(data = annual_summaries,
       aes(x = year, y = n)) +
  geom_col()

###Summarize request number; segment each region to show most freuqent 
region_summaries <- data |>
  group_by(region) |>
  summarize(n = n_distinct(identification_number),
            costs = sum())

ggplot(data = region_summaries,
       aes(x = region, y = n)) +
  geom_col() +
  coord_flip() +
  labs(x = "Region", y = "Number of requests")


## Summaries by disaster type 
####Summarize the diaster types further down into a new column called disaster_cause_group
  disaster_summaries <- data|>
  group_by(disaster_cause) |> 
  summarize(n = n_distinct(identification_number))


ggplot(data = disaster_summaries,
       aes(x = disaster_cause, y=n)) +
  geom_col() +
  coord_flip() +
  labs(x = "Disaster cause", y = "Number of requests")

###summarizing fishery type
fishery_type_summaries <- data |>
  group_by(fishery_type) |>
  summarize(n = n_distinct(identification_number))

ggplot(data = fishery_type_summaries,
       aes(x = fishery_type, y = n)) +
  geom_col() +
  labs(x = "Fishery type", y = "Number of requests")

###type of species and amount of different disaster types affecting them 
fishery_type_summaries <- data |>
  group_by(fishery_type) |>
  summarize(n = n_distinct(disaster_cause))

ggplot(data = fishery_type_summaries,
       aes(x = fishery_type, y = n)) +
  geom_col() +
  labs(x = "Fishery type", y = "Number of Distinct Disaster Types")

###Distinct disaster causes in each region
region_summaries <- data |>
  group_by(region) |>
  summarize(n = n_distinct(disaster_cause))

ggplot(data = region_summaries,
       aes(x = region, y = n)) +
  geom_col() +
  labs(x = "Region", y = "Number of Distinct Disaster Types")



##Number of requests made vs determinations granted/pending/rejected per speciees type
determination_decision_summaries <- data |>
  group_by(fishery_type, determination) |>
  mutate(determination = replace_na(determination, "Pending")) |>
  summarize(n = n_distinct(identification_number))

ggplot(data = determination_decision_summaries,
       aes(x = fct_reorder(fishery_type, n, sum), y = n, fill = determination)) +
  geom_col() +
  scale_fill_manual(values = c("Approved" = "blue", "Denied" = "purple", "Withdrawn" = "lightblue", "Pending"="pink")) +
  labs(x = "Fishery type", y = "Number of Requests", fill="Determination")

##Number of requests made vs determinations granted/pending/rejected per region 
  determination_decision_summaries <- data |>
  group_by(region, determination) |>
    mutate(determination = replace_na(determination, "Pending")) |>
  summarize(n = n_distinct(identification_number))

ggplot(data = determination_decision_summaries,
  aes(x = fct_reorder(region, n, sum), y = n, fill = determination)) +
  geom_col() +
  scale_fill_manual(values = c("Approved" = "blue", "Denied" = "purple", "Withdrawn" = "lightblue", "Pending"="pink")) +
  labs(x = "Region", y = "Number of Requests", fill="Determination")


##Number of each type of disaster cause in each region 
disaster_cause_summaries <- data |>
  group_by(region, disaster_cause) |>
  summarize(n = n_distinct(identification_number))

ggplot(data = disaster_cause_summaries,
       aes(x = fct_reorder(region, n, sum), y = n, fill = disaster_cause)) +
  geom_col() +
  labs(x = "Region", y = "Number of Requests", fill="Disaster Cause")

