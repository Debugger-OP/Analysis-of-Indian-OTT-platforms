
library(ggplot2)
library(readr)
library(lubridate)
library(stringr)


netflix <- read_csv("netflix_titles.csv")
prime <- read_csv("amazon_prime_titles.csv")

# Add Platform Column
netflix$platform <- "Netflix"
prime$platform <- "Amazon Prime"

# Merge Both
ott <- rbind(netflix, prime)

# Filter Only Indian Content
ott_india <- ott %>% filter(country == "India")

# View Data
head(ott_india)

ott_india %>%
  count(platform) %>%
  ggplot(aes(x=platform, y=n, fill=platform)) +
  geom_bar(stat="identity") +
  labs(title="Indian Content Count by Platform", y="No. of Shows/Movies")


ott_india %>%
  separate_rows(listed_in, sep=", ") %>%
  count(listed_in, sort=TRUE) %>%
  top_n(10) %>%
  ggplot(aes(x=reorder(listed_in, n), y=n)) +
  geom_col(fill="orange") +
  coord_flip() +
  labs(title="Top 10 Genres in Indian OTT", x="Genre", y="Count")

ott_india %>%
  filter(!is.na(release_year)) %>%
  count(release_year) %>%
  ggplot(aes(x=release_year, y=n)) +
  geom_line(color="blue", size=1) +
  geom_point() +
  labs(title="Indian Content Growth Over Years", x="Year", y="Count")


ott_india %>%
  count(type) %>%
  ggplot(aes(x=type, y=n, fill=type)) +
  geom_bar(stat="identity") +
  labs(title="Movies vs TV Shows in India")

ott_india %>%
  separate_rows(listed_in, sep=", ") %>%
  count(platform, listed_in) %>%
  top_n(15) %>%
  ggplot(aes(x=reorder(listed_in, n), y=n, fill=platform)) +
  geom_col() +
  coord_flip() +
  labs(title="Platform-wise Popular Genres", x="Genre", y="Count")
