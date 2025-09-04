library(tidyverse)
library(dplyr)
library(gganimate)
library(gifski)
library(wesanderson)


#home port data
hp <- read.csv('./data/home port.csv')
head(hp)
summary(hp)
structure(hp)
unique(hp$Species.Code)
unique(hp$Home.Port.Code)

# Drop Labrador ports
ports_to_drop <- c("Makkovik", "Black Tickle", "Square Islands", 
                   "Williams Harbour", "St. Lewis", "Red Bay", 
                   "Capstan Island", "L'Anse Au Loup", "Forteau")

# Filter out the rows for these ports
hp <- hp %>%
  filter(!(Home.Port %in% ports_to_drop)) %>%
  filter(Landing.Year < 2024)


#plot data for home fishers
p <- ggplot(hp, aes(x = Landing.Year, y = Home.Fishers, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p
  
#plot data for home vessels
p <- ggplot(hp, aes(x = Landing.Year, y = Home.Vessels, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p

#plot data for home vessels
p <- ggplot(hp, aes(x = Landing.Year, y = Home.Vessels, group = Species.Name)) + 
  geom_point(aes(colour=Species.Name)) +
  theme_bw()
p

#plot data for home fishers
p <- ggplot(hp, aes(x = Landing.Year, y = Home.Fishers, group = Species.Name)) + 
  geom_point(aes(colour=Species.Name)) +
  theme_bw()
p


#filter out ports that have no records

hp_no_zeros <- hp %>%
  filter(!(Home.Fishers == 0 & Home.Vessels == 0))


# 1. Identify ports that have a nonzero sum of fishers AND vessels
ports_with_any_activity <- hp %>%
  group_by(Home.Port) %>%
  summarise(
    total_fishers = sum(Home.Fishers, na.rm = TRUE),
    total_vessels = sum(Home.Vessels, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Keep only ports that have at least some fishers AND some vessels
  filter(total_fishers > 0 & total_vessels > 0)

# 2. Filter the main dataset to keep only those ports
hp_filtered <- hp %>%
  filter(Home.Port %in% ports_with_any_activity$Home.Port) 


#plot data for home fishers
p <- ggplot(hp_filtered, aes(x = Landing.Year, y = Home.Fishers, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p

#plot data for home vessels
p <- ggplot(hp_filtered, aes(x = Landing.Year, y = Home.Vessels, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p


# summarize total fishers by year
fishers_by_year <- hp_filtered %>%
  group_by(Landing.Year) %>%
  summarise(total_fishers = sum(Home.Fishers, na.rm = TRUE)) %>%
  ungroup()

head(fishers_by_year)

# line plot
a <- ggplot(fishers_by_year, aes(x = Landing.Year, y = total_fishers)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Fishers",
  ) +
  theme_bw() +
  ylim(0, 5800) +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())   # remove minor gridlines

a

ggsave("plots/total fishers by year.jpg", dpi=300, width = 40, height = 40, units = "cm")




# summarize total vessels by year
vessels_by_year <- hp_filtered %>%
  group_by(Landing.Year) %>%
  summarise(total_vessels = sum(Home.Vessels, na.rm = TRUE)) %>%
  ungroup()

head(vessels_by_year)

# line plot
b <- ggplot(vessels_by_year, aes(x = Landing.Year, y = total_vessels)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Vessels",
  ) +
  theme_bw() +
  ylim(0, 6500) +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())   # remove minor gridlines

b

ggsave("plots/total vessels by year.jpg", dpi=300, width = 40, height = 40, units = "cm")





#filter ports that don't have at least 10 observations

# 1. Identify ports that have at least 10 observations
ports_at_least_10 <- hp %>%
  group_by(Home.Port) %>%
  summarise(n_obs = n(), .groups = "drop") %>%
  filter(n_obs >= 10)

# 2. Filter the main dataset
hp_filtered10 <- hp %>%
  filter(Home.Port %in% ports_at_least_10$Home.Port)


#plot data for home fishers
p <- ggplot(hp_filtered10, aes(x = Landing.Year, y = Home.Fishers, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p

#plot data for home vessels
p <- ggplot(hp_filtered10, aes(x = Landing.Year, y = Home.Vessels, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  labs(
    x = "Year",
    y = "Number of Vessels",
    colour = "Species") +
  theme_bw() +
  facet_wrap(vars(Home.Port)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA)) +
  theme(axis.text.x = element_text(angle = 300)) +
  guides(colour = guide_legend(ncol = 1)) 
p

ggsave("plots/Home vessels by port filtered 10.jpg", dpi=300, width = 40, height = 40, units = "cm")




# summarize total ports by year
ports_by_year <- hp_filtered %>%
  group_by(Landing.Year) %>%
  summarise(total_ports = n_distinct(Home.Port, na.rm = TRUE)) %>%
  ungroup()

# line plot
c <- ggplot(ports_by_year, aes(x = Landing.Year, y = total_ports)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Ports",
  ) +
  theme_bw() +
  ylim(0, 170) +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())   # remove minor gridlines

c

ggsave("plots/total ports by year.jpg", dpi=300, width = 40, height = 40, units = "cm")






# Count how many *distinct* species are being fished in each port per year
hp_port_year_species <- hp_filtered %>%
  group_by(Landing.Year, Home.Port) %>%
  filter(Landing.Year < 2024) %>%
  summarise(
    num_species = n_distinct(Species.Name),
    .groups = "drop"
  )


# Summarize by year: average number of species across ports
hp_avg_species_year <- hp_port_year_species %>%
  group_by(Landing.Year) %>%
  summarise(
    avg_num_species = mean(num_species),
    .groups = "drop"
  )

# Plot
d <- ggplot(hp_avg_species_year, aes(x = Landing.Year, y = avg_num_species)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Average Number of Species"
  ) +
  theme_bw() +
  ylim(0, 2.6) +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())   # remove minor gridlines

d


ggsave("plots/Average Number of Distinct Species Fished per Port by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")




# Count how many *distinct* species are being fished in each port per year
hp_port_year_species25 <- hp_filtered25 %>%
  group_by(Landing.Year, Home.Port) %>%
  filter(Landing.Year < 2024) %>%
  summarise(
    num_species = n_distinct(Species.Name),
    .groups = "drop"
  )


# Summarize by year: average number of species across ports
hp_avg_species_year25 <- hp_port_year_species25 %>%
  group_by(Landing.Year) %>%
  summarise(
    avg_num_species = mean(num_species),
    .groups = "drop"
  )

# Plot
ggplot(hp_avg_species_year25, aes(x = Landing.Year, y = avg_num_species)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Average Distinct Species"
  ) +
  theme_bw()
ggsave("plots/Average Number of Distinct Species Fished per Port by Year Top 25.jpg", dpi=300, width = 15, height = 15, units = "cm")



###  MULTIPLOT  ###


library(patchwork)

# arrange 3 rows x 3 columns
(a | b | c) /
  (d | e | f) +
  plot_annotation(tag_levels = 'A')  # adds A, B, C, D


ggsave("plots/Figure 3i.jpg", dpi=300, width = 25, height = 15, units = "cm")



###  TOP 25 PORTS BY VESSELS  ###

#filter top 25 ports by vessel number over entire time series

# 1. Compute the total number of vessels per port
ports_by_vessels <- hp %>%
  group_by(Home.Port) %>%
  summarise(total_vessels = sum(Home.Vessels, na.rm = TRUE), .groups = "drop")

# 2. Sort the ports in descending order by total vessels
ports_by_vessels <- ports_by_vessels %>%
  arrange(desc(total_vessels))

# 3. Select the top 25 ports
ports_top_25 <- ports_by_vessels %>%
  slice_head(n = 25)
#export as csv
write.csv(ports_top_25, "ports_top_25.csv", row.names = FALSE)

# 4. Filter the main dataset to keep only rows from these top 25 ports
hp_filtered25 <- hp %>%
  filter(Home.Port %in% ports_top_25$Home.Port)


p <- ggplot(hp_filtered25, aes(x = Landing.Year, y = Home.Vessels, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  labs(
    x = "Year",
    y = "Number of Vessels",
    colour = "Species") +
  theme_bw() +
  facet_wrap(vars(Home.Port)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA)) +
  theme(axis.text.x = element_text(angle = 300)) +
  guides(colour = guide_legend(ncol = 1)) 
p

ggsave("plots/Home vessels by port filtered top 25.jpg", dpi=300, width = 25, height = 25, units = "cm")




#plot data for home fishers
p <- ggplot(hp_filtered25, aes(x = Landing.Year, y = Home.Fishers, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p

#plot data for home vessels
p <- ggplot(hp_filtered25, aes(x = Landing.Year, y = Home.Vessels, group = Species.Name)) + 
  geom_line(aes(colour=Species.Name)) +
  theme_bw() +
  facet_wrap(vars(Home.Port))
p


###  NUMBER OF SPECIES CAUGHT BY PORT FOR TOP 25 PORTS  ###


# Count how many *distinct* species are being fished in each port per year
hp_port_year_species25 <- hp_filtered25 %>%
  group_by(Landing.Year, Home.Port) %>%
  filter(Landing.Year < 2024) %>%
  summarise(
    num_species = n_distinct(Species.Name),
    .groups = "drop"
  )


# Summarize by year: average number of species across ports
hp_avg_species_year25 <- hp_port_year_species25 %>%
  group_by(Landing.Year) %>%
  summarise(
    avg_num_species = mean(num_species),
    .groups = "drop"
  )

# Plot
ggplot(hp_avg_species_year25, aes(x = Landing.Year, y = avg_num_species)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Average Distinct Species"
  ) +
  theme_bw()
ggsave("plots/Average Number of Distinct Species Fished per Port by Year Top 25.jpg", dpi=300, width = 15, height = 15, units = "cm")





#calculate the number of home ports through time

# Summarize mean (or total) fishers & vessels by landing year
year_summary <- hp %>%
  group_by(Landing.Year) %>%
  summarise(
    mean_fishers = mean(Home.Fishers),
    sum_fishers  = sum(Home.Fishers),
    mean_vessels = mean(Home.Vessels),
    sum_vessels  = sum(Home.Vessels),
    .groups = "drop"
  )

head(year_summary)



port_summary <- hp %>%
  group_by(Home.Port) %>%
  summarise(
    mean_fishers = mean(Home.Fishers),
    sum_fishers  = sum(Home.Fishers),
    mean_vessels = mean(Home.Vessels),
    sum_vessels  = sum(Home.Vessels),
    .groups = "drop"
  )

head(port_summary)


species_summary <- hp %>%
  group_by(Species.Code, Species.Name) %>%
  summarise(
    mean_fishers = mean(Home.Fishers),
    sum_fishers  = sum(Home.Fishers),
    .groups = "drop"
  )

head(species_summary)


ggplot(year_summary, aes(x = Landing.Year, y = sum_fishers)) +
  geom_line() +
  labs(
       x = "Year",
       y = "Total Fishers") +
  theme_bw()
ggsave("plots/Total fishers per year.jpg", dpi=300, width = 15, height = 15, units = "cm")



###  NUMBER OF FISHERS BY YEAR  ###


# 1. Summarize data by year and port
hp_port_year <- hp %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    TotalFishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Create a line plot of total fishers over time, faceted by port
ggplot(hp_port_year, aes(x = Landing.Year, y = TotalFishers)) +
  geom_line() +
  theme_bw() +
  facet_wrap(~ Home.Port) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA)) +
  theme(axis.text.x = element_text(angle = 300)) +
  labs(
    x = "Year",
    y = "Total Fishers"
  ) 

ggsave("plots/Total fishers per year by port.jpg", dpi=300, width = 40, height = 40, units = "cm")





###  TOTAL NUMBER OF FISHERS PER YEAR IN TOP 25 BIGGEST PORTS  ###



year_summary25 <- hp_filtered25 %>%
  group_by(Landing.Year) %>%
  summarise(
    mean_fishers = mean(Home.Fishers),
    sum_fishers  = sum(Home.Fishers),
    mean_vessels = mean(Home.Vessels),
    sum_vessels  = sum(Home.Vessels),
    .groups = "drop"
  )

head(year_summary25)



port_summary25 <- hp_filtered25 %>%
  group_by(Home.Port) %>%
  summarise(
    mean_fishers = mean(Home.Fishers),
    sum_fishers  = sum(Home.Fishers),
    mean_vessels = mean(Home.Vessels),
    sum_vessels  = sum(Home.Vessels),
    .groups = "drop"
  )

head(port_summary25)


species_summary25 <- hp_filtered25 %>%
  group_by(Species.Code, Species.Name) %>%
  summarise(
    mean_fishers = mean(Home.Fishers),
    sum_fishers  = sum(Home.Fishers),
    .groups = "drop"
  )

head(species_summary25)



ggplot(year_summary25, aes(x = Landing.Year, y = sum_fishers)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Total Fishers") +
  theme_bw()
ggsave("plots/Total fishers per year top 25.jpg", dpi=300, width = 15, height = 15, units = "cm")





###  NUMBER OF FISHERS BY YEAR BY PORT  ###


# 1. Summarize data by year and port
hp_port_year <- hp %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    TotalFishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Create a line plot of total fishers over time, faceted by port
ggplot(hp_port_year, aes(x = Landing.Year, y = TotalFishers)) +
  geom_line() +
  theme_bw() +
  facet_wrap(~ Home.Port) +
  labs(
    x = "Year",
    y = "Total Fishers"
  ) 

ggsave("plots/Total fishers per year by port.jpg", dpi=300, width = 40, height = 40, units = "cm")



###  NUMBER OF PORTS FISHING THROUGH TIME  ###


# 1. Sum Home.Fishers per port-year
hp_port_year <- hp %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    total_fishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 2. For each year, count how many ports have >= 1 fisher
port_count_by_year <- hp_port_year %>%
  filter(total_fishers >= 1) %>%
  filter(Landing.Year < 2024) %>%
  group_by(Landing.Year) %>%
  summarise(
    n_ports_with_fishers = n(),
    .groups = "drop"
  )

# 3. Plot number of ports (with >=1 fisher) over time
ggplot(port_count_by_year, aes(x = Landing.Year, y = n_ports_with_fishers)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw()
ggsave("plots/Number of Ports With at Least 1 Fisher by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")



### NUMBER OF PORTS FISHING EACH SPECIES  ###


# 1. Count the number of distinct ports fishing each species in each year
hp_species_year <- hp %>%
  group_by(Landing.Year, Species.Name) %>%
  summarise(
    num_ports = n_distinct(Home.Port),  # how many different ports fished this species
    .groups = "drop"
  )

# 2a. Option A: Facet by species for separate subplots
ggplot(hp_species_year, aes(x = Landing.Year, y = num_ports)) +
  geom_line() +
  facet_wrap(~ Species.Name, scales = "free_y") +
  labs(
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw() + 
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA)) +
  theme(axis.text.x = element_text(angle = 300))


ggsave("plots/Number of Ports Fishing each Species by Year.jpg", dpi=300, width = 30, height = 30, units = "cm")


# 2b. Option B: Single plot with each species in a different color 
ggplot(hp_species_year, aes(x = Landing.Year, y = num_ports, color = Species.Name)) +
  geom_line() +
  labs(
    title = "Number of Ports Fishing Each Species Through Time",
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw()





###  NUMBER OF FISHERS CATCHING SNOW CRAB  ###


# 1. Filter for snow crab only (adjust the string as needed)
hp_snowcrab <- hp %>%
  filter(Species.Name == "Crab, Queen/Snow" | Species.Name == "Snow crab")

# 2. Summarize data by year and port, summing fishers
hp_snowcrab_port_year <- hp_snowcrab %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    total_fishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 3. For each year, count how many ports had at least one fisher catching snow crab
port_count_snowcrab_year <- hp_snowcrab_port_year %>%
  filter(total_fishers >= 1) %>%
  filter(Landing.Year < 2024) %>%
  group_by(Landing.Year) %>%
  summarise(
    n_ports_snowcrab = n(),
    .groups = "drop"
  )

# 4. Plot the number of ports with snow crab fishers per year
ggplot(port_count_snowcrab_year, aes(x = Landing.Year, y = n_ports_snowcrab)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw()
ggsave("plots/Number of Ports With at Least 1 Snow Crab Fisher by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")




###  NUMBER OF FISHERS CATCHING COD  ###


# 1. Filter for cod only (adjust the string as needed)
hp_cod <- hp %>%
  filter(Species.Name == "Cod, Atlantic")

# 2. Summarize data by year and port, summing fishers
hp_cod_port_year <- hp_cod %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    total_fishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 3. For each year, count how many ports had at least one fisher catching cod
port_count_cod_year <- hp_cod_port_year %>%
  filter(total_fishers >= 1) %>%
  filter(Landing.Year < 2024) %>%
  group_by(Landing.Year) %>%
  summarise(
    n_ports_cod = n(),
    .groups = "drop"
  )

# 4. Plot the number of ports with cod fishers per year
ggplot(port_count_cod_year, aes(x = Landing.Year, y = n_ports_cod)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw()
ggsave("plots/Number of Ports With at Least 1 Cod Fisher by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")





###  NUMBER OF FISHERS CATCHING LOBSTER  ###


# 1. Filter for lobster only (adjust the string as needed)
hp_lobster <- hp %>%
  filter(Species.Name == "Lobster")

# 2. Summarize data by year and port, summing fishers
hp_lobster_port_year <- hp_lobster %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    total_fishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 3. For each year, count how many ports had at least one fisher catching lobster
port_count_lobster_year <- hp_lobster_port_year %>%
  filter(total_fishers >= 1) %>%
  filter(Landing.Year < 2024) %>%
  group_by(Landing.Year) %>%
  summarise(
    n_ports_lobster = n(),
    .groups = "drop"
  )

# 4. Plot the number of ports with lobster fishers per year
ggplot(port_count_lobster_year, aes(x = Landing.Year, y = n_ports_lobster)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw()
ggsave("plots/Number of Ports With at Least 1 Lobster Fisher by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")



###  NUMBER OF FISHERS CATCHING SHRIMP  ###


# 1. Filter for shrimp only (adjust the string as needed)
hp_shrimp <- hp %>%
  filter(Species.Name == "Shrimp, Pandalus Borealis")

# 2. Summarize data by year and port, summing fishers
hp_shrimp_port_year <- hp_shrimp %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    total_fishers = sum(Home.Fishers, na.rm = TRUE),
    .groups = "drop"
  )

# 3. For each year, count how many ports had at least one fisher catching shrimp
port_count_shrimp_year <- hp_shrimp_port_year %>%
  filter(total_fishers >= 1) %>%
  filter(Landing.Year < 2024) %>%
  group_by(Landing.Year) %>%
  summarise(
    n_ports_shrimp = n(),
    .groups = "drop"
  )

# 4. Plot the number of ports with shrimp fishers per year
ggplot(port_count_shrimp_year, aes(x = Landing.Year, y = n_ports_shrimp)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Number of Ports"
  ) +
  theme_bw()
ggsave("plots/Number of Ports With at Least 1 Shrimp Fisher by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")







# Count how many *distinct* species are being fished in each port per year
hp_port_year_species <- hp %>%
  group_by(Landing.Year, Home.Port) %>%
  filter(Landing.Year < 2024) %>%
  summarise(
    num_species = n_distinct(Species.Name),
    .groups = "drop"
  )


# Summarize by year: average number of species across ports
hp_avg_species_year <- hp_port_year_species %>%
  group_by(Landing.Year) %>%
  summarise(
    avg_num_species = mean(num_species),
    .groups = "drop"
  )

# Plot
ggplot(hp_avg_species_year, aes(x = Landing.Year, y = avg_num_species)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Average Distinct Species"
  ) +
  theme_bw()
ggsave("plots/Average Number of Distinct Species Fished per Port by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")





# Count how many species are being fished in each port per year
hp_port_year_species <- hp %>%
  group_by(Landing.Year, Home.Port) %>%
  filter(Landing.Year < 2024) %>%
  summarise(
    num_species = n(Species.Name),
    .groups = "drop"
  )


# Summarize by year: average number of species across ports
hp_avg_species_year <- hp_port_year_species %>%
  group_by(Landing.Year) %>%
  summarise(
    avg_num_species = mean(num_species),
    .groups = "drop"
  )

# Plot
ggplot(hp_avg_species_year, aes(x = Landing.Year, y = avg_num_species)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Average Distinct Species"
  ) +
  theme_bw()
ggsave("plots/Average Number of Distinct Species Fished per Port by Year.jpg", dpi=300, width = 15, height = 15, units = "cm")



# 1. Count the number of distinct species harvested for each port-year
hp_port_year_species <- hp %>%
  group_by(Landing.Year, Home.Port) %>%
  summarise(
    num_species = n_distinct(Species.Name),  # or Species.Code if that’s your identifier
    .groups = "drop"
  )

# 2. For each year, find the maximum number of species harvested among all ports
hp_max_species_year <- hp_port_year_species %>%
  filter(Landing.Year < 2024) %>%
  group_by(Landing.Year) %>%
  summarise(
    max_species = max(num_species),
    .groups = "drop"
  )

# 3. Plot the maximum number of species by year
ggplot(hp_max_species_year, aes(x = Landing.Year, y = max_species)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Max Number of Species"
  ) +
  theme_bw()
ggsave("plots/Maximum Number of Species Harvested in Any Single Port per Year.jpg", dpi=300, width = 15, height = 15, units = "cm")




###  MAP PORTS  ###

lats <- read.csv('./data/NLCE Ports lat lons.csv')
summary(lats)
head(lats)

# Perform a left join, keeping all rows from 'hp' and matching lat/long from 'lats'
hp_with_coords <- hp %>%
  left_join(lats, by = c("Home.Port" = "Port.Desc"))

# Check the joined data
head(hp_with_coords)

# Convert coordinates to decimal degrees
hp_with_coords$Port.Latitude <- hp_with_coords$Port.Latitude /100
hp_with_coords$Port.Longitude <- hp_with_coords$Port.Longitude /-100
head(hp_with_coords)
structure(hp_with_coords)


# Function to convert a coordinate in degree minute "DD.MM" format to decimal degrees
dm_to_dd <- function(dm) {
  # work with the absolute value first
  dm_abs <- abs(dm)
  
  # extract degrees (integer part)
  deg <- floor(dm_abs)
  
  # extract minutes: the fractional part multiplied by 100
  minutes <- (dm_abs - deg) * 100
  
  # convert to decimal degrees
  dd <- deg + minutes / 60
  
  # reapply the sign of the original value
  dd * sign(dm)
}


#convert degree minute to decimal degrees
hp_with_coords <- hp_with_coords %>%
  mutate(
    Port.Latitude.dec = dm_to_dd(Port.Latitude),
    Port.Longitude.dec = dm_to_dd(Port.Longitude)
  )

head(hp_with_coords)



#standardize port locations
hp_with_coords_std <- hp_with_coords %>%
  group_by(Home.Port) %>% 
  mutate(
    # For each port, compute the mean latitude and longitude
    Port.Latitude.dec = mean(Port.Latitude.dec, na.rm = TRUE),
    Port.Longitude.dec = mean(Port.Longitude.dec, na.rm = TRUE)
  ) %>%
  ungroup()

# Check the results for one port:
hp_with_coords_std %>% 
  filter(Home.Port == "Daniel's Harbour") %>% 
  select(Home.Port, Port.Latitude.dec, Port.Longitude.dec) %>% 
  head() %>%
  tail()

head(hp_with_coords_std)



#sum number of vessels for each port and year
hp_port_year <- hp_with_coords_std %>%
  group_by(Home.Port, Landing.Year) %>%
  summarise(
    total_vessels = sum(Home.Vessels, na.rm = TRUE),
    # If all rows in the group have the same coordinates, using first() is sufficient.
    Port.Latitude.dec = first(Port.Latitude.dec),
    Port.Longitude.dec = first(Port.Longitude.dec),
    .groups = "drop"
  )

# View the first few rows of the summarized data
head(hp_port_year)



#sum number of vessels by port - no year
hp_port <- hp_with_coords_std %>%
  group_by(Home.Port) %>%
  summarise(
    total_vessels_all = sum(Home.Vessels, na.rm = TRUE),
    # If all rows in the group have the same coordinates, using first() is sufficient.
    Port.Latitude.dec = first(Port.Latitude.dec),
    Port.Longitude.dec = first(Port.Longitude.dec),
    .groups = "drop"
  )





###  CORRECTED VALUE OF NL ANNUAL LANDINGS  ###

value <- read.csv('./data/NL landings value.csv')
head(value)

# Plot the corrected NL landings value by year
e <- ggplot(value, aes(x = Year, y = Adjusted.value)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Adjusted $ value in millions"
  ) +
  ylim(0, 1500) +
  theme_bw() + 
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())   # remove minor gridlines

e



###  PLOT LANDINGS BY GROUP  ###

landings <- read.csv('./data/NL_provincial_quantities_subtotals_1998_2023_FULL.csv')
head(landings)

library(scales)
scale_y_continuous(labels = comma)


# read data
df <- read_csv("./data/NL_provincial_quantities_subtotals_1998_2023_FULL.csv")

# reshape to long format
df_long <- df %>%
  pivot_longer(
    cols = c(groundfish_t, pelagic_other_t, shellfish_t, others_t),
    names_to = "category",
    values_to = "quantity_t"
  )

# rename categories
df_long$category <- recode(df_long$category,
                           groundfish_t = "Groundfish",
                           pelagic_other_t = "Pelagic",
                           shellfish_t = "Shellfish",
                           others_t = "Others"
)

# make Zissou1 palette for 4 categories
pal <- wes_palette("Zissou1", 100, type = "continuous")
pal4 <- pal[seq(1, 100, length.out = 4)]

# stacked area plot without outlines, with comma formatting
f <- ggplot(df_long, aes(x = year, y = quantity_t, fill = category)) +
  geom_area(alpha = 0.95) +
  theme_bw() +
  labs(
    x = "Year",
    y = "Landings (tonnes)",
    fill = NULL   # removes legend title
  ) +
  scale_fill_manual(values = pal4) +
  scale_y_continuous(labels = comma) +  # <-- comma formatting
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

f




###  MAP  ###

# Install packages if not already installed:
# install.packages(c("rnaturalearth", "rnaturalearthdata", "sf", "ggplot2", "gganimate"))

library(sf)                   # for spatial data handling
library(rnaturalearth)        # for downloading natural earth data
library(rnaturalearthdata)    # supporting data
library(ggplot2)             # for plotting
library(gganimate)           # for animation
library(ggrepel)             # for labelling

# 1. Load coastline data as an sf object (at the "medium" scale)
coastline <- ne_coastline(scale = "medium", returnclass = "sf")

# Suppose your aggregated data is in 'map_data' with columns:
#  - long (longitude)
#  - lat (latitude)
#  - Landing.Year (for the time dimension)
#  - total_vessels (circle size)
# Make sure 'long' and 'lat' are numeric decimal degrees.

# 2. Calculate bounding box for your data
lon_min <- min(hp_port_year$Port.Longitude.dec, na.rm = TRUE) - 0.2
lon_max <- max(hp_port_year$Port.Longitude.dec, na.rm = TRUE) + 0.2
lat_min <- min(hp_port_year$Port.Latitude.dec,  na.rm = TRUE) - 0.2
lat_max <- max(hp_port_year$Port.Latitude.dec,  na.rm = TRUE) + 0.2



wes_palette("Zissou1")
print("Zissou1")
pal <- wes_palette("Zissou1", 5)
print(pal)


# Basic static map

pal <- wes_palette("Zissou1", 100, type = "continuous")
scale_color_gradientn(colors = pal, name = "Vessels")


map <- ggplot() +
  
  # Plot the coastline
  geom_sf(data = coastline, color = "black", fill = NA) +
  
  # Plot your standardized port points, sized and colored by total vessels
  geom_point(
    data = hp_port,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, 
        size = total_vessels_all, colour = total_vessels_all),
    alpha = 0.7
  ) +
  
  # Add port labels using geom_text_repel
  geom_text_repel(
    data = hp_port,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, label = Home.Port),
    size = 3,
    color = "black",
    nudge_y = 0.05
  ) +
  
  # Adjust point size range and remove size legend
  scale_size(range = c(1, 8), guide = "none") +
  
  # Add the custom continuous color palette
  scale_color_gradientn(colors = pal, name = "Vessels") +
  
  # Use coord_sf with bounding box (assuming lon_min, lon_max, lat_min, lat_max are defined)
  coord_sf(
    xlim = c(lon_min, lon_max),
    ylim = c(lat_min, lat_max),
    expand = FALSE
  ) +
  
  # Labels and theme
  labs(x = "Longitude", y = "Latitude") +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())   # remove minor gridlines

map


ggsave("plots/Map of ports with cumulative number of vessels and labels.jpg", dpi=300, width = 20, height = 20, units = "cm")
ggsave("plots/Map of ports with cumulative number of vessels and labels med.jpg", dpi=300, width = 30, height = 30, units = "cm")
ggsave("plots/Map of ports with cumulative number of vessels and labels lrg.jpg", dpi=300, width = 40, height = 40, units = "cm")




#map with only top 25 port labelled



# get top 25 ports by total_vessels_all
hp_port_labels <- hp_port %>%
  arrange(desc(total_vessels_all)) %>%
  slice_head(n = 25)

map <- ggplot() +
  
  # coastline
  geom_sf(data = coastline, color = "black", fill = NA) +
  
  # all ports as points
  geom_point(
    data = hp_port,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, 
        size = total_vessels_all, colour = total_vessels_all),
    alpha = 0.7
  ) +
  
  # labels only for top 25
  geom_text_repel(
    data = hp_port_labels,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, label = Home.Port),
    size = 3,
    color = "black",
    nudge_y = 0.05
  ) +
  
  # adjust point size range and remove size legend
  scale_size(range = c(1, 8), guide = "none") +
  
  # custom continuous color palette with legend label
  scale_color_gradientn(colors = pal, name = "Vessels") +
  
  # map extent
  coord_sf(
    xlim = c(lon_min, lon_max),
    ylim = c(lat_min, lat_max),
    expand = FALSE
  ) +
  
  # labels and theme
  labs(x = "Longitude", y = "Latitude") +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

map


ggsave("plots/Map of ports with cumulative number of vessels and top 25 labels.jpg", dpi=300, width = 20, height = 20, units = "cm")
ggsave("plots/Map of ports with cumulative number of vessels and top 25 labels med.jpg", dpi=300, width = 30, height = 30, units = "cm")
ggsave("plots/Map of ports with cumulative number of vessels and top 25 labels lrg.jpg", dpi=300, width = 40, height = 40, units = "cm")



# Basic static map with no labels


map <- ggplot() +
  
  # Plot the coastline
  geom_sf(data = coastline, color = "black", fill = NA) +
  
  # Plot your standardized port points, sized and colored by total vessels
  geom_point(
    data = hp_port,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, 
        size = total_vessels_all, colour = total_vessels_all),
    alpha = 0.7
  ) +
  

  # Adjust point size range and remove size legend
  scale_size(range = c(1, 8), guide = "none") +
  
  # Add the custom continuous color palette
  scale_color_gradientn(colors = pal, name = "Vessels") +
  
  # Use coord_sf with bounding box (assuming lon_min, lon_max, lat_min, lat_max are defined)
  coord_sf(
    xlim = c(lon_min, lon_max),
    ylim = c(lat_min, lat_max),
    expand = FALSE
  ) +
  
  # Labels and theme
  labs(x = "Longitude", y = "Latitude") +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),  # remove major gridlines
    panel.grid.minor = element_blank())

map


ggsave("plots/Map of ports with cumulative number of vessels no labels.jpg", dpi=300, width = 20, height = 20, units = "cm")








# plot four maps by time period, 1998-2003; 2004-2010; 2010-2016; 2017-2023

#Create a Time Period Variable

hp_with_coords_std <- hp_with_coords_std %>%
  mutate(time_period = case_when(
    Landing.Year >= 1998 & Landing.Year <= 2003 ~ "1998-2003",
    Landing.Year >= 2004 & Landing.Year <= 2010 ~ "2004-2010",
    Landing.Year >= 2011 & Landing.Year <= 2016 ~ "2011-2016",
    Landing.Year >= 2017 & Landing.Year <= 2023 ~ "2017-2023",
    TRUE ~ NA_character_
  ))


#Sum Vessels by Port and Time Period

hp_port_period <- hp_with_coords_std %>%
  group_by(Home.Port, time_period) %>%
  summarise(
    total_vessels_all = sum(Home.Vessels, na.rm = TRUE),
    Port.Latitude.dec = first(Port.Latitude.dec),
    Port.Longitude.dec = first(Port.Longitude.dec),
    .groups = "drop"
  )


#filter NAs
hp_port_period <- hp_port_period %>%
  filter(!is.na(time_period))

write.csv(hp_port_period, "ports_ranked_period.csv", row.names = FALSE, fileEncoding = "UTF-8")




#MAP 


pal <- wes_palette("Zissou1", 100, type = "continuous")


map_faceted <- ggplot() +
  
  # Plot the coastline
  geom_sf(data = coastline, color = "black", fill = NA) +
  
  # Plot the port points (sized and colored by total vessels)
  geom_point(
    data = hp_port_period,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, 
        size = total_vessels_all, colour = total_vessels_all),
    alpha = 0.7
  ) +
  
  # Adjust point size range and remove the size legend
  scale_size(range = c(1, 8), guide = "none") +
  
  # Use the custom continuous color palette for vessel totals
  scale_color_gradientn(colors = pal, name = "Vessels") +
  
  # Set coordinate limits (ensure lon_min, lon_max, lat_min, lat_max are defined)
  coord_sf(
    xlim = c(lon_min, lon_max),
    ylim = c(lat_min, lat_max),
    expand = FALSE
  ) +
  
  # Axis labels and theme
  labs(x = "Longitude", y = "Latitude") +
  theme_bw() +
  
  # Facet by time period and remove the facet label boxes/grey background
  facet_wrap(~ time_period, drop = TRUE) +
  theme(strip.background = element_blank(),
        strip.text = element_text(color = "black", size = 10))

map_faceted



ggsave("plots/Map of ports by period.jpg", dpi=300, width = 20, height = 20, units = "cm")
ggsave("plots/Map of ports by period med.jpg", dpi=300, width = 30, height = 30, units = "cm")
ggsave("plots/Map of ports by period lrg.jpg", dpi=300, width = 40, height = 40, units = "cm")






#no minor gridlines


map_faceted <- ggplot() +
  
  # Plot the coastline
  geom_sf(data = coastline, color = "black", fill = NA) +
  
  # Plot the port points (sized and colored by total vessels)
  geom_point(
    data = hp_port_period,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, 
        size = total_vessels_all, colour = total_vessels_all),
    alpha = 0.7
  ) +
  
  # Remove the size legend
  scale_size(range = c(1, 8), guide = "none") +
  
  # Apply the custom continuous color palette for vessel totals
  scale_color_gradientn(colors = pal, name = "Vessels") +
  
  # Set coordinate limits (make sure lon_min, lon_max, lat_min, lat_max are defined)
  coord_sf(
    xlim = c(lon_min, lon_max),
    ylim = c(lat_min, lat_max),
    expand = FALSE
  ) +
  
  # Axis labels
  labs(x = "Longitude", y = "Latitude") +
  
  # Use theme_bw() and remove minor gridlines
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),              # Remove minor gridlines
    strip.background = element_blank(),              # Remove the background box behind facet labels
    strip.text = element_text(color = "black", size = 10)  # Keep facet labels with custom styling
  ) +
  
  # Facet the map by time period
  facet_wrap(~ time_period, drop = TRUE)

map_faceted


ggsave("plots/Map of ports by period no minor.jpg", dpi=300, width = 20, height = 20, units = "cm")
ggsave("plots/Map of ports by period med no minor.jpg", dpi=300, width = 30, height = 30, units = "cm")
ggsave("plots/Map of ports by period lrg no minor.jpg", dpi=300, width = 40, height = 40, units = "cm")









# 3. Create the animated plot
animated_map <- ggplot() +
  
  # 3.1. Plot the coastline
  geom_sf(data = coastline, color = "black", fill = NA) +
  
  # 3.2. Plot your points, sized by the number of vessels
  geom_point(
    data = hp_port_year,
    aes(x = Port.Longitude.dec, y = Port.Latitude.dec, size = total_vessels),
    color = "blue",      # adjust color to preference
    alpha = 0.7
  ) +
  
  # 3.3. Adjust the point size range
  scale_size(range = c(1, 8), name = "Total Vessels") +
  
  # 3.4. Use coord_sf with bounding box
  coord_sf(
    xlim = c(lon_min, lon_max),
    ylim = c(lat_min, lat_max),
    expand = FALSE
  ) +
  
  # 3.5. Labels and minimal theme
  labs(
    title = "Number of Vessels by Port - Year: {frame_time}",
    x = "Longitude",
    y = "Latitude"
  ) +
  theme_bw() +
  
  # 3.6. Animation: one frame per Landing.Year
  transition_time(Landing.Year) +
  ease_aes("linear")

# 4. Render the animation in the Viewer pane
animated_map

# 5. (Optional) Save to a GIF or MP4
anim_save("vessels_by_port.gif", animation = animated_map)
# anim_save("vessels_by_port.mp4", animation = animated_map)

# Explicitly render the animation to an object
my_animation <- animate(
  animated_map,    # the ggplot object created with transition_*()
  nframes = 50,    # number of frames
  fps = 5,         # frames per second
  renderer = gifski_renderer()  # ensures we render as GIF
)

# Then save that animation object
anim_save("vessels_by_port.gif", animation = my_animation)


