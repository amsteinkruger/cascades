# Cluster on permit ownership. 

# Reduce the data to a cross-section of exposure and participation. 

# Check for effects of exposure on participation. 

# Later: covariates, additional shocks, shift-shares, DiD. 

# ---

# Packages

library(tidyverse)
library(igraph)

# Data

dat_permits = 
  # Read data. 
  "Data/Permits" %>% 
  list.files %>% 
  tibble(File = .) %>% 
  mutate(
    Path = paste0("Data/Permits/", File),
    Year = File %>% str_sub(-8, -5)) %>% 
  filter(Year %in% 1985:1995) %>% 
  mutate(
    Data = 
      Path %>% 
      map(
        read_csv,
        # Handling column types matters with quirks between years. 
        col_types = 
          cols(
            Year               = col_integer(),
            `Permit Sequence`  = col_integer(),
            Fishery            = col_character(),
            Name               = col_character(),
            Residency          = col_character(),
            `File Number`      = col_integer(),
            Street             = col_character(),
            City               = col_character(),
            State              = col_character(),
            `Zip Code`         = col_character(),
            Country            = col_character(),
            `Effective Date`   = col_character(),
            `Permit Status`    = col_character(),
            `Permit Type`      = col_character(),
            `Vessel ADFG`      = col_integer(),
            `Last Name`        = col_character(),
            `First Name`       = col_character(),
            `Middle Initial`   = col_character(),
            Suffix             = col_character(),
            `Permit Number`    = col_character(),
            Transferable       = col_character()
          )
      )
  ) %>% 
  select(Data) %>% 
  unnest(Data) %>% 
  # Reduce data to useful columns. 
  select(
    Year,
    Fishery,
    Participant_Name = Name,
    Participant_Number = `File Number`,
    Residency,
    Status = `Permit Status`,
    Type = `Permit Type`,
    Number = `Permit Number`,
    Sequence = `Permit Sequence`,
    Transferable
  ) %>% 
  # Add fishery details.
  #  Add descriptions and status via CFEC. 
  #  Note that current codes miss 76 fisheries with 35,858 permit-years. 
  left_join(
    "Data/Codes_Current.csv" %>% 
      read_csv %>% 
      mutate(
        Fishery_Code = `Fishery Code` %>% str_remove_all(" "),
        Fishery_String = Description %>% str_replace_all(" ,", ","),
        Fishery_Status = `Fishery Information`
      ) %>% 
      select(starts_with("Fishery_")),
    by = c("Fishery" = "Fishery_Code")
  ) %>% 
  rename(Fishery_Code = Fishery) %>% 
  #  Add dummies for PWS and statewide fisheries.
  left_join("Data/Codes_Dummies.csv" %>% read_csv) %>% 
  #  Rearrange.
  relocate(starts_with("Fishery_"), .after = "Fishery_Code") %>% 
  # Filter on permit type. 
  filter(Type %in% c("Interim-Entry", "Permanent"))

# Exit

dat_exit_fishery = 
  dat_permits %>% 
  select(Year, Fishery_Code, starts_with("Participant")) %>% 
  distinct %>% 
  arrange(Participant_Number, Fishery_Code, Year) %>% 
  group_by(Fishery_Code, Participant_Number) %>% 
  mutate(Exit_Fishery = 1 * (Year == max(Year))) %>% 
  ungroup

dat_exit_all = 
  dat_permits %>% 
  select(Year, starts_with("Participant")) %>% 
  distinct %>% 
  arrange(Participant_Number, Year) %>% 
  group_by(Participant_Number) %>% 
  mutate(Exit_All = 1 * (Year == max(Year))) %>% 
  ungroup

# Clustering

#  Omitting. 

# Graph, Exposure

#  Computing for 1988, which is a judgement call. 
#  Neglecting exposure through statewide fisheries. 

#  Edges

dat_edges =
  dat_permits %>%
  filter(Year == 1988) %>% 
  distinct(Fishery_Code, Participant_Number) %>%
  group_by(Fishery_Code) %>% 
  filter(n() > 1) %>%
  reframe(
    as_tibble(
      t(combn(Participant_Number, 2)), 
      .name_repair = ~ c("from", "to")
    )
  ) %>%
  select(from, to, Fishery_Code)

#  Nodes

dat_nodes = 
  dat_permits %>%
  filter(Year == 1988) %>% 
  group_by(Participant_Number) %>%
  summarise(Flag = max(Fishery_Statewide)) %>% 
  ungroup

#  Graph

dat_graph = 
  dat_edges %>% 
  graph_from_data_frame(
    ., 
    directed = FALSE,
    vertices = dat_nodes %>% transmute(name = Participant_Number, Flag)
  )

#  Exposure (Neighbor)

mat_A = as_adjacency_matrix(simplify(dat_graph))

vec_deg = Matrix::rowSums(mat_A)

dat_exposure_neighbor = 
  tibble(
    Participant_Number = as.integer(V(dat_graph)$name),
    Exposure_Neighbor = 
      if_else(
        vec_deg == 0, 
        0, 
        as.numeric(mat_A %*% V(dat_graph)$Flag) / vec_deg
      )
  )

#  Exposure (Own)

dat_exposure_own = 
  dat_permits %>% 
  filter(Year == 1988) %>% 
  select(
    Year, 
    Participant_Number, 
    Fishery_PWS,
    Fishery_Statewide
  ) %>% 
  distinct %>% 
  group_by(Participant_Number) %>% 
  summarize(
    Exposure_Own = mean(Fishery_Statewide) # ,
    # Exposure_Statewide = mean(Fishery_Statewide)
  ) %>% 
  ungroup

# Combining Y, X, i, t

dat_panel = 
  dat_permits %>% 
  filter(Year %in% 1989:1994) %>% 
  group_by(Participant_Name, Participant_Number) %>% 
  mutate(Permits = n_distinct(Fishery_Code)) %>% 
  ungroup %>% 
  # i, t
  distinct(Participant_Name, Participant_Number, Year, Permits) %>% 
  # Y
  left_join(dat_exit_all) %>% 
  group_by(Participant_Name, Participant_Number, Permits) %>% 
  summarize(Exit_All = max(Exit_All, na.rm = TRUE)) %>% 
  ungroup %>% 
  # X
  left_join(dat_exposure_own) %>% 
  left_join(dat_exposure_neighbor) %>% 
  drop_na(Exposure_Own, Exposure_Neighbor)
  
# This is where the cluster-exit handling would come in. 

# Results?

cor(dat_panel$Exposure_Own, dat_panel$Exit_All)
cor(dat_panel$Exposure_Neighbor, dat_panel$Exit_All)

lm(Exit_All ~ Exposure_Own + Permits, data = dat_panel) %>% summary
lm(Exit_All ~ Exposure_Neighbor + Permits, data = filter(dat_panel, Exposure_Own == 0)) %>% summary
