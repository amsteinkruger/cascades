# Assemble permits and vessels into a panel of portfolios and covariates.

# Cluster on permit ownership. 

# Create graphs by fishery and participant.  

# Define first-order exposure to the Exxon Valdez spill.

# Define second-order exposure to the Exxon Valdez spill.

# Reduce the data to a cross-section of exposure and participation. 

# Check for effects of exposure on participation. 

# Later: covariates, additional shocks, shift-shares, DiD. 

# ---

# Packages

library(tidyverse)

# Data

dat_permits = 
  "Data/Permits" %>% 
  list.files %>% 
  tibble(File = .) %>% 
  mutate(Path = paste0("Data/Permits/", File)) %>% 
  slice_head(n = 10) %>% 
  mutate(Data = Path %>% map(read_csv)) %>% 
  select(Data) %>% 
  unnest(Data)
