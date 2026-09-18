#Load the library
library(EDIutils)
library(tidyverse)

# Set your access/API key in the R session environment
Sys.setenv(EDI_API_KEY = "JmNEJU-QJlBRfemWBXRUZ8AvKbc")

# Call the method to read entity names and IDs for a package
temp <- read_data_entity_names(packageId = "edi.269.6")
# zoop
temp_dat <- read_data_entity(packageId = "edi.269.6", entityId = temp$entityId[3])
data <- readr::read_csv(file = temp_dat)

# spring only
dat_season = data %>% mutate(Month = month(Date),
                             Season  = case_when(Month %in% c(3,4,5) ~ "Spring",
                                                 Month %in% c(6,7,8) ~ "Summer",
                                                 Month %in% c(9,10,11) ~ "Fall",
                                                 Month %in% c(12,1,2) ~ "Winter"))
dat_spring <- subset(dat_season, Season == "Spring")

# subset to sites of interest
dat_loc = filter(dat_spring, Location %in% c("Browns Island","Decker Island","Ryer Island","Tule Red","Webb Tract Islands and Berms","Winter Island"))

# Eurytemora adults only
eury_dat <- subset(dat_loc, CommonName = "Eurytemora affinis")

# zero data needs to be added
all_samples <- unique(dat_loc[,c(1,4,6)]) # VistNo adds 151
eury_samples <- unique(eury_dat[,c(1,4,6)]) # VistNo adds 84

all_samples$ID <- paste(all_samples$Location, all_samples$Date, sep = "")
eury_samples$ID <- paste(eury_samples$Location, eury_samples$Date, sep = "") # 134 less

all_samples$CPUE = 0

check <- merge(all_samples, eury_samples, by = "ID", all = TRUE) # there are zeros that need to be added

check_filtered <- check[is.na(check$VisitNo.y), ] # keep NAs from eury data

check_filtered <- check_filtered[,c(2:5)]

colnames(check_filtered) <- c("VisitNo", "Location", "Date", "CPUE")

# final data
zeros <- setdiff(names(eury_dat), names(check_filtered))
check_filtered[zeros] <- NA

fin_dat_revised <- rbind(eury_dat, check_filtered)

write.csv(fin_dat, "pwr_dat.csv")

ggplot(dat_loc, aes(x = Location, y = CPUE)) +
  geom_boxplot() +
  facet_grid( ~factor(SiteType, levels = c("Post-restoration", "Reference", "Pre-restoration"))) +
  ylim(0, 10)+
  scale_y_log10()
