#feather river power analysis

library(tidyverse)
library(pwr)
library(glmmTMB)
library(DHARMa)
library(lme4)
library(lmerTest)
library(simr)
#
# The benchmark site is identified as ‘steep riffle’ under location and ‘sidechannel’
# under channel_type.  The control site is identified as ‘robinson riffle’ under location and ‘mainchannel’
# under channel_type.
# As I was saying in our meeting, I thought we might use month as a replicate
# instead of a variable for this simulation.



#helpful funcitons ##################################################
binomial_smooth <- function(...) {
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE)
}
####################################################################################
#function to calculate necessary sample size for a 809% power given a sample/power curve

binomialthingy = function(dat) {
  if(sum(dat$trials) == 0) Break80 = NA else {
    dat$faliure = dat$trials - dat$successes
    mod = glm(cbind(successes, faliure) ~ nlevels, family = "binomial", data = dat)
    fii = confint(mod)
    #80% power coresponds to 4:1 odds. the coeffiecient is the log of the ods ratio
    #so to get the number of breaks needed for 80% power I do... log(4) = Breaks*a + b, or Breaks = (log(4)-b)/a
    Break80 = as.numeric((log(4)- coef(mod)[1])/coef(mod)[2])
    #standard deviation
    SDbreaksL = as.numeric((log(4)- fii[1,1])/fii[2,1])
    SDbreaksH = as.numeric((log(4)-fii[1,2])/fii[2,2])
  Results = data.frame(Samples = Break80, upper = SDbreaksH, lower = SDbreaksL)
    }
  return(Results)
}


binomialthingy(dat)
dat = filter(allresults5, Effect == 0.5, Nyears ==5)

##############################
microhabitat = read_csv("featherSnorkle/microhabitat_observations.csv")
locations = read_csv("featherSnorkle/survey_locations.csv") %>%
  distinct()

microlocs = left_join(microhabitat, locations)
#ugh

sort(unique(locations$location))
table(locations$location, locations$channel_type)

focusareas = filter(locations, location == "steep riffle" & channel_type == "sidechannel" |
                      location == "robinson riffle" & channel_type == "mainchannel") %>%
  mutate(Date = ymd(date)) %>%
  filter(year(Date) ==2001)

loc2 = locations %>%
     select(location_table_id, location, channel_type) %>%
     distinct() %>%
     filter(location == "steep riffle" & channel_type == "sidechannel" |
                location == "robinson riffle" & channel_type == "mainchannel")


microlocs = left_join(microhabitat, loc2) %>%
  filter(!is.na(location))

#for each location table id, sum observations for all transects, total number of fish per 25x4 meter section
#transects are just 1-m square section. We wouldn't sample that way moving forward. Replicate the 25x4 section instead
#primarily slamon focused, but also interested in steelhead.

snorkles = group_by(microlocs,date, location, species) %>%
     summarize(Count = sum(count, na.rm =T)) %>%
     pivot_wider(id_cols = c(location, date), names_from = species, values_from =Count)

sdsalmon = sd(log(snorkles$`chinook salmon`+1), na.rm =T)

snorkles %>%
     group_by(location) %>%
     summarize(MeanSalmon = mean(log(`chinook salmon`+1)),MeanSH = mean(log(`steelhead trout`+1)),)

#look for 20%, 50%, 100% differnece in abundance
pwr.t.test(d = 0.2/sdsalmon, sig.level = 0.05, power = 0.8, alternative = "two.sided")
pwr.t.test(d = 0.5/sdsalmon, sig.level = 0.05, power = 0.8, alternative = "two.sided")
pwr.t.test(d = 1/sdsalmon, sig.level = 0.05, power = 0.8, alternative = "two.sided")

#we really need more data that are taken in the same month to adequately characterize variance

longtermfish = read_csv("featherSnorkle/fish_observations.csv")
longtermsites = read_csv("featherSnorkle/locations_lookup.csv")
surveychar = read_csv("featherSnorkle/survey_characteristics.csv")

fishsurv = left_join(longtermfish, longtermsites)
#WWWHHHHHYYYYYYYYYYYYYYYYYYYYYY

longtermsites = mutate(longtermsites, Unit = str_remove(paste(unit, unit_sub_level, sep = ""), "NA")) %>%
  dplyr::select(-unit)

foo = group_by(longtermsites, Unit) %>%
  summarize(N = n()) %>%
  left_join(longtermsites) %>%
  filter(N >1)
#I am going to bite someone. Does no one check these datasets before publication?
#I'll just have to remove those rows.

LTfishsum = group_by(longtermfish, survey_id, date, unit, species) %>%
  summarize(Count = sum(count, na.rm =T)) %>%
  pivot_wider(id_cols = c(survey_id, date, unit), names_from = species, values_from = Count, values_fill = 0) %>%
  rename(Unit = unit)

#join fish to unit information
fishsurv = left_join(LTfishsum, filter(longtermsites, !Unit %in% foo$Unit)) %>%
  mutate(FPSQM = `chinook salmon`/area_sq_m*1000, #calculate salmon per square meeter
         logFPSQM = log(FPSQM+1),
         Month = month(date)) %>%
  dplyr::select(survey_id, date, Unit, river_mile, `chinook salmon`, Month, channel_type, area_sq_m, FPSQM, logFPSQM)

#how many fish do we get per month?
ggplot(fishsurv, aes(x = as.factor(Month), y = FPSQM)) + geom_boxplot()+
  ylab("Fish per square meter")+ xlab("Month of year")+ theme_bw()

#most of the fish are January - May.

annualsummary = fishsurv %>%
  group_by(Unit, area_sq_m, river_mile) %>%
  summarize(N = n())

#Log transform, calculate mean and standard deviation per unit

fishsum = fishsurv %>%
  group_by(Unit, Month) %>%
  summarize(MeanFPSQM = mean(FPSQM, na.rm =T), sdFPSQM = sd(FPSQM, na.rm = T),
            LogMeanFPSQM = mean(logFPSQM, na.rm = T),sdlogFPSQM = sd(logFPSQM, na.rm =T),
            N = n())
#most of these units weren't sampled very often. Just keep ones with at least 10 samples in a month

ggplot(fishsum, aes(x = Month, y = N, fill = Unit))+ geom_col() + theme_bw()+scale_fill_discrete(guide = NULL)+
  ylab("number of samples")

ggplot(fishsum, aes(x = N)) + geom_histogram()+ ylab("Frequency of Occurance")+xlab("Number of Samples per Site")+
  theme_bw()

fishsum = filter(fishsum, Month %in% c(1:5), N >9)
#oh, the high-frequency sample sites only have april and may in them. I guess that's good.

#how to tell the differnece between units.

#within-unit variance and means
ggplot(fishsum, aes(x = MeanFPSQM)) + geom_histogram()+
  ylab("Frequency of Occurance")+
  ylab("Frequency of Occurance") + xlab("Fish per square meter") +
  theme_bw()

ggplot(fishsum, aes(x = LogMeanFPSQM)) + geom_histogram()+
  ylab("Frequency of Occurance") + xlab("Fish per square meter (log-transformed)")
#oof, overdisperssd for sure.

ggplot(fishsum, aes(x = sdFPSQM)) + geom_histogram()

ggplot(fishsum, aes(x = sdlogFPSQM)) + geom_histogram()
#yeah, this is rough.

#OK, assuming we have one year of data, and the within-site mean and variance is equal to the
#average from above, we are looking at:

fishsum2 = fishsurv %>%
  filter(Month %in% c(4,5), Unit %in% fishsum$Unit) %>%
  group_by(Unit, channel_type, river_mile) %>%
  summarize(MeanFPSQM = mean(FPSQM, na.rm =T), sdFPSQM = sd(FPSQM, na.rm = T),
            LogMeanFPSQM = mean(logFPSQM, na.rm = T),sdlogFPSQM = sd(logFPSQM, na.rm =T),
            N = n())

sdfish = mean(fishsum2$sdlogFPSQM, na.rm =T)

#20% difference in catch
pwr.t.test(d = .2/sdfish,  sig.level = 0.05, power = 0.8, alternative = "two.sided")

#oof, still 1000 samples per site.
pwr.t.test(d = .5/sdfish,  sig.level = 0.05, power = 0.8, alternative = "two.sided")


pwr.t.test(d = 1/sdfish,  sig.level = 0.05, power = 0.8, alternative = "two.sided")
#40 samples per stie

#This isn't a totally valid analysis because it doesn't take the fact that
#samples within a year aren't independant. Is year my replicate?

#let's just take two units and experiment ####################################

testfish = filter(fishsurv, Unit %in% c(189, 210), Month %in% c(4,5)) %>%
  mutate(Year = year(date), yearF = as.factor(Year), Unit = as.factor(Unit))

lm1 = lm(logFPSQM ~ Unit + Month + yearF, data = testfish)
summary(lm1)
plot(lm1)
#not too bad



lm2 = lmer(logFPSQM ~ Unit + Month + (1|yearF), data = testfish)
summary(lm2)
plot(lm2)
#ok

lm5_sim <- lm2
fixef(lm5_sim)["Unit210"] <- 0.5  # replace with your exact term name and log-effect size

# 4. Run power analysis
# Use fixed("Unit") to test the overall factor effect, or fixed("UnitYourLevelName") for a specific level
p1 = powerSim(lm5_sim, test = fixed("Unit", method = "lr"), nsim = 500)


#Now we extend the dataset artificially to have at least 100 samples in each Unit+year combination
modexa = extend(lm5_sim, within = "Unit+ yearF", n = 200)

#Now we run the same power analysis from above, but with different levels of replication.
pAa = powerCurve(modexa,
                 within = "Unit+ yearF",
                 breaks = c(2,4,6,10,20,50), nsim =100)
plot(pAa)
#but does this assume the same number of years? yes it does.
#If i sample for five years, how many samples per year? #####################
unique(testfish$Year)

testfishyrs = filter(testfish, Year %in% c(2022, 2023, 2021, 2019, 2018))

lm2y = lmer(logFPSQM ~ Unit + Month + (1|yearF), data = testfishyrs)
summary(lm2y)
plot(lm2y)
#ok

lm5_simy <- lm2y
fixef(lm5_simy)["Unit210"] <- 0.5  # replace with your exact term name and log-effect size


modexay = extend(lm5_simy, within = "Unit+ yearF", n = 50)

#Now we run the same power analysis from above, but with different levels of replication.
pAay = powerCurve(modexay,
                 within = "Unit+ yearF",
                 breaks = c(2,4,6,10,20,50), nsim =100)
pAay
#that needs 20 samples per year.

#i need a function for this ##################################
fishsurv = mutate(fishsurv, Year = year(date), Month = month(date))

SimYears = function(nyears, units, effectsize, data) {
  #reduce number of years and units
  Years = sort(unique(data$Year),  decreasing = T)[1:nyears]
  testfish = filter(data, Unit %in% units, Month %in% c(4,5), Year %in% Years) %>%
                      mutate(yearF = as.factor(Year), Unit = as.factor(Unit))

  #look at difference between units
  lmtest = lmer(logFPSQM ~ Unit + Month + (1|yearF), data = testfish)
#reset fixed effect
  UnitName = paste("Unit", units[2], sep = "")
  fixef(lmtest)[UnitName] <- effectsize  # replace with your exact term name and log-effect size

  #extend model sample size
  modex = extend(lmtest, within = "Unit + yearF", n = 50)

  #Now we run the same power analysis from above, but with different levels of replication.
  pA = powerCurve(modex,
                    within = "Unit + yearF",
                    breaks = c(2,4,6,10, 20,50), nsim =100)
  plot(pA)
  foo = summary(pA) %>%
    mutate(Units = paste(units[1], units[2]), Nyears = nyears, Effect = effectsize)
  return(foo)
  }

#can I do all sites?
unitsvec = fishsum2$Unit
allresults2 = data.frame()

#Look at 50 pairs of sites, power for a 50% change in density
for(i in 1:50){
  units = sort(sample(unitsvec,2))
for(j in c(2,3,5,8,10,15)) {
  print(i)
  print(j)
  print(units)
  res = tryCatch({SimYears(j, units, 0.5, fishsurv)},
                 error = function(j){
                   return(NA)
                   })
  allresults2 = bind_rows(allresults2, as.data.frame(res))
}
  }

allresults2 = allresults2) %>%
  filter(!is.na(Units)) %>%
  select(-res)
save(allresults2, file = "featherSnorkle/powerresults.RData")

allresultssum = filter(allresults2, Nyears %in% c(2,3,5,8,10,15)) %>%
  group_by(nlevels, Nyears, Effect) %>%
  summarize(meanAll = mean(mean), lowerAll = mean(lower), upperAll = mean(upper))

ggplot(allresultssum, aes(x = nlevels, y = meanAll, color = as.factor(Nyears))) + geom_line() +
  ylab("Mean power across sites") + xlab("Samples per year")+geom_errorbar(aes(ymin = lowerAll, ymax = upperAll))

ggplot(filter(allresults2, Nyears %in% c(2,3,5,8,10,15)), aes(x = nlevels, y = mean, color = as.factor(Nyears))) +
  binomial_smooth() +geom_hline(yintercept = 0.8)+ theme_bw()+
  scale_color_viridis_d(name = "Years of Sampling") + ylab("Power")+ xlab("Samples per Year")

#calculate sample size per year for each year category
samplesneeded = allresults2 %>%
  filter( Nyears %in% c(2,3,5,8,10,15)) %>%
  group_by( Nyears) %>%
  do(Samples = binomialthingy(.))

#higher effect size ###########################

allresults3 = data.frame()
unitsvec2 = unique(allresults2$Units)

for(i in 1:length(unitsvec2)){
  units = unitsvec2[i]
  for(j in c(2,3,5,8,10,15)) {
    print(i)
    print(j)
    print(units)
    res = tryCatch({SimYears(j, units, 1, fishsurv)},
                   error = function(j){
                     return(NA)
                   })
    allresults3 = bind_rows(allresults3, as.data.frame(res))
  }
}


#oh, i probably want to make sure i use the exact same sets of units for each effect size.

allresults3 = allresults3 %>%
  bind_rows(allresults2) %>%
  filter(!is.na(Units)) %>%
  select(-res)
save(allresults3, file = "featherSnorkle/powerresults.RData")

allresultssum = filter(allresults3, Nyears %in% c(2,3,5,8,10,15)) %>%
  group_by(nlevels, Nyears, Effect) %>%
  summarize(meanAll = mean(mean), lowerAll = mean(lower), upperAll = mean(upper))

ggplot(allresultssum, aes(x = nlevels, y = meanAll, color = as.factor(Nyears))) + geom_line() +
  ylab("Mean power across sites") + xlab("Samples per year")+geom_errorbar(aes(ymin = lowerAll, ymax = upperAll))+
  facet_wrap(~Effect)

#calculate sample size per year for each year category
samplesneeded = allresults3 %>%
  filter( Nyears %in% c(2,3,5,8,10,15)) %>%
  group_by( Nyears, Effect) %>%
  do(Samples = binomialthingy(.))


allresults5 = data.frame()


for(i in 1:nrow((unitsvec2))){
  units = unlist(unitsvec2$Unit1[i], use.names = F)
  for(j in c(2,3,5,8,10,15)) {
    print(i)
    print(j)
    print(units)
    res = tryCatch({SimYears(j, units, .75, fishsurv)},
                   error = function(j){
                     return(NA)
                   })
    allresults5 = bind_rows(allresults5, as.data.frame(res))
  }
}

#combine all the runs

allresults5= allresults5 %>%
  bind_rows( allresults3) %>%
  filter(!is.na(Units)) %>%
  select(-res) %>%
  distinct()
save(allresults5, file = "featherSnorkle/powerresults.RData")

allresultssum = filter(allresults5, Nyears %in% c(2,3,5,8,10,15)) %>%
  group_by(nlevels, Nyears, Effect) %>%
  summarize(meanAll = mean(mean), lowerAll = mean(lower), upperAll = mean(upper)) %>%
  mutate(Effect1 = factor(Effect, levels = c(0.5, 0.75, 1), labels = c("50% difference", "75% difference", "100% difference")))


#plot it
ggplot(allresultssum, aes(x = nlevels, y = meanAll, color = as.factor(Nyears))) + geom_line(linewidth = 1) +
  ylab("Mean power across sites") + xlab("Samples per year")+geom_errorbar(aes(ymin = lowerAll, ymax = upperAll))+
  facet_wrap(~Effect1) + theme_bw() + scale_color_discrete(name = "Years of\nSampling")+
  geom_hline(yintercept = .8, linetype = 2)

ggplot(allresultssum, aes(x = nlevels, y = meanAll, color = as.factor(Nyears))) + binomial_smooth() +
  ylab("Mean power across sites") + xlab("Samples per year")+
  facet_wrap(~Effect1) + theme_bw() + scale_color_discrete(name = "Years of\nSampling")+
  geom_hline(yintercept = .8, linetype = 2)

#calculate sample size per year for each year category
samplesneeded = allresults5 %>%
  filter( Nyears %in% c(2,3,5,8,10,15)) %>%
  group_by( Nyears, Effect) %>%
  do(Samples = binomialthingy(.)) %>%
  unnest(cols = Samples)
#I don't trust those standard errors


samplesneededw = mutate(samplesneeded, Samples = unlist(Samples)) %>%
  pivot_wider(names_from = Effect, values_from = Samples)

view(samplesneededw)

write.csv(as.data.frame(samplesneeded), file = "featherSnorkle/samplesneeded.csv", row.names = F)
