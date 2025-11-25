library(dplyr)
library(forcats)
library(rpart)
library(rpart.plot)
library(caret)
library(stats)

#Loading and cleaning data
elections = read.csv("~/Desktop/output.csv")
election2024 = read.csv("~/Desktop/election2024.csv")
testing = read.csv("~/Desktop/testing.csv")
election2020 = elections %>%
  filter(Year == 2020)
election2016 = elections %>%
  filter(Year == 2016)
election2024 = left_join(testing, election2024, by = c("STATE" = "state_name", 
                                                       "COUNTY" = "county_name"))
                         
election2016 = election2016 %>%
  mutate(votedem = (DEMOCRAT > REPUBLICAN)) %>%
  mutate(vote = fct_recode(factor(votedem), 
                           "D" = "TRUE",
                           "R" = "FALSE")) %>%
  select(c("FIPS", "EP_Age18_24_BachOrHigher", "EP_AGE17", "EP_AGE65", "EP_CROWD", 
           "EP_DISABL", "EP_LIMENG", "EP_MINRTY", "EP_MOBILE", "EP_NOHSDP",
           "EP_NOVEH", "EP_POV150", "EP_SNGPNT", "EP_UNEMP", "EP_UNINSUR",
           "Median_Bracket", "E_TOTPOP", "vote")) %>%
  filter(!is.na(vote))

election2020 = election2020 %>%
  mutate(votedem = (DEMOCRAT > REPUBLICAN)) %>%
  mutate(vote = fct_recode(factor(votedem), 
                           "D" = "TRUE",
                           "R" = "FALSE")) %>%
  select(c("FIPS", "EP_Age18_24_BachOrHigher", "EP_AGE17", "EP_AGE65", "EP_CROWD", 
           "EP_DISABL", "EP_LIMENG", "EP_MINRTY", "EP_MOBILE", "EP_NOHSDP",
           "EP_NOVEH", "EP_POV150", "EP_SNGPNT", "EP_UNEMP", "EP_UNINSUR",
           "Median_Bracket", "E_TOTPOP", "vote")) %>%
  filter(!is.na(vote))

election2024 = election2024 %>%
  mutate(votedem = (votes_dem > votes_gop)) %>%
  mutate(vote = fct_recode(factor(votedem), 
                           "D" = "TRUE",
                           "R" = "FALSE")) %>%
  select(c("FIPS", "EP_Age18_24_BachOrHigher", "EP_AGE17", "EP_AGE65", "EP_CROWD", 
           "EP_DISABL", "EP_LIMENG", "EP_MINRTY", "EP_MOBILE", "EP_NOHSDP",
           "EP_NOVEH", "EP_POV150", "EP_SNGPNT", "EP_UNEMP", "EP_UNINSUR",
           "Median_Bracket", "E_TOTPOP", "vote")) %>%
  filter(!is.na(vote))

#K-Means clustering to assess extent to which demographic clusterings correlate 
#with vote
election2024 = na.omit(election2024)
results = kmeans(election2024[,2:17], centers = 2)
election2024$kcluster = results$cluster
pcar = prcomp(election2024[,2:17], scale. = TRUE, center = TRUE)
election2024$pc1 = pcar$x[,1]
election2024$pc2 = pcar$x[,2]
ggplot(election2024) +
  geom_point(aes(x=pc1, y=pc2, color=vote, shape=factor(kcluster), alpha=0.5)) +
  labs(x="PC1", y="PC2", color="Party", shape="Cluster") +
  theme_classic()
table(election2024$vote, election2024$kcluster)

#Decision tree using demographics to predict vote
set.seed(42)
mod = rpart(vote ~ .-FIPS, 
                    data = election2020, 
                    method = "class",
                    control = rpart.control(cp = 0))
rpart.plot(mod, box.palette = "RdBu", nn = TRUE)
plotcp(mod)
optimal_cp = mod$cptable[which.min(mod$cptable[,"xerror"]), "CP"]
new_mod = rpart(vote ~ .-FIPS, 
            data = election2020, 
            method = "class",
            control = rpart.control(cp = optimal_cp))
rpart.plot(new_mod, box.palette = "RdBu", nn = TRUE)

election2024$pred = predict(new_mod, election2024, type = "class")
confusionMatrix(election2024$vote, election2024$pred)
election2024 = left_join(election2024, election2020, by = c("FIPS" = "FIPS"))
election2024 = election2024 %>%
  mutate(vote2020 = vote.y) %>%
  mutate(vote2024 = vote.x) %>%
  mutate(pred2024 = pred) %>%
  select("vote2020", "vote2024", "pred2024") %>%
  mutate(predflip = !(vote2020 == pred2024)) %>%
  mutate(actualflip = !(vote2020 == vote2024))

confusionMatrix(election2024$vote2024, election2024$vote2020)

election2024$actualflip = factor(election2024$actualflip)
election2024$predflip = factor(election2024$predflip)

confusionMatrix(election2024$actualflip, election2024$predflip)

#Decision tree just using margin to predict flips
elections = read.csv("~/Desktop/output.csv")
election2024 = read.csv("~/Desktop/election2024.csv")
testing = read.csv("~/Desktop/testing.csv")
elections = elections %>%
  mutate(margin = abs((DEMOCRAT/(DEMOCRAT + REPUBLICAN)) - (REPUBLICAN/(DEMOCRAT + REPUBLICAN))))
election2020 = elections %>%
  filter(Year == 2020)
election2016 = elections %>%
  filter(Year == 2016)
election2024 = left_join(testing, election2024, by = c("STATE" = "state_name", 
                                                       "COUNTY" = "county_name"))
election2024 = election2024 %>%
  mutate(margin = abs(per_point_diff))

election2016 = election2016 %>% 
  rename(margin2016 = margin) %>%
  mutate(vote2016 = if_else(DEMOCRAT > REPUBLICAN, "D", "R"))

election2020 = election2020 %>% 
  rename(margin2020 = margin) %>%
  mutate(vote2020 = if_else(DEMOCRAT > REPUBLICAN, "D", "R"))

election2024 = election2024 %>% 
  rename(margin2024 = margin) %>%
  mutate(vote2024 = if_else(per_dem > per_gop, "D", "R"))

allelections = election2016 %>%
  left_join(election2020, by="FIPS") %>%
  left_join(election2024, by="FIPS") %>%
  select("margin2016", "vote2016", "margin2020", "vote2020", "margin2024", "vote2024") %>%
  mutate(flip2020 = if_else(vote2016 == vote2020, "No", "Flip")) %>%
  mutate(flip2024 = if_else(vote2020 == vote2024, "No", "Flip")) %>%
  select("margin2016", "margin2020", "flip2020", "flip2024")

allelections = na.omit(allelections)

#Undersampling majority class
set.seed(24)
f2020 = allelections %>%
  filter(flip2020 == "Flip")
nf2020 = allelections %>%
  filter(flip2020 == "No")
ind = sample(seq(1:nrow(nf2020)), nrow(f2020))
nf2020s = nf2020[ind,]
evenelect = bind_rows(f2020, nf2020s)

mod = rpart(flip2020 ~ margin2016, 
            data = evenelect, 
            method = "class",
            control = rpart.control(cp = 0))
rpart.plot(mod, box.palette = "RdBu", nn = TRUE)
optimal_cp = mod$cptable[which.min(mod$cptable[,"xerror"]), "CP"]
new_mod = rpart(flip2020 ~ margin2016, 
                data = evenelect, 
                method = "class",
                control = rpart.control(cp = optimal_cp))
rpart.plot(new_mod, box.palette = "RdBu", nn = TRUE)

#Looking at margin on plot to create prediction
allelections = allelections %>%
  mutate(pred2024 = if_else(margin2020 < .14, "Flip", "No"))

allelections$flip2024 = factor(allelections$flip2024)
allelections$pred2024 = factor(allelections$pred2024)

confusionMatrix(allelections$flip2024, allelections$pred2024)