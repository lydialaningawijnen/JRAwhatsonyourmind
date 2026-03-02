############################################################################
# Data preparation Study 2: Whats on Your Mind?!                          #
# Script written by                                                       #
# LYDIA LANINGA-WIJNEN                                                    #
# Started: 10-4-2024. last tap 24.4.2025                                  #  
############################################################################

#----------------------------------------------------------------------------
# Step 1: load in data
#----------------------------------------------------------------------------
install.packages("D:/misty_0.6.5-1.zip",repos = NULL)
#install.packages("E:/misty_0.7.1.zip",repos = NULL)

# activate Rpackages
library(misty)
library(dplyr)
library(lme4)
library(lsmeans)
library(car)
library(ggplot2)
setsource()
#data with all steps taken in this syntax performed:
#load("workspace_incl_interaction_20.4.2025.RData")

#load workspace
dat <- read.sav("W12_6357cases_cohort12_short_FINAL.sav")
names(dat)

n_distinct(dat$classID)
#660 classes
n_distinct(dat$schoolID)
#51 schools


#-------------
#Step 2: Prepare Victimization so that I can select victims
#-------------
#Factor structure all items at W1, W2, W3 
item.cfa(dat[, c("OLWV1_W1", "OLWV2_W1", "OLWV3_W1", "OLWV4_W1", "OLWV5_W1")], rescov = c("OLWV3_W1","OLWV5_W1"), cluster= dat$classID, print="all", missing = "fiml")
item.cfa(dat[, c("OLWV1_W2", "OLWV2_W2", "OLWV3_W2", "OLWV4_W2","OLWV5_W2")], rescov = c("OLWV3_W2","OLWV5_W2"),  cluster= dat$classID,  print="all", missing = "fiml")
#rescov because both items are about physical wordings in Finnish

#reliability
item.omega(OLWV1_W1, OLWV2_W1, OLWV3_W1, OLWV4_W1, OLWV5_W1, data = dat, cluster = "classID")
item.omega(OLWV1_W2, OLWV2_W2, OLWV3_W2, OLWV4_W2, OLWV5_W2, data = dat, cluster = "classID")

#recode from 0-4 rather that 1-5
dat<-cbind(dat, rec(dat[, c("OLWV1_W1","OLWV2_W1","OLWV3_W1","OLWV4_W1","OLWV5_W1")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 = 3; 5 = 4"))
dat<-cbind(dat, rec(dat[, c("OLWV1_W2","OLWV2_W2","OLWV3_W2","OLWV4_W2","OLWV5_W2")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 = 3; 5 = 4"))

#calculate mean score 
dat$VICT1 <- item.scores(dat[, c("OLWV1_W1.e", "OLWV2_W1.e", "OLWV3_W1.e",  "OLWV4_W1.e", "OLWV5_W1.e")])
dat$VICT2 <- item.scores(dat[, c("OLWV1_W2.e", "OLWV2_W2.e", "OLWV3_W2.e",  "OLWV4_W2.e", "OLWV5_W2.e")])


#check how many victims at T1
num_students_above_zero <- sum(dat$VICT1 > .4, na.rm = TRUE)
print(paste("Number of students scoring higher than .4 on VICT1:", num_students_above_zero))
#916

#per reviewer request, aggregate class level vic
dat <- dat %>%
  group_by(classID) %>%
  mutate(vicprev = mean(VICT1, na.rm = TRUE)) %>%
  ungroup()
#--------------------------------------------------------------------------------------------------------
# Step 3: SELECT VICTIMS AT T1.
#--------------------------------------------------------------------------------------------------------

vdat <- dat %>%
  filter(VICT1 > .4)
n_distinct(vdat$studentID)

genderfreq<-freq(gender, data=vdat)
genderfreq
#girls are 2 - 55.86% girls.

#however, on later items, students could indicate on items about bystander behavior whether someone was mean to them or not
#I should erase those who consistently indicate that nobody was mean to them at the defending items

#first replace 3 with NA
vdat <- vdat %>%
  mutate(across(c( "GBDEF1_W1", "GBDEF5_W1", "GBDEF6_W1", "GBDEF7_W1", "GASS11_W1", #defending items
                   "GASS9_W1","GASS10_W1",), #joining in bullying
                ~ ifelse(. == 3, NA, .)))

#create variable to select students who were consistently missing on defending items
vdat <- vdat %>%
  rowwise() %>% # Ensure operations are done row by row
  mutate(select = if_else(any(!is.na(c_across(GBDEF1_W1:GASS11_W1))), 1, 0)) %>%
  ungroup()

#create variable to select students who were consistently missing on bystander
vdat <- vdat %>%
  rowwise() %>% # Ensure operations are done row by row
  mutate(select2 = if_else(any(!is.na(c_across(GASS9_W1:GASS10_W1))), 1, 0)) %>%
  ungroup()


#check frequencies
freq_table <- table(vdat$select2)
print(freq_table)

freq_table <- table(vdat$select)
print(freq_table)

vdat <- vdat %>%
  mutate(selectvic = select + select2)


#compare the victims who were consistent in victimization items AND defending items versus those who were not. 
vdat <- mutate(vdat, compare = ifelse(selectvic == 0, 0, 1))
#make factor for anova

vdat$compare <- factor(vdat$compare)

vdat <- as.data.frame(vdat)
cohens.d(VICT1 ~ compare, data = vdat)
cohens.d(VICT2 ~ compare, data = vdat)
cohens.d(age2_w1 ~ compare, data = vdat)
cohens.d(SBLAME_W1 ~ compare, data = vdat)
#for supplemental material 1 

#------------------------------------
#Now select the consistent victims.
#-----------------------------------

svdat <- vdat %>%
  filter(selectvic >= 1)

n_distinct(svdat$studentID)
#755

#Retrieve some information regarding this sample 
#frequencies gender and age average of victims.
genderfreq<-freq(gender, data=svdat)
genderfreq
#still most girls 54.8 (girls are now coded as 2)

average_age <- mean(svdat$age2_w1, na.rm = TRUE)
average_age
sd_age <- sd(svdat$age2_w1, na.rm = TRUE)
sd_age

#nr of victims per classroom and school
n_distinct(svdat$classID)
n_distinct(svdat$schoolID)

students_per_classroom <- svdat %>%
  group_by(classID) %>%
  summarise(num_students = n_distinct(studentID))
summary(students_per_classroom)

students_per_school <- svdat %>%
  group_by(schoolID) %>%
  summarise(num_students = n_distinct(studentID))
summary(students_per_school)
#reported in methods, participant section

#-------------------------------------
# Step 4: Create variables within victim sample
#-------------------------------------

# Difference score for victimization: positive scores imply improvement. negative scores: it gets worse.
svdat$vicdif <- svdat$VICT1 - svdat$VICT2
head(svdat)
freq(svdat$vicdif) 
svdat$vicdif_binary <- ifelse(!is.na(svdat$vicdif), ifelse(svdat$vicdif >= 0.2, 1, 0), NA)
freq(svdat$vicdif_binary) 
summary(svdat$vicdif) 

# recode 0= non-defended, 1= defended, for each item.
svdat<-cbind(svdat, rec(svdat[, c("GBDEF1_W1","GBDEF5_W1","GBDEF6_W1","GBDEF7_W1","GASS9_W1","GASS10_W1","GASS11_W1")] ,spec = "1 = 1; 2 = 0"))

svdat<-as.data.frame(svdat)

#factor analysis with one factor
item.cfa(svdat[, c("GBDEF1_W1.e", "GBDEF5_W1.e", "GBDEF6_W1.e",  "GBDEF7_W1.e", "GASS9_W1.e", "GASS10_W1.e", "GASS11_W1.e")], ordered =T, print="all")
#not a good fit.

#two factors with all items
item.cfa(svdat, 
         model=list
         (factor1 = c("GBDEF1_W1.e", "GBDEF5_W1.e", "GBDEF6_W1.e",  "GBDEF7_W1.e","GASS11_W1.e"), 
           factor2 = c("GASS9_W1.e","GASS10_W1.e")), 
         ordered= T,
         missing="fiml", print="all")
#good fit. reported in measures section.

#calculate averages for being defended and joining bullying
svdat$DEF <- item.scores(svdat[, c("GBDEF1_W1.e", "GBDEF5_W1.e", "GBDEF6_W1.e",  "GBDEF7_W1.e", "GASS11_W1.e")])
svdat$JOIN <- item.scores(svdat[, c("GASS9_W1.e","GASS10_W1.e")])

#create new categorical variable so that we have the outcome variables.
svdat <- svdat %>%
  mutate(DEFT = ifelse(DEF == 0, 0, ifelse(DEF >= .01, 1, NA)))
svdat <- svdat %>%
  mutate(JOINT = ifelse(JOIN == 0, 0, ifelse(JOIN >= .01, 1, NA)))

freq_table <- table(svdat$DEFT)
print(freq_table)
#458 out of 755 are being defended. for 11 we do not have values.
freq_table <- table(svdat$JOINT)
print(freq_table)
#for 345, bystanders joined the bullying
#for 46 no values

#----------------------------------------------------
# Cognitions about the cause at W1 and W2
#----------------------------------------------------

# self-blame BLAME3_W1, BLAME5_W1, BLAME8_W1, BLAME11_W1
# bully blame: BLAME1_W1, BLAME4_W1, BLAME10_W1, BLAME12_W1
# situational: BLAME2_W1, BLAME6_W1, BLAME7_W1, BLAME9_W1
# I will focus on self-blame, conform pre-registration.

#factor analysis with one factor for selfblame
item.cfa(svdat[, c("BLAME3_W1", "BLAME5_W1", "BLAME8_W1", "BLAME11_W1")], 
        rescov = list(c("BLAME3_W1", "BLAME11_W1"), c("BLAME5_W1", "BLAME8_W1")),
         print="all", missing = "fiml")
#residual covariances between items 3 and 11 because both contain word 'cool'. and between 5 and 8 because both contain word 'different'.
#good fit but robust fit estimates could not be computed. 

item.cfa(svdat[, c("BLAME1_W1", "BLAME4_W1", "BLAME10_W1", "BLAME12_W1")], 
         rescov = list(c("BLAME1_W1", "BLAME10_W1"), c("BLAME4_W1", "BLAME12_W1")),
         print="all", missing = "fiml")

svdat<-cbind(svdat, rec(svdat[, c("BLAME3_W1", "BLAME5_W1", "BLAME8_W1", "BLAME11_W1")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))
svdat$SBLAME <- item.scores(svdat[, c("BLAME3_W1.e", "BLAME5_W1.e", "BLAME8_W1.e", "BLAME11_W1.e")])

svdat<-cbind(svdat, rec(svdat[, c("BLAME1_W1", "BLAME4_W1", "BLAME10_W1", "BLAME12_W1")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))
svdat$BBLAME <- item.scores(svdat[, c("BLAME1_W1.e", "BLAME4_W1.e", "BLAME10_W1.e", "BLAME12_W1.e")])


#wave 2.


#factor analysis with one factor for selfblame
item.cfa(svdat[, c("BLAME3_W2", "BLAME5_W2", "BLAME8_W2", "BLAME11_W2")], 
         rescov = list(c("BLAME3_W2", "BLAME11_W2"), c("BLAME5_W2", "BLAME8_W2")), cluster = svdat$classID,
         print="all")
#residual covariances between items 3 and 11 because both contain word 'cool'. and between 5 and 8 because both contain word 'different'.

svdat<-cbind(svdat, rec(svdat[, c("BLAME3_W2", "BLAME5_W2", "BLAME8_W2", "BLAME11_W2")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))
svdat$SBLAME2 <- item.scores(svdat[, c("BLAME3_W2.e", "BLAME5_W2.e", "BLAME8_W2.e", "BLAME11_W2.e")])

svdat<-cbind(svdat, rec(svdat[, c("BLAME1_W2", "BLAME4_W2", "BLAME10_W2", "BLAME12_W2")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))
svdat$BBLAME2 <- item.scores(svdat[, c("BLAME1_W2.e", "BLAME4_W2.e", "BLAME10_W2.e", "BLAME12_W2.e")])


#measurement invariance
item.invar(svdat, model = list(time1=c("BLAME3_W1.e", "BLAME5_W1.e", "BLAME8_W1.e", "BLAME11_W1.e"), 
                             time2=c("BLAME3_W2.e", "BLAME5_W2.e", "BLAME8_W2.e", "BLAME11_W2.e")),
                             cluster = "classID",  
                            rescov = list(c("BLAME3_W1.e", "BLAME11_W1.e"), c("BLAME3_W2.e", "BLAME11_W2.e"), 
                                          c("BLAME5_W2.e", "BLAME8_W2.e"),  c("BLAME5_W1.e", "BLAME8_W1.e")),
                            rescov.long=T, long = T, check =F)
# BIC difference: 13687.47 -13670.26
#reported in measures section
item.omega(BLAME3_W2, BLAME5_W2, BLAME8_W2, BLAME11_W2, data = dat, cluster = "classID")
item.omega(BLAME3_W1, BLAME5_W1, BLAME8_W1, BLAME11_W1, data = dat, cluster = "classID")


#------------------------------------------------------
# cognitions about the solution
#------------------------------------------------------

#recode reverse items
svdat$HLP1r_W1 <- item.reverse(svdat$HLP1_W1)
svdat$HLPL5r_W1 <- item.reverse(svdat$HLPL5_W1)

svdat<-as.data.frame(svdat)

item.cfa(svdat, 
         model=list
         (factor1 = c("HLPL3_W1", "HLPL4_W1"), 
           factor2 = c("HLP1r_W1", "HLPL5r_W1"), 
           factor3 = c("HLPL2_W1", "HLPL6_W1")), 
         rescov = list(c("HLPL2_W1", "HLPL3_W1"), c("HLPL2_W1", "HLPL5r_W1"), c("HLPL3_W1", "HLPL6_W1")),
         missing="fiml", print="all")

#recode reverse items
svdat$HLP1r_W2 <- item.reverse(svdat$HLP1_W2)
svdat$HLPL5r_W2 <- item.reverse(svdat$HLPL5_W2)

item.cfa(svdat, 
         model=list
         (factor1 = c("HLPL3_W2", "HLPL4_W2"), 
           factor2 = c("HLP1r_W2", "HLPL5r_W2"), 
           factor3 = c("HLPL2_W2", "HLPL6_W2")), 
         rescov = list(c("HLPL2_W2", "HLPL6_W2"), c("HLP1r_W2", "HLPL5r_W2"), c("HLPL3_W2", "HLPL4_W2")),
         missing="fiml", print="all")

item.invar(svdat, model = list(time1=c("HLPL3_W1", "HLPL4_W1"), 
                               time2=c("HLPL3_W2", "HLPL4_W2")),
           cluster = "classID",  
           rescov.long=T, long = T, check= F)
#does not converge, probably because only two items. So for this one I do not report MI.

#I made a spss file so that with mplus I can do efa
setsource()
newfile<-svdat

newfile[is.na(newfile)] <- -99
write.sav(newfile, "svdat_mplus2032025efa.sav")
cor.matrix(HLPL3_W1, HLPL4_W1, HLP1_W1, HLPL5_W1,HLPL2_W1, HLPL6_W1, data=svdat)
cor.matrix(HLPL3_W2, HLPL4_W2, HLP1_W2, HLPL5_W2,HLPL2_W2, HLPL6_W2, data=svdat)
#correlations vary from .35 to .43 - not the highest.
cor.matrix(HLPL3_W1, HLPL4_W1, HLP1_W1, HLPL5_W1,HLPL2_W1, HLPL6_W1, data=dat)
cor.matrix(HLPL3_W2, HLPL4_W2, HLP1_W2, HLPL5_W2,HLPL2_W2, HLPL6_W2, data=dat)
#in full sample it is higher, .41 - .55)

#recode so that zero is there
svdat<-cbind(svdat, rec(svdat[, c("HLPL3_W2", "HLPL4_W2", "HLP1_W2", "HLPL5_W2","HLPL2_W2", "HLPL6_W2")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))
svdat<-cbind(svdat, rec(svdat[, c("HLPL3_W1", "HLPL4_W1", "HLP1_W1", "HLPL5_W1","HLPL2_W1", "HLPL6_W1")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))


svdat$EXTSOL <- item.scores(svdat[, c("HLPL2_W1.e", "HLPL6_W1.e")])
svdat$INTSOL <- item.scores(svdat[, c("HLPL3_W1.e", "HLPL4_W1.e")])
svdat$HLPLS <- item.scores(svdat[, c("HLP1_W1.e", "HLPL5_W1.e")])

svdat$EXTSOL2 <- item.scores(svdat[, c("HLPL2_W2.e", "HLPL6_W2.e")])
svdat$INTSOL2 <- item.scores(svdat[, c("HLPL3_W2.e", "HLPL4_W2.e")])
svdat$HLPLS2 <- item.scores(svdat[, c("HLP1_W2.e", "HLPL5_W2.e")])

#depression
svdat <- svdat %>%
  mutate(MDDS1_W1 = recode(MDDS1_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3),
         MDDS2_W1 = recode(MDDS2_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3),
         MDDS3_W1 = recode(MDDS3_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3),
         MDDS4_W1 = recode(MDDS4_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3),
         MDDS5_W1 = recode(MDDS5_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3),
         MDDS6_W1 = recode(MDDS6_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3),
         MDDS7_W1 = recode(MDDS7_W1, `1` = 0, `2` = 1, `3` = 2, `4` = 3))

svdat<-cbind(svdat, rec(svdat[, c("MDDS1_W1", "MDDS2_W1", "MDDS3_W1", "MDDS4_W1","MDDS5_W1", "MDDS6_W1", "MDDS7_W1")] ,spec = "1 = 0; 2 = 1; 3 = 2; 4 =3"))

item.cfa(svdat[, c("MDDS1_W1.e", "MDDS2_W1.e", "MDDS3_W1.e",  "MDDS6_W1.e", "MDDS7_W1.e")], rescov = list(c("MDDS1_W1.e", "MDDS2_W1.e"), c("MDDS3_W1.e", "MDDS1_W1.e"),  c("MDDS3_W1.e", "MDDS7_W1.e")), cluster= svdat$classID, print="all")

#reliability without item 4
item.omega(MDDS1_W1, MDDS2_W1, MDDS3_W1, MDDS6_W1, MDDS7_W1, data = svdat, cluster = "classID")


svdat$DEPT1 <- item.scores(svdat[, c("MDDS1_W1.e", "MDDS2_W1.e", "MDDS3_W1.e",   "MDDS6_W1.e", "MDDS7_W1.e")])




#--------------------------------------------------------------
# Gender
#--------------------------------------------------------------
svdat <- svdat %>%
  mutate(gender = case_when(
    gender == 2 ~ 0,
    gender == 3 ~ NA_real_,
    TRUE ~ gender
  ))
genderfreq<-freq(gender, data=svdat)
genderfreq
#girls are refcat.

#correlations

#correlations, Table 1
cor_pearson <- cor.matrix(svdat[,c("JOINT", "DEFT", "VICT1", "VICT2", "SBLAME", "SBLAME2",
                                   "INTSOL", "INTSOL2", "EXTSOL",  "EXTSOL2", 
                                   "HLPLS", "HLPLS2",   
                                    "gender", "age2_w1", "DEPT1")],
                          sig = TRUE,
                          write = "Correlations_pearson_20032025.xlsx")

cor_kendall <- cor.matrix(svdat[,c("JOINT", "DEFT",  "VICT1", "VICT2", "SBLAME", "SBLAME2",
                                   "INTSOL", "INTSOL2", "EXTSOL",  "EXTSOL2", 
                                   "HLPLS", "HLPLS2",   
                                   "gender", "age2_w1")],
                          method="kendall-b", sig = TRUE,
                          write = "Correlations_kendall_final.xlsx")

cor_spearman <- cor.matrix(svdat[,c("JOINT", "DEFT", "VICT1", "VICT2", "SBLAME", "SBLAME2",
                                    "INTSOL", "INTSOL2", "EXTSOL",  "EXTSOL2", 
                                    "HLPLS", "HLPLS2",   
                                    "gender", "age2_w1")],
                           method="spearman",
                           sig = TRUE,
                           write = "Correlations_spearman_final.xlsx")

#--------------------------------------------
#Table 1
#--------------------------------------------
descript(JOINT, DEFT, VICT1, VICT2, SBLAME, SBLAME2,
         INTSOL, INTSOL2, EXTSOL, EXTSOL2, 
         HLPLS, HLPLS2,   
         gender, age2_w1, DEPT1, data=svdat)
library(dplyr)
library(psych)

# Descriptives for students scoring 1 vs. 0 on JOINT
joint_1 <- svdat %>% filter(JOINT == 1)
joint_0 <- svdat %>% filter(JOINT == 0)

# Descriptives for students scoring 1 vs. 0 on DEFT
deft_1 <- svdat %>% filter(DEFT == 1)
deft_0 <- svdat %>% filter(DEFT == 0)

# Variables of interest
vars <- c("JOINT", "DEFT", "VICT1", "VICT2", "SBLAME", "SBLAME2", 
          "INTSOL", "INTSOL2", "EXTSOL", "EXTSOL2", "HLPLS", "HLPLS2", 
          "gender", "age2_w1")

# Generate descriptives
describe(joint_1[, vars])
describe(joint_0[, vars])
describe(deft_1[, vars])
describe(deft_0[, vars])

#cross-sectional results

# regression models
require(lavaan)

#--------------------------------------------
#Table 2 
#--------------------------------------------
table2 <- "SBLAME ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1
           INTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1
           EXTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1
           HLPLS ~ gender + age2_w1 + JOINT + DEFT + VICT1+ DEPT1" 

table2.fit <- sem(table2, data = svdat, meanstructure = TRUE,  fixed.x=FALSE, estimator = "ML", missing = "FIML", cluster= "classID")

summary(table2.fit, fit.measures = T, standardized = T, rsquare=T)

standardizedSolution(table2.fit, type="std.all")
standardizedSolution(table2.fit, type = "std.y")


#then, check cross-sectional interactions (not reported)

#should first center vic
svdat$vicdef <- svdat$JOINT * svdat$VICT1
svdat$vicjoin <- svdat$DEFT * svdat$VICT1

table2 <- "SBLAME ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
           INTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
           EXTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
           HLPLS ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin"

table2.fit <- sem(table2, data = svdat, meanstructure = TRUE,  fixed.x=FALSE, estimator = "ML", missing = "FIML")

summary(table2.fit, fit.measures = T, standardized = T, rsquare=T)

standardizedSolution(table2.fit, type="std.all")



table2 <- "SBLAME ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
           INTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
           EXTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
           HLPLS ~ gender + age2_w1 + JOINT + DEFT + VICT1 +vicdef +vicjoin
"

table2.fit <- sem(table2, data = svdat, meanstructure = TRUE,  fixed.x=FALSE, estimator = "ML", missing = "FIML")

summary(table2.fit, fit.measures = T, standardized = T, rsquare=T)

standardizedSolution(table2.fit, type="std.all")



#additional analyses R1
library(dplyr)

# Select only the columns needed for merging
vicprev_class <- dat %>%
  select(classID, vicprev) %>%
  distinct()  # ensure one row per classID

# Merge vicprev into svdat, keeping all cases in svdat
svdat <- svdat %>%
  left_join(vicprev_class, by = "classID")

#based on reviewer comment erbij pPNFR_W1_received
table2 <- "SBLAME ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1 + pPNFR_W1_received
           INTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1 + pPNFR_W1_received
           EXTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1 + pPNFR_W1_received
           HLPLS ~ gender + age2_w1 + JOINT + DEFT + VICT1+ DEPT1 + pPNFR_W1_received
           SBLAME  ~~ INTSOL + EXTSOL + HLPLS
           INTSOL ~~ EXTSOL + HLPLS
           EXTSOL ~~ HLPLS
" 

table2.fit <- sem(table2, data = svdat, meanstructure = TRUE,  fixed.x=FALSE, estimator = "ML", missing = "FIML", cluster= "classID")

summary(table2.fit, fit.measures = T, standardized = T, rsquare=T)



#based on reviewer comment erbij pPNFR_W1_received
table2 <- "SBLAME ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1 + vicprev.x
           INTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1 + vicprev.x
           EXTSOL ~ gender + age2_w1 + JOINT + DEFT + VICT1 + DEPT1 + vicprev.x
           HLPLS ~ gender + age2_w1 + JOINT + DEFT + VICT1+ DEPT1 + vicprev.x
           SBLAME  ~~ INTSOL + EXTSOL + HLPLS
           INTSOL ~~ EXTSOL + HLPLS
           EXTSOL ~~ HLPLS
" 

table2.fit <- sem(table2, data = svdat, meanstructure = TRUE,  fixed.x=FALSE, estimator = "ML", missing = "FIML", cluster= "classID")

summary(table2.fit, fit.measures = T, standardized = T, rsquare=T)

svdat$vicpreval <- svdat$vicprev.x 

#-------------------------------------------------
# Table 2
#stdy standardization for categorical estimators
#---------------------------------------------
# Step 1: Get unstandardized estimates
est <- parameterEstimates(table2.fit)

# Step 2: Define your outcomes and predictors
outcomes <- c("SBLAME", "INTSOL", "EXTSOL", "HLPLS")
predictors <- c("gender", "JOINT", "DEFT")

# Step 3: Calculate SDs of each outcome variable
sds <- sapply(outcomes, function(var) sd(svdat[[var]], na.rm = TRUE))

# Step 4: Loop to calculate std.y betas
std_y_betas <- data.frame()

for (outcome in outcomes) {
  for (predictor in predictors) {
    beta <- est$est[est$lhs == outcome & est$rhs == predictor & est$op == "~"]
    sd_y <- sds[outcome]
    std_y_beta <- beta / sd_y
    
    std_y_betas <- rbind(std_y_betas, data.frame(
      Outcome = outcome,
      Predictor = predictor,
      Unstd_Beta = beta,
      SD_Outcome = round(sd_y, 3),
      StdY_Beta = round(std_y_beta, 3)
    ))
  }
}

# View the result
print(std_y_betas)


setsource()
newfile<-svdat1

newfile[is.na(newfile)] <- -99
write.sav(newfile, "svdat_mplus2032025.sav")


#--------------------------------------------
#Missing data - reported in analytic section
#--------------------------------------------
 
svdat <- svdat %>%
  mutate(complete= ifelse(!is.na(DEFT) &  !is.na(VICT1) & !is.na(VICT2) & 
                            !is.na(SBLAME) & !is.na(SBLAME2) & !is.na(INTSOL) &
                            !is.na(INTSOL2) & !is.na(EXTSOL) & !is.na(EXTSOL2) &
                            !is.na(HLPLS) & !is.na(HLPLS2) & 
                            !is.na(gender) & !is.na(age2_w1), 1, 0))

svdat$missing_count <- rowSums(is.na(svdat[, c("DEFT", "VICT1", "VICT2",  
                                               "SBLAME", "SBLAME2", "INTSOL",         
                                               "INTSOL2", "EXTSOL", "EXTSOL2",
                                               "HLPLS", "HLPLS2", 
                                               "gender", "age2_w1")]))

freqmissingcount<- freq(svdat$missing_count)
freqmissingcount

#freq
frq<- freq(svdat$complete)
frq


# Create a function that calculates t-test results and SD for each variable
t_test_results <- lapply(svdat[, c("DEFT", "VICT1", "VICT2",  
                                   "SBLAME", "SBLAME2", "INTSOL",         
                                   "INTSOL2", "EXTSOL", "EXTSOL2",
                                   "HLPLS", "HLPLS2", 
                                   "gender", "age2_w1")], function(x) {
                                     # Split data by complete vs. incomplete cases
                                     complete_data <- x[svdat$complete == 1]
                                     incomplete_data <- x[svdat$complete == 0]
                                     
                                     # Perform t-test
                                     test <- t.test(complete_data, incomplete_data)
                                     
                                     # Calculate means and standard deviations for both groups
                                     means <- c(mean_complete = mean(complete_data, na.rm = TRUE), 
                                                mean_incomplete = mean(incomplete_data, na.rm = TRUE))
                                     sds <- c(sd_complete = sd(complete_data, na.rm = TRUE), 
                                              sd_incomplete = sd(incomplete_data, na.rm = TRUE))
                                     
                                     # Combine t-test results with means and SDs
                                     list(
                                       t_test = test,
                                       means = means,
                                       sds = sds
                                     )
                                   })

# Print the results
t_test_results

#--------------------------------------------
# Descriptives nr of students decreased or increased
#--------------------------------------------
# To quantify how much more likely someone is to have a 1 on vicdif_binary if they scored 1 on DEFT, 
#I can calculate the odds ratio:
install.packages("epitools")
library(epitools)
tab <- table(svdat$DEFT, svdat$vicdif_binary)

#of all people that decreased, how many were defended?
prop.table(tab, 2)

#how many in the group of defending did decrease versus did not
prop.table(tab, 1)
prop.test(tab[,2], margin.table(tab, 1))  # Compares proportions for decrease (vicdif_binary = 1)

# Run Chi-squared test
chisq.test(tab)
oddsratio(tab)

svdat %>%
     group_by(gender) %>%
     summarise(
         mean_HLPLS = mean(HLPLS, na.rm = TRUE),
         mean_HLPLS2 = mean(HLPLS2, na.rm = TRUE),
         n = n()
     )
svdat %>%
  group_by(JOINT) %>%
  summarise(
    mean_HLPLS = mean(HLPLS, na.rm = TRUE),
    mean_HLPLS2 = mean(HLPLS2, na.rm = TRUE),
    n = n()
  )

# Create the table
tab <- table(svdat$DEFT, svdat$vicdif_binary)

# Run Chi-squared test
chisq.test(tab)

# Compare proportion of "1"s (i.e., decrease) across DEFT groups
prop.test(tab[, 2], margin.table(tab, 1))

