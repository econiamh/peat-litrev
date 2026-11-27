#Code ----
#Niamh Gurrin, Github: econiamh
#This code is designed to create and apply weighting algorithm to restoration
#           peatland water quality data
#To do so it will:
#Create weighting scores for each study - iterate x10
#Create a matrix of 1,0,-1 for each parameter based on whether it increases,
#           decreases, does not change due to restoration
#Apply the weighting score to the matrix
#Group the parameters based on their effect on water quality
#Explore & plot the results
#1. Libraries ----
#import the following libraries needed
library(tidyverse)
library(RColorBrewer)
library(ggplot2)
library(ggnewscale)
library(dplyr)
library(moonBook)
library(devtools)
library(webr) #need to load this for PieDonut functionality
library(treemap)
library(patchwork)
library(readxl)
library(networkD3)
library(ggforce)
library(ggbeeswarm)
library(webshot)
library(htmlwidgets)


#2. Read in data ----
#set working directory
setwd("C:/Users/niamh/OneDrive - University of Edinburgh/Lit Review")
#read in overall effect csv
litrev <- read_excel("restlitrevdata-V5c.xlsx", sheet = "overall")
#read in immediate effect .csv
#This is an extra for papers that have both an immediate and lag effect to separate the two datasets
litrevim <- read_excel("restlitrevdata-V5c.xlsx", sheet = "imm")
#read in .csv detailing which parameters lead to an improvement/ disimprovement in WQ
wqch <- read_excel("restlitrevdata.xlsx", sheet = "imp")
#read in parameter names .txt to change them
ParamNames <- read.table(file = "C:/Users/niamh/OneDrive - University of Edinburgh/Lit Review/abbrev.txt", header = TRUE, dec = ".") 


#Check data read in
summary(litrev)
dim(litrev)
ParamNames

summary(litrevim)
dim(litrevim)
#3. Data cleaning ----
#Changing variable types
#character --> factor
litrev <- litrev %>%
  mutate(across(c(Paper, Author, Study.Type, Aim, Peat.type, Country, Restoration.type, Method,
                  BACI, DRN, OP, DRP, Al, Zn, K, Fe, S, P, Mn, Na, Ca, POM, TP, NO2.N, Method,
                  Mitigation.strategies, BACI, DRN), as.factor))
# Immediate lit review df --> litrevim
#Immediate often shortened to 'im' in code
#Changing variable type
litrevim <- litrevim %>%
  mutate(across(c(Paper, Author, Study.Type, Aim, Peat.type, Country, Restoration.type, Method,
                  BACI, DRN, OP, DRP, Al, Zn, K, Fe, S, P, Mn, Na, Ca, POM, TP, NO2.N, Method,
                  Mitigation.strategies, BACI, DRN, Timescale..yrs.), as.factor))

#
rev <- litrev

#the param names in the csv file
FileNames <- colnames(rev)[36:96]

#matching them
Pos <- match(FileNames, ParamNames[,1]) 
ParamNames[Pos,]

##Combining upstream/downstream with degraded/natural restored
#Although UD/ DNR are dif methodologies, this allows to mix and view together
rev$DRN <- as.character(rev$DRN)

#Making DRN NAs read properly by R
rev$DRN[rev$DRN == "NA"] <- NA

# Define function to combine rows into DRN-UD
combinemethodologies <- function(rev) {
  # Create the new column 'degraded natural restored & upstream, downstream'
  rev$DRNUD <- ifelse(!is.na(rev$DRN), rev$DRN, rev$UD)
  
  # Return the modified dataframe
  return(rev)
}

#apply funct
rev <- combinemethodologies(rev)

rev$DRNUD <- as.factor(rev$DRNUD)

summary(rev$DRNUD)

#applyfunct im
#Although UD/ DNR are dif methodologies, this allows to mix and view together
litrevim$DRN <- as.character(litrevim$DRN)
#Making DRN NAs read properly by R
litrevim$DRN[litrevim$DRN == "NA"] <- NA
# Define function to combine rows into DRN-UD
combinemethodologiesim <- function(litrevim) {
  # Create the new column 'degraded natural restored & upstream, downstream'
  litrevim$DRNUD <- ifelse(!is.na(litrevim$DRN), litrevim$DRN, litrevim$UD)
  
  # Return the modified dataframe
  return(litrevim)
}

#apply funct
litrevim <- combinemethodologiesim(litrevim)

litrevim$DRNUD <- as.factor(litrevim$DRNUD)

summary(litrevim$DRNUD)

#4. timescale exploration ----
#lag df
#change class
rev <- rev %>%
  mutate(across(c(Timescale..yrs., Length.of.sampling.post.restoration..yrs., Time.post.restoration, ), as.numeric))

#printing data to explore timeframes
print(data.frame(rev$Author, rev$Time.post.restoration, rev$Length.of.sampling.post.restoration..yrs.))
summary(rev$Time.post.restoration)
summary(rev$Length.of.sampling.post.restoration..yrs.)

# Making Restoration time & avoiding NAs
rev$Restoration.time <- with(rev, ifelse(is.na(Time.post.restoration), 0, Time.post.restoration) +
                               ifelse(is.na(Length.of.sampling.post.restoration..yrs.), 0, Length.of.sampling.post.restoration..yrs.))

rev <- rev %>%
  mutate(
    Effect = cut(
      Restoration.time,
      breaks = c(0, 1, Inf), # Define your intervals
      labels = c("Immediate", "Lag"), # Assign a unique number to each group
      right = FALSE))

rev$Effect <- as.factor(rev$Effect)

#printing data to explore restoration time
print(data.frame(rev$Author, rev$Restoration.time, rev$Effect))

#im df
litrevim$Effect <- as.factor(litrevim$Effect)

#printing data to explore restoration time
print(data.frame(litrevim$Author, litrevim$Effect))



###4.1 Create df for lag effects ----
#taking out immediate effects to get just lag
revlg <- rev %>%
  filter(Effect != "Immediate")

###4.2 Create df for im effects----
revimm <- rev %>%
  filter(Effect != "Lag")

#Modify beforehand
revimm$Timescale..yrs.<- as.numeric(revimm$Timescale..yrs.)
revimm$No.of.Sampling.Points <- as.integer(revimm$No.of.Sampling.Points)
#Take out restoration time from lag df
revchk <- subset(revimm, select = -c(Restoration.time))

#put dfs together
revim <- rbind(revchk, litrevim)


###4.3 Create df just for overall papers ----
dim(rev)
#5. Data Exploration ----
### 5.1 lag----
revlg <- revlg %>%
  mutate(across(c(Paper, Author, Study.Type, Aim, Peat.type, Country, Restoration.type, Method,
                  BACI, DRN, Temp, pH, Conductivity, TDS, DO, Alkalinity, Salinity, TC, DOC, DIC,	POC,	POM,	CPOM,
                  FPOM,	Colour,	D50,	SUVA,	E2.E3,	E2.E4,	E4.E6,	Abs400,	Flow.weighted.Abs400,	S275.295,	S350.400,
                  C.C,	NH4..N,	TAN,	TP,	TRP,	SRP,	OP,	DRP,	MRP,	TDN,	TON,	DIN,	NO3.,	NO2.N,
                  SO42.,	Turbidity,	SPM,	ANC,	BOD,	Dissolved.CH4,	Dissolved.CO2,	Sediment, Suspended.Solids,	Al,	Zn,	K,
                  Fe,	S,	P,	Mn,	Mg,	Na,	Ca, Si,	Cl, OP, DRP, Al, Zn, K, Fe, S, P, Mn, Na, Ca, POM, TP, NO2.N, Cu,
                  Conclusion, Sig.results), as.factor))

summary(revlg)

#deleting any parameters that weren't even measured once in the papers of interest
revlg <- revlg[, !(names(revlg) %in% c("TDS", "Salinity", "E2.E3", "E2.E4", "S275.295", "S350.400", "TAN", "BOD", "NO2.N", "P"))]

summary(revlg)

#deleting any parameters that weren't measured 2x in the papers of interest
revlg <- revlg[, !(names(revlg) %in% c("TC", "POM", "CPOM", "FPOM", "D50", "SUVA", "E4.E6", "Abs400", "Flow.weighted.Abs400", "C.C", "MRP",
                                 "DIN", "Turbidity", "SPM", "ANC", "Sediment", "Cu", "DRP", "Dissolved.CH4", "Dissolved.CO2"))]

summary(revlg)
colnames(revlg)
ncol(revlg)

### 5.2 im----
revim <- revim %>%
  mutate(across(c(Paper, Author, Study.Type, Aim, Peat.type, Country, Restoration.type, Method,
                  BACI, DRN, Temp, pH, Conductivity, TDS, DO, Alkalinity, Salinity, TC, DOC, DIC,	POC,	POM,	CPOM,
                  FPOM,	Colour,	D50,	SUVA,	E2.E3,	E2.E4,	E4.E6,	Abs400,	Flow.weighted.Abs400,	S275.295,	S350.400,
                  C.C,	NH4..N,	TAN,	TP,	TRP,	SRP,	OP,	DRP,	MRP,	TDN,	TON,	DIN,	NO3.,	NO2.N,
                  SO42.,	Turbidity,	SPM,	ANC,	BOD,	Dissolved.CH4,	Dissolved.CO2,	Sediment, Suspended.Solids,	Al,	Zn,	K,
                  Fe,	S,	P,	Mn,	Mg,	Na,	Ca, Si,	Cl, OP, DRP, Al, Zn, K, Fe, S, P, Mn, Na, Ca, POM, TP, NO2.N, Cu,
                  Conclusion, Sig.results), as.factor))
summary(revim)

#deleting any parameters that weren't measured once in the papers of interest
revim <- revim[, !(names(revim) %in% c("TDS", "Alkalinity","Salinity", "TC", "DIC", "CPOM", "FPOM", "D50", "E2.E3", "E2.E4", "E4.E6", "S275.295", "S350.400",
                                 "Abs400", "Flow.weighted.Abs400", "C.C", "TAN", "DRP",
                                 "TDN", "DIN", "NO3.", "NO2.N", "BOD", "Dissolved.CH4", "Dissolved.CO2", "Sediment",
                                 "Phenolics", "Pentose..hexose..soil.", "Si", "Cl", "Cu"))]

dim(revim)

### 5.3 rev----
#Change class to factor
rev <- rev %>%
  mutate(across(c(Paper, Author, Study.Type, Aim, Peat.type, Country, Restoration.type, Method,
                  BACI, DRN, Temp, pH, Conductivity, TDS, DO, Alkalinity, Salinity, TC, DOC, DIC,	POC,	POM,	CPOM,
                  FPOM,	Colour,	D50,	SUVA,	E2.E3,	E2.E4,	E4.E6,	Abs400,	Flow.weighted.Abs400,	S275.295,	S350.400,
                  C.C,	NH4..N,	TAN,	TP,	TRP,	SRP,	OP,	DRP,	MRP,	TDN,	TON,	DIN,	NO3.,	NO2.N,
                  SO42.,	Turbidity,	SPM,	ANC,	BOD,	Dissolved.CH4,	Dissolved.CO2,	Sediment, Suspended.Solids,	Al,	Zn,	K,
                  Fe,	S,	P,	Mn,	Mg,	Na,	Ca, Si,	Cl, OP, DRP, Al, Zn, K, Fe, S, P, Mn, Na, Ca, POM, TP, NO2.N, Cu,
                  Conclusion, Sig.results), as.factor))

summary(rev)

#6. Weighting algorithm creation ----
### 6.1 lag ----
#This code creates and applies the weighting algorithm

#changing class
revlg$No.of.Sampling.Points <- as.integer(revlg$No.of.Sampling.Points)
revlg$Timescale..yrs. <- as.numeric(as.character(revlg$Timescale..yrs.))
revlg$Significance.level <- as.factor(revlg$Significance.level)

# Define your modifier values for each component
methodology_score <- c(BACI = 1, BA = 0.5, CI = 0.5)
sig_level_mod <- c('0.001' = 0.999, '0.01' = 0.99,  '0.05' = 0.95, "Not given" = 0.8)
freq_mod <- c(Weekly= 1, Biweekly = 1, Monthly= 0.7, Seasonally= 0.3, "Not given" = 0.05)

#apply significance level modifier
revlg <- revlg %>%
  mutate(Sig_Modifier = ifelse(Significance.level %in% names(sig_level_mod), 
                               sig_level_mod[as.character(Significance.level)], NA))

#assigning weight to Frequency score
revlg$Sampling.freq.score <- freq_mod[revlg$Sampling.Frequency]
revlg$Sampling.freq.score <- as.numeric(revlg$Sampling.freq.score)

#assigning weight to the timescale of sampling
revlg <- revlg %>%
  mutate(
    TimeScore = Timescale..yrs.*0.1)


#assigning weight to the number of sampling locations
revlg <- revlg %>%
  mutate(
    SamplingGroup = cut(
      No.of.Sampling.Points,
      breaks = c(-Inf, 2, 4, 8, 10, 14, Inf), # Define your intervals
      labels = c(0.05, 0.16, 0.5, 0.72, 0.88, 1.0), # Assign a unique number to each group
      right = FALSE                             # Specify if intervals are closed on the right (use FALSE as per your requirement)
    )
  )

revlg$SamplingGroup <- as.numeric(as.character(revlg$SamplingGroup))

#assigning a weight to the ratio between controls & interventions
revlg$cntrlint <- revlg$Control /revlg$Intervention

revlg <- revlg %>%
  mutate(
    CntrlIntScore = cut(
      cntrlint,
      breaks = c(-Inf, 0.2, 0.4, 0.8, 2.5, Inf), # Define your intervals
      labels = c(0.5, 0.75, 0.9, 1.0, 0.5), # Assign a unique number to each group
      right = FALSE                             # Specify if intervals are closed on the right (use FALSE as per your requirement)
    )
  )

revlg$CntrlIntScore <- as.numeric(as.character(revlg$CntrlIntScore)) #must do to get as number

#generate methodology score
revlg$CleanMethodology = gsub("[()]", "", revlg$BACI) %>% # Remove any parentheses
  toupper()  # Convert to uppercase for consistency
revlg$MethodologyScore = methodology_score[revlg$CleanMethodology]
revlg$MethodologyScore <- as.numeric(revlg$MethodologyScore)

#weight check
revlg$weightchk <- revlg$MethodologyScore*revlg$Sig_Modifier*0.5 +
  revlg$TimeScore*revlg$Sampling.freq.score*0.25+
  revlg$SamplingGroup *revlg$CntrlIntScore*0.25


# assigning scores to the appropriate of data analysis methods
# iteration code - analysis iterated x10
# Calculate the weight score for each row
Weights <- data.frame(Weighting = c(1,2,3,4,5,6,7,8,9,10), Methodology = c(0.5, 0.4, 0.3, 0.3, 0.4, 0.4, 0.2, 0.25, 0.25, 0.5), Timescale = c(0.25, 0.3, 0.4, 0.3, 0.4, 0.2, 0.4, 0.5, 0.25, 0.2), Coverage = c(0.25, 0.3, 0.3, 0.4, 0.2, 0.4, 0.4, 0.25, 0.5, 0.3))
WeightRuns <- lapply(Weights$Weighting, function(banana){
  WeightCalc <- revlg %>%
    rowwise() %>%
    mutate(
      CleanMethodology = gsub("[()]", "", BACI) %>% # Remove any parentheses
        toupper(),  # Convert to uppercase for consistency
      Weight = methodology_score[CleanMethodology]*Sig_Modifier*Weights[banana, "Methodology"]+
        TimeScore*Sampling.freq.score*Weights[banana, "Timescale"]+
        SamplingGroup *CntrlIntScore*Weights[banana, "Coverage"]
    ) %>%
    ungroup()
  
  #in the above chunk, where you want to call 'timescale weight' (e.g. 0.5) Weights[banana, "Timescale"]
  
  WeightCalc$WeightRun <- banana
  return(WeightCalc)
})

revwtdif <- bind_rows(WeightRuns)

print(data.frame(Author = revwtdif$Author, Methodology = revwtdif$BACI, Weight = revwtdif$Weight))
print(data.frame(Author = revwtdif$Author, DNR = revwtdif$DRN, Methodology = revwtdif$BACI, Weight = revwtdif$Weight))
print(data.frame(Author = revwtdif$Author, revwtdif$No.of.Sampling.Points, revwtdif$SamplingGroup, Weight = revwtdif$Weight))


#deleting unnecessary colunms from df post-weighting
revwtdif <- revwtdif[, !(names(revwtdif) %in% c("Aim", "Peat type", "Study.Type", "DNR_Modifier","SamplingGroup","CleanMethodology", "cntrlint", "CntrlIntScore", "SamplingGroup * CntrlIntScore" ))]

#so this code takes revwtdif & makes it rev
###Only do this if you're happy with the output from revwtdif & do not have to go back to rev
revlg <- revwtdif

### 6.2 im ----
#This code creates and applies the weighting algorithm

#changing class
revim$No.of.Sampling.Points <- as.integer(revim$No.of.Sampling.Points)
revim$Timescale..yrs. <- as.numeric(as.character(revim$Timescale..yrs.))
revim$Significance.level <- as.factor(revim$Significance.level)

# Define your modifier values for each component
methodology_score <- c(BACI = 1, BA = 0.5, CI = 0.5)
sig_level_mod <- c('0.001' = 0.999, '0.01' = 0.99,  '0.05' = 0.95, "Not given" = 0.8)
freq_mod <- c(Weekly= 1, Biweekly = 1, Monthly= 0.7, Seasonally= 0.3, "Not given" = 0.05)

#apply significance level modifier
revim <- revim %>%
  mutate(Sig_Modifier = ifelse(Significance.level %in% names(sig_level_mod), 
                               sig_level_mod[as.character(Significance.level)], NA))

#assigning weight to Frequency score
revim$Sampling.freq.score <- freq_mod[revim$Sampling.Frequency]
revim$Sampling.freq.score <- as.numeric(revim$Sampling.freq.score)

#assigning weight to the timescale of sampling
revim <- revim %>%
  mutate(
    TimeScore = Timescale..yrs.*0.1)


#assigning weight to the number of sampling locations
revim <- revim %>%
  mutate(
    SamplingGroup = cut(
      No.of.Sampling.Points,
      breaks = c(-Inf, 2, 4, 8, 10, 14, Inf), # Define your intervals
      labels = c(0.05, 0.16, 0.5, 0.72, 0.88, 1.0), # Assign a unique number to each group
      right = FALSE                             # Specify if intervals are closed on the right (use FALSE as per your requirement)
    )
  )

revim$SamplingGroup <- as.numeric(as.character(revim$SamplingGroup))

#assigning a weight to the ratio between controls & interventions
revim$cntrlint <- revim$Control /revim$Intervention

revim <- revim %>%
  mutate(
    CntrlIntScore = cut(
      cntrlint,
      breaks = c(-Inf, 0.2, 0.4, 0.8, 2.5, Inf), # Define your intervals
      labels = c(0.5, 0.75, 0.9, 1.0, 0.5), # Assign a unique number to each group
      right = FALSE                             # Specify if intervals are closed on the right (use FALSE as per your requirement)
    )
  )

revim$CntrlIntScore <- as.numeric(as.character(revim$CntrlIntScore)) #must do to get as number

#generate methodology score
revim$CleanMethodology = gsub("[()]", "", revim$BACI) %>% # Remove any parentheses
  toupper()  # Convert to uppercase for consistency
revim$MethodologyScore = methodology_score[revim$CleanMethodology]
revim$MethodologyScore <- as.numeric(revim$MethodologyScore)

#weight check
revim$weightchk <- revim$MethodologyScore*revim$Sig_Modifier*0.5 +
  revim$TimeScore*revim$Sampling.freq.score*0.25+
  revim$SamplingGroup *revim$CntrlIntScore*0.25


# assigning scores to the appropriate of data analysis methods
# iteration code - analysis iterated x10
# Calculate the weight score for each row
Weights <- data.frame(Weighting = c(1,2,3,4,5,6,7,8,9,10), Methodology = c(0.5, 0.4, 0.3, 0.3, 0.4, 0.4, 0.2, 0.25, 0.25, 0.5), Timescale = c(0.25, 0.3, 0.4, 0.3, 0.4, 0.2, 0.4, 0.5, 0.25, 0.2), Coverage = c(0.25, 0.3, 0.3, 0.4, 0.2, 0.4, 0.4, 0.25, 0.5, 0.3))
WeightRuns <- lapply(Weights$Weighting, function(banana){
  WeightCalc <- revim %>%
    rowwise() %>%
    mutate(
      CleanMethodology = gsub("[()]", "", BACI) %>% # Remove any parentheses
        toupper(),  # Convert to uppercase for consistency
      Weight = methodology_score[CleanMethodology]*Sig_Modifier*Weights[banana, "Methodology"]+
        TimeScore*Sampling.freq.score*Weights[banana, "Timescale"]+
        SamplingGroup *CntrlIntScore*Weights[banana, "Coverage"]
    ) %>%
    ungroup()
  
  #in the above chunk, where you want to call 'timescale weight' (e.g. 0.5) Weights[banana, "Timescale"]
  
  WeightCalc$WeightRun <- banana
  return(WeightCalc)
})

revwtdif <- bind_rows(WeightRuns)

print(data.frame(Author = revwtdif$Author, Methodology = revwtdif$BACI, Weight = revwtdif$Weight))
print(data.frame(Author = revwtdif$Author, DNR = revwtdif$DRN, Methodology = revwtdif$BACI, Weight = revwtdif$Weight))
print(data.frame(Author = revwtdif$Author, revwtdif$No.of.Sampling.Points, revwtdif$SamplingGroup, Weight = revwtdif$Weight))


#so this code takes revwtdif & makes it revim
###Only do this if you're happy with the output from revwtdif & do not have to go back to rev
revim <- revwtdif

#deleting unnecessary colunms from df post-weighting
revim <- revim[, !(names(revim) %in% c("Aim", "Peat type", "Study.Type", "DNR_Modifier","SamplingGroup","CleanMethodology", "cntrlint", "CntrlIntScore", "SamplingGroup * CntrlIntScore" ))]


### 6.3 rev ----
#This code creates and applies the weighting algorithm

#changing class
rev$No.of.Sampling.Points <- as.integer(rev$No.of.Sampling.Points)
rev$Timescale..yrs. <- as.numeric(as.character(rev$Timescale..yrs.))
rev$Significance.level <- as.factor(rev$Significance.level)

# Define your modifier values for each component
methodology_score <- c(BACI = 1, BA = 0.5, CI = 0.5)
sig_level_mod <- c('0.001' = 0.999, '0.01' = 0.99,  '0.05' = 0.95, "Not given" = 0.8)
freq_mod <- c(Weekly= 1, Biweekly = 1, Monthly= 0.7, Seasonally= 0.3, "Not given" = 0.05)

#apply significance level modifier
rev <- rev %>%
  mutate(Sig_Modifier = ifelse(Significance.level %in% names(sig_level_mod), 
                               sig_level_mod[as.character(Significance.level)], NA))

#assigning weight to Frequency score
rev$Sampling.freq.score <- freq_mod[rev$Sampling.Frequency]
rev$Sampling.freq.score <- as.numeric(rev$Sampling.freq.score)

#assigning weight to the timescale of sampling
rev <- rev %>%
  mutate(
    TimeScore = Timescale..yrs.*0.1)


#assigning weight to the number of sampling locations
rev <- rev %>%
  mutate(
    SamplingGroup = cut(
      No.of.Sampling.Points,
      breaks = c(-Inf, 2, 4, 8, 10, 14, Inf), # Define your intervals
      labels = c(0.05, 0.16, 0.5, 0.72, 0.88, 1.0), # Assign a unique number to each group
      right = FALSE                             # Specify if intervals are closed on the right (use FALSE as per your requirement)
    )
  )

rev$SamplingGroup <- as.numeric(as.character(rev$SamplingGroup))

#assigning a weight to the ratio between controls & interventions
rev$cntrlint <- rev$Control /rev$Intervention

rev <- rev %>%
  mutate(
    CntrlIntScore = cut(
      cntrlint,
      breaks = c(-Inf, 0.2, 0.4, 0.8, 2.5, Inf), # Define your intervals
      labels = c(0.5, 0.75, 0.9, 1.0, 0.5), # Assign a unique number to each group
      right = FALSE                             # Specify if intervals are closed on the right (use FALSE as per your requirement)
    )
  )

rev$CntrlIntScore <- as.numeric(as.character(rev$CntrlIntScore)) #must do to get as number

#generate methodology score
rev$CleanMethodology = gsub("[()]", "", rev$BACI) %>% # Remove any parentheses
  toupper()  # Convert to uppercase for consistency
rev$MethodologyScore = methodology_score[rev$CleanMethodology]
rev$MethodologyScore <- as.numeric(rev$MethodologyScore)

#weight check
rev$weightchk <- rev$MethodologyScore*rev$Sig_Modifier*0.5 +
  rev$TimeScore*rev$Sampling.freq.score*0.25+
  rev$SamplingGroup *rev$CntrlIntScore*0.25


# assigning scores to the appropriate of data analysis methods
# iteration code - analysis iterated x10
# Calculate the weight score for each row
Weights <- data.frame(Weighting = c(1,2,3,4,5,6,7,8,9,10), Methodology = c(0.5, 0.4, 0.3, 0.3, 0.4, 0.4, 0.2, 0.25, 0.25, 0.5), Timescale = c(0.25, 0.3, 0.4, 0.3, 0.4, 0.2, 0.4, 0.5, 0.25, 0.2), Coverage = c(0.25, 0.3, 0.3, 0.4, 0.2, 0.4, 0.4, 0.25, 0.5, 0.3))
WeightRuns <- lapply(Weights$Weighting, function(banana){
  WeightCalc <- rev %>%
    rowwise() %>%
    mutate(
      CleanMethodology = gsub("[()]", "", BACI) %>% # Remove any parentheses
        toupper(),  # Convert to uppercase for consistency
      Weight = methodology_score[CleanMethodology]*Sig_Modifier*Weights[banana, "Methodology"]+
        TimeScore*Sampling.freq.score*Weights[banana, "Timescale"]+
        SamplingGroup *CntrlIntScore*Weights[banana, "Coverage"]
    ) %>%
    ungroup()
  
  #in the above chunk, where you want to call 'timescale weight' (e.g. 0.5) Weights[banana, "Timescale"]
  
  WeightCalc$WeightRun <- banana
  return(WeightCalc)
})

revwtdif <- bind_rows(WeightRuns)

print(data.frame(Author = revwtdif$Author, Methodology = revwtdif$BACI, Weight = revwtdif$Weight))
print(data.frame(Author = revwtdif$Author, DNR = revwtdif$DRN, Methodology = revwtdif$BACI, Weight = revwtdif$Weight))
print(data.frame(Author = revwtdif$Author, revwtdif$No.of.Sampling.Points, revwtdif$SamplingGroup, Weight = revwtdif$Weight))


#deleting unnecessary colunms from df post-weighting
rev <- rev[, !(names(rev) %in% c("Aim", "Peat type", "Study.Type", "DNR_Modifier","SamplingGroup","CleanMethodology", "cntrlint", "CntrlIntScore", "SamplingGroup * CntrlIntScore" ))]

#keeping a short rev df for plotting
revshrt <- rev
#so this code takes revwtdif & makes it rev
###Only do this if you're happy with the output from revwtdif & do not have to go back to rev
rev <- revwtdif

#7. Applying the weighting algorithm to the parameters----
###7.1 lag ----
#creating a simple numerical matrix for the parameters studied
revlg$Weight <- as.numeric(as.character(revlg$Weight))

#For lag but without temp
parameterslg <- c("pH", "Conductivity", "DO", "DOC","DIC", "POC", "NH4..N", "TP",
                "TRP", "SRP", "OP", "TDN", "TON", "NO3.", "SO42.", "Suspended.Solids",
                "Al", "Zn", "K", "Fe", "S", "Mn", "Mg", "Na", "Ca", "Si", "Cl", "Alkalinity", "Colour")

#values to numbers
lgnum <- revlg %>%
  mutate(across(all_of(parameterslg), ~ case_when(
    . == "Inc" ~ 1,
    . == "Dec" ~ -1,
    . == "NC" ~ 0,
    TRUE ~ NA_real_
  )))

#add weights to parameters
lgnum <- lgnum %>%
  mutate(across(all_of(parameterslg), ~ . * Weight))

#exploring this dataset
print(summary(lgnum))
sum(lgnum$pH, na.rm = TRUE)
sum(lgnum$DOC, na.rm = TRUE)
print(lgnum$Suspended.Solids)
print(lgnum$DOC)


###7.2 im ----
#creating a simple numerical matrix for the parameters studied
revim$Weight <- as.numeric(as.character(revim$Weight))

#parameters for immediate effects #all stuff measured (not T)
parametersim <- c("pH", "POC", "K", "Fe", "Mn", "DOC", "SRP", "TRP",
                "Turbidity", "SPM", "ANC", "Al", "Zn", "S", "Mg", "Suspended.Solids",
                "POM", "Colour", "NH4..N", "TP", "OP", "MRP", "TON", "SO42.")

#values to numbers
imnum <- revim %>%
  mutate(across(all_of(parametersim), ~ case_when(
    . == "Inc" ~ 1,
    . == "Dec" ~ -1,
    . == "NC" ~ 0,
    TRUE ~ NA_real_
  )))

#add weights to parameters
imnum <- imnum %>%
  mutate(across(all_of(parametersim), ~ . * Weight))

#exploring this dataset
print(summary(imnum))
sum(imnum$pH, na.rm = TRUE)
sum(imnum$Zn, na.rm = TRUE)
print(imnum$Suspended.Solids)


###7.3 rev ----
#creating a simple numerical matrix for the parameters studied
rev$Weight <- as.numeric(as.character(rev$Weight))

#for both
parameters <- c("pH", "Conductivity", "Turbidity", "SPM", "TDS", "DO", "POC", "K", "DOC","DIC", "POC", "NH4..N", "TP",
                "TRP", "SRP", "OP", "TDN", "TON", "NO3.", "SO42.", "Suspended.Solids", "ANC", "POM", "Colour", "NH4..N",
                "Al", "Zn", "K", "Fe", "S", "Mn", "Mg", "Na", "Ca", "Si", "Cl", "MRP")

#values to numbers
revnum <- rev %>%
  mutate(across(all_of(parameters), ~ case_when(
    . == "Inc" ~ 1,
    . == "Dec" ~ -1,
    . == "NC" ~ 0,
    TRUE ~ NA_real_
  )))

#add weights to parameters
revnum <- revnum %>%
  mutate(across(all_of(parameters), ~ . * Weight))

#exploring this dataset
print(summary(revnum))
sum(revnum$pH, na.rm = TRUE)
sum(revnum$Zn, na.rm = TRUE)
print(revnum$Suspended.Solids)


#8. Looking at parameters with all accounted for ----
### 8.1 lag ---- 
## Not accounting for restoration type
### New df with parameters and results... different weights
lgres <- lgnum %>%
  # Selecting parameters plus WeightRun to ensure they are part of the data selected
  dplyr::select(all_of(parameterslg), WeightRun) %>%
  pivot_longer(
    cols = all_of(parameterslg),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

##Exploring and making sense of the results of this
#For just increase and decreases
lgresfilt <- lgres %>%
  filter(Result !=0)

print(lgresfilt)

#For no change also
lgresfiltnc <- lgres %>%
  filter(Result !=0 | No_change !=0)

print(lgresfiltnc)

##Accounting for restoration type - Ftb
#filter ftb
lgresftb <- lgnum %>%
  filter(Restoration.type == "Forest to bog")

#create ftb df w param & result... dif weights
lgresftb <- lgnum %>%
  filter(Restoration.type == "Forest to bog") %>%
  dplyr::select(all_of(parameterslg), WeightRun) %>%
  pivot_longer(
    cols = all_of(parameterslg),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

#Exploring and making sense of the results of this
lgresftbfilt <- lgresftb %>%
  filter(Result !=0)

print(lgresftbfilt)

#For no change also
lgresftbfiltnc <- lgresftb %>%
  filter(Result !=0 | No_change !=0)

print(lgresftbfiltnc)

##Accounting for restoration type - rewetting rwt
#create rewetting df w param & result... dif weights
lgresrwt <- lgnum %>%
  filter(Restoration.type == "Rewetting") %>%
  dplyr::select(all_of(parameterslg), WeightRun) %>%
  pivot_longer(
    cols = all_of(parameterslg),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )



#Exploring and making sense of the results of this
lgresrwtfilt <- lgresrwt %>%
  filter(Result !=0)

print(lgresrwtfilt)

#For no change also
lgresrwtfiltnc <- lgresrwt %>%
  filter(Result !=0 | No_change !=0)

print(lgresrwtfiltnc)

#prepping df ch to nc ratios
revchlgnw <- revlg[1:18, ]

#Making df for change vs no change vs others with restoration type changed 31/07
revchlgmeas <- revchlgnw %>%
  dplyr::select(all_of(parameterslg), Restoration.type) %>%
  pivot_longer(
    -Restoration.type,
    names_to = "Parameters",
    values_to = "Value"
  ) %>%
  group_by(Parameters, Restoration.type) %>%
  dplyr::summarize(
    no_change = sum(Value == "NC", na.rm = TRUE),
    change = sum(Value == "C", na.rm = TRUE),
    increase = sum(Value == "Inc", na.rm = TRUE),
    decrease = sum(Value == "Dec", na.rm = TRUE),
    measured = sum(Value == "M", na.rm = TRUE)
  ) %>%
  pivot_longer(
    c(change, no_change, increase, decrease, measured),
    names_to = "effect",
    values_to = "count"
  )

### 8.2 im ---- 
## Not accounting for restoration type
### New df with parameters and results... different weights
imres <- imnum %>%
  # Selecting parameters plus WeightRun to ensure they are part of the data selected
  dplyr::select(all_of(parametersim), WeightRun) %>%
  pivot_longer(
    cols = all_of(parametersim),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

##Exploring and making sense of the results of this
#For just increase and decreases
imresfilt <- imres %>%
  filter(Result !=0)

print(imresfilt)

#For no change also
imresfiltnc <- imres %>%
  filter(Result !=0 | No_change !=0)

print(imresfiltnc)

##Accounting for restoration type - Ftb
#filter ftb
imresftb <- imnum %>%
  filter(Restoration.type == "Forest to bog")

#create ftb df w param & result... dif weights
imresftb <- imnum %>%
  filter(Restoration.type == "Forest to bog") %>%
  dplyr::select(all_of(parametersim), WeightRun) %>%
  pivot_longer(
    cols = all_of(parametersim),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

#Exploring and making sense of the results of this
imresftbfilt <- imresftb %>%
  filter(Result !=0)

print(imresftbfilt)

#For no change also
imresftbfiltnc <- imresftb %>%
  filter(Result !=0 | No_change !=0)

print(imresftbfiltnc)

##Accounting for restoration type - rewetting rwt
#create rewetting df w param & result... dif weights
imresrwt <- imnum %>%
  filter(Restoration.type == "Rewetting") %>%
  dplyr::select(all_of(parametersim), WeightRun) %>%
  pivot_longer(
    cols = all_of(parametersim),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

#Exploring and making sense of the results of this
imresrwtfilt <- imresrwt %>%
  filter(Result !=0)

print(imresrwtfilt)

#For no change also
imresrwtfiltnc <- imresrwt %>%
  filter(Result !=0 | No_change !=0)

print(imresrwtfiltnc)

#prepping df ch to nc ratios
revchimnw <- revim[1:12, ]

#Making df for change vs no change vs others with restoration type changed 31/07
revchimmeas <- revchimnw %>%
  dplyr::select(all_of(parametersim), Restoration.type) %>%
  pivot_longer(
    -Restoration.type,
    names_to = "Parameters",
    values_to = "Value"
  ) %>%
  group_by(Parameters, Restoration.type) %>%
  dplyr::summarize(
    no_change = sum(Value == "NC", na.rm = TRUE),
    change = sum(Value == "C", na.rm = TRUE),
    increase = sum(Value == "Inc", na.rm = TRUE),
    decrease = sum(Value == "Dec", na.rm = TRUE),
    measured = sum(Value == "M", na.rm = TRUE)
  ) %>%
  pivot_longer(
    c(change, no_change, increase, decrease, measured),
    names_to = "effect",
    values_to = "count"
  )


### 8.3 rev ---- 
## Not accounting for restoration type
### New df with parameters and results... different weights
revres <- revnum %>%
  # Selecting parameters plus WeightRun to ensure they are part of the data selected
  dplyr::select(all_of(parameters), WeightRun) %>%
  pivot_longer(
    cols = all_of(parameters),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

##Exploring and making sense of the results of this
#For just increase and decreases
revresfilt <- revres %>%
  filter(Result !=0)

print(revresfilt)

#For no change also
revresfiltnc <- revres %>%
  filter(Result !=0 | No_change !=0)

print(revresfiltnc)

##Accounting for restoration type - Ftb
#filter ftb
revresftb <- revnum %>%
  filter(Restoration.type == "Forest to bog")

#create ftb df w param & result... dif weights
revresftb <- revnum %>%
  filter(Restoration.type == "Forest to bog") %>%
  dplyr::select(all_of(parameters), WeightRun) %>%
  pivot_longer(
    cols = all_of(parameters),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )

#Exploring and making sense of the results of this
revresftbfilt <- revresftb %>%
  filter(Result !=0)

print(revresftbfilt)

#For no change also
revresftbfiltnc <- revresftb %>%
  filter(Result !=0 | No_change !=0)

print(revresftbfiltnc)

##Accounting for restoration type - rewetting rwt
#create rewetting df w param & result... dif weights
revresrwt <- revnum %>%
  filter(Restoration.type == "Rewetting") %>%
  dplyr::select(all_of(parameters), WeightRun) %>%
  pivot_longer(
    cols = all_of(parameters),
    names_to = "Parameters",  # New name for the parameter column
    values_to = "Value"
  ) %>%
  group_by(Parameters, WeightRun) %>%
  dplyr::summarize(
    Result = sum(Value, na.rm = TRUE),
    Positive_Count = sum(Value > 0, na.rm = TRUE),
    Negative_Count = sum(Value < 0, na.rm = TRUE),
    No_change = sum(Value == 0, na.rm = TRUE),
    Discrepancy = ifelse(Positive_Count > 0 & Negative_Count > 0, 'Present', 'None'),
    .groups = 'drop'  # Simplifies the result by dropping the grouping structure
  )



#Exploring and making sense of the results of this
revresrwtfilt <- revresrwt %>%
  filter(Result !=0)

print(revresrwtfilt)

#For no change also
revresrwtfiltnc <- revresrwt %>%
  filter(Result !=0 | No_change !=0)

print(revresrwtfiltnc)

#prepping df ch to nc ratios
revchnw <- rev[1:15, ]

#Making df for change vs no change vs others with restoration type changed 31/07
revchmeas <- revchnw %>%
  dplyr::select(all_of(parameters), Restoration.type) %>%
  pivot_longer(
    -Restoration.type,
    names_to = "Parameters",
    values_to = "Value"
  ) %>%
  group_by(Parameters, Restoration.type) %>%
  dplyr::summarize(
    no_change = sum(Value == "NC", na.rm = TRUE),
    change = sum(Value == "C", na.rm = TRUE),
    increase = sum(Value == "Inc", na.rm = TRUE),
    decrease = sum(Value == "Dec", na.rm = TRUE),
    measured = sum(Value == "M", na.rm = TRUE)
  ) %>%
  pivot_longer(
    c(change, no_change, increase, decrease, measured),
    names_to = "effect",
    values_to = "count"
  )




#9 Plotting ----
###9.1.1 All studies ----
##Pie chart of the methodology types
#Pie prep df
#prep df to ensure not double counting Lundin
#Lundin paper considered twice, once for each peatland studied
revln <- revshrt %>%
  filter(Note != "Porla"| is.na(Note))
#ch class
revln$BACI <- as.character(revln$BACI)
##prep df to ensure not double counting Lundin UNHASH FOR LAG
#revln <- rev[-12,]
#rev$BACI <- as.character(rev$BACI)

#prep weighted df to ensure not double counting Lundin
revlnwt <- rev %>%
  filter(Note != "Porla"| is.na(Note))
#ch class
revlnwt$BACI <- as.character(revlnwt$BACI)

#Making data so it fits the treemap style
##mitigation strategies
tmp <- revln %>%
  count(Restoration.type, Mitigation.strategies)

tmp$Values <- tmp$n

##Restoration method
tmpb <- rev %>%
  count(Restoration.type, Method)

tmpb$Values <- tmpb$n

#Making blanks "Not given"
tmp <- tmp %>%
  mutate(Mitigation.strategies = ifelse(Mitigation.strategies == "", "Not given", as.character(Mitigation.strategies))) %>%
  mutate(Mitigation.strategies = factor(Mitigation.strategies))

#tree map of the restoration types measured
treemap(tmp,
        index=c("Restoration.type","Mitigation.strategies"),
        vSize= "Values",
        type= "index",
        fontsize.labels = c(10),
        overlap.labels = 1)

#treemap save
#trying not overlap labels
png('Figs/Treemap_mitigation.png', width = 4000, height = 4000, res = 600)
treemap(tmp,
        index=c("Restoration.type","Mitigation.strategies"),
        vSize= "Values",
        type= "index",
        fontsize.labels = c(11),
        align.labels = list(c("left", "top"), c("right", "bottom")))
dev.off()

#save as jpeg
jpeg('Figs/Treemap_mitigation.jpeg', width = 4000, height = 4000, res = 600)
treemap(tmp,
        index=c("Restoration.type","Mitigation.strategies"),
        vSize= "Values",
        type= "index",
        fontsize.labels = c(11),
        align.labels = list(c("left", "top"), c("right", "bottom")))
dev.off()


#tree map just the restoration type
treemap(tmp,
        index="Restoration.type",
        vSize="Values",
        type="index",
        fontsize.labels = c(10),
        overlap.labels = 0)

#tree map of the restoration types & methods measured
png('Figs/Treemap_methods.png', width = 4000, height = 4000, res = 600)
treemap(tmpb,
        index=c("Restoration.type", "Method"),
        vSize= "Values",
        type= "index",
        fontsize.labels = c(14),
        align.labels = list(c("left", "top"), c("right", "bottom")))
dev.off()

#tree map of the restoration types & methods measured
#save jpeg
png('Figs/Treemap_methods.jpeg', width = 4000, height = 4000, res = 600)
treemap(tmpb,
        index=c("Restoration.type", "Method"),
        vSize= "Values",
        type= "index",
        fontsize.labels = c(14),
        align.labels = list(c("left", "top"), c("right", "bottom")))
dev.off()

##pi donut methodology chart
revmeth <- revln %>%
  select(BACI, DRNUD) %>%
  group_by(BACI, DRNUD)

revmeth$BACI <- as.factor(revmeth$BACI)
revmeth$DRNUD <- as.character(revmeth$DRNUD)

revmeth$DRNUD <- revmeth$DRNUD %>%
  replace_na('Not')
revmeth$DRNUD <- as.factor(revmeth$DRNUD)

revmeth <- revmeth %>%
  rename(Methodology = BACI)

#plot
PieDonut(data = revmeth, aes(Methodology, DRNUD), ratioByGroup = FALSE)

PieDonut(acs,aes(Dx,smoking),ratioByGroup=FALSE)

#save pidonut
png('Figs/Pidonught.png', width = 3000, height = 3000, res = 600)
PieDonut(data = revmeth, ggplot2::aes(Methodology, DRNUD), ratioByGroup = FALSE, r0=0.5)
dev.off()

#save pidonut
#as jpeg
jpeg('Figs/Pidonught.jpeg', width = 3000, height = 3000, res = 600)
PieDonut(data = revmeth, aes(Methodology, DRNUD), ratioByGroup = FALSE, r0=0.5)
dev.off()


##Bar chart per country
#prep df
revcount <- revln %>%
  group_by(Country) %>%
  tally()

revcount <- revcount %>%
  arrange(desc(n))

revcount$Country <- factor(revcount$Country, levels = revcount$Country)

#plot
ggplot(revcount, aes (x = Country, y = n, fill = Country))+
  geom_bar(stat = "identity") +
  labs(x = "Country", y = "Number of relevant papers identified")+
  theme_classic()

ggsave("Figs/barcht_country_cl.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/barcht_country_cl.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

#plot sans colour
ggplot(revcount, aes (x = Country, y = n))+
  geom_bar(stat = "identity") +
  labs(x = "Country", y = "Number of relevant papers identified")+
  theme_classic()

ggsave("Figs/barcht_country_bw.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/barcht_country_bw.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

#output of weighting algorithm
#prep df
revlnwt$Weight <- as.numeric(revlnwt$Weight)

##plotting the weights per weighting run
#plot
#weight total
ggplot(revlnwt, aes(x=Weight)) + 
  geom_histogram(binwidth = 0.04)+
  labs(x= "Weight", y="Count")+
  theme_classic()
ggsave("Figs/weight_distribution.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/weight_distribution.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)


#plot
#weight per Run
ggplot(revlnwt, aes(x=Weight)) + 
  geom_histogram(binwidth = 0.05)+
  labs(x= "Weight", y="Count")+
  facet_wrap(~WeightRun, nrow = 2)+
  theme_classic()

ggsave("Figs/Weight_distribution_perit.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/Weight_distribution_perit.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

## after extra weighting, prepping df for data distrib
revdd <- revlnwt %>%
  filter(WeightRun == "1")

##plotting the timescale of studies
#plot
tscale <- ggplot(revdd, aes(x=Timescale..yrs.)) + 
  geom_histogram(binwidth = 1)+
  labs(x= "Sampling length (yrs)", y="Count")+
  theme_classic()
ggsave("Figs/Timescale_distribution.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/Timescale_distribution.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

rtime <- ggplot(revdd, aes(x=Restoration.time)) + 
  geom_histogram(binwidth = 1)+
  labs(x= "Restoration time (yrs)", y="Count")+
  theme_classic()
ggsave("Figs/Restoration_time_distribution.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/Restoration_time_distribution.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

tprest <- ggplot(revdd, aes(x=Time.post.restoration)) + 
  geom_histogram(binwidth = 1)+
  labs(x= "Time post-restoration (yrs)", y="Count")+
  theme_classic()
ggsave("Figs/Time_post_rest_distribution.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/Time_post_rest_distribution.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)


#knitting plotted time together
combined_plot <- tscale + rtime + tprest
combined_plot

#save knitted plot
png('Figs/Time_distribution.png', width = 10, height = 4, units ="in", res = 600)
combined_plot
dev.off()

#save as jpeg
jpeg('Figs/Time_distribution.jpeg', width = 10, height = 4, units ="in", res = 600)
combined_plot
dev.off()

###9.1.2 Sankey Diagram ----

#make a df with the nodes and count vales for each step of sankey diagram
#Step 1
revsan1 <- revln %>%
  group_by(Country, Restoration.type) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 2
revsan2 <- revln %>%
  group_by(Restoration.type, Method) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 3
revsan3 <- revln %>%
  group_by(Method, BACI) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 4
revsan4 <- revln %>%
  group_by(BACI, DRNUD) %>%
  summarise(Value = n()) %>%
  ungroup()

#changing colnames so that I can add dfs together
colnames(revsan1)<- c("source", "target", "value")
colnames(revsan2)<- c("source", "target", "value")
colnames(revsan3)<- c("source", "target", "value")
colnames(revsan4)<- c("source", "target", "value")

#mixdf
revsan <- bind_rows(revsan1, revsan2, revsan3, revsan4)

#create a df of all the nodes that you'll use
#nodes for step 1
node1 <- revln %>%
  select(Country, Restoration.type) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 2
node2 <- revln %>%
  select(Restoration.type, Method) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 3
node3 <- revln %>%
  select(Method, BACI) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 4
node4 <- revln %>%
  select(BACI, DRNUD) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#mixdf
nodes <- bind_rows(node1, node2, node3, node4) %>%
  distinct(combined)

# With networkD3, connection must be provided using id
#reformat the df so that's the case
revsan$IDsource <- match(revsan$source, nodes$combined)-1 
revsan$IDtarget <- match(revsan$target, nodes$combined)-1

#now fix little issues with input data - to make graph more readable
###make NA 'not'
nodes$combined <- nodes$combined %>%
  replace_na('Not')

###"Bole only harvesting" to bole-only harvesting
nodes[11,1] <- "Bole-only harvest"

###Ceased pumping water out of area to ceased pumping water out
nodes$combined[nodes$combined == "Ceased pumping water out of area"] <- "Ceased pumping water out"

nodes$combined <- as.factor(nodes$combined)

# Make the Network
pb <- sankeyNetwork(Links = revsan, Nodes = nodes,
                    Source = "IDsource", Target = "IDtarget",
                    Value = "value", NodeID = "combined",
                    sinksRight=TRUE, nodeWidth=40,
                    fontSize=15, nodePadding=20)
pb

#save the Sankey network
# Save the HTML file first
##this takes a few seconds
saveWidget(pb, file = "Figs/Sankey.html")

#use webshot toi convert it to pdf/ jpeg
webshot("Figs/Sankey.html", file = "Figs/Sankey.pdf", vwidth = 1500, vheight = 900)
webshot("Figs/Sankey.html", file = "Figs/Sankey.jpeg", vwidth =1500, vheight = 900)

###9.1.3 Sankey Diagram with drainage remediation ----
#ch restoration type
levels(revln$Restoration.type)[match("Rewetting",levels(revln$Restoration.type))] <- "Drainage remediation"
#make a df with the nodes and count vales for each step of sankey diagram
#Step 1
revsan1 <- revln %>%
  group_by(Country, Restoration.type) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 2
revsan2 <- revln %>%
  group_by(Restoration.type, Method) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 3
revsan3 <- revln %>%
  group_by(Method, BACI) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 4
revsan4 <- revln %>%
  group_by(BACI, DRNUD) %>%
  summarise(Value = n()) %>%
  ungroup()

#changing colnames so that I can add dfs together
colnames(revsan1)<- c("source", "target", "value")
colnames(revsan2)<- c("source", "target", "value")
colnames(revsan3)<- c("source", "target", "value")
colnames(revsan4)<- c("source", "target", "value")

#mixdf
revsan <- bind_rows(revsan1, revsan2, revsan3, revsan4)

#create a df of all the nodes that you'll use
#nodes for step 1
node1 <- revln %>%
  select(Country, Restoration.type) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 2
node2 <- revln %>%
  select(Restoration.type, Method) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 3
node3 <- revln %>%
  select(Method, BACI) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 4
node4 <- revln %>%
  select(BACI, DRNUD) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#mixdf
nodes <- bind_rows(node1, node2, node3, node4) %>%
  distinct(combined)

# With networkD3, connection must be provided using id
#reformat the df so that's the case
revsan$IDsource <- match(revsan$source, nodes$combined)-1 
revsan$IDtarget <- match(revsan$target, nodes$combined)-1

#now fix little issues with input data - to make graph more readable
#fix class
nodes$combined <- as.character(nodes$combined)
###make NA 'not'
nodes$combined <- nodes$combined %>%
  replace_na('Not')
###"Bole only harvesting" to bole-only harvesting
nodes[11,1] <- "Bole-only harvest"

###Ceased pumping water out of area to ceased pumping water out
nodes$combined[nodes$combined == "Ceased pumping water out of area"] <- "Ceased pumping water out"

nodes$combined <- as.factor(nodes$combined)

# Make the Network
pb <- sankeyNetwork(Links = revsan, Nodes = nodes,
                    Source = "IDsource", Target = "IDtarget",
                    Value = "value", NodeID = "combined",
                    sinksRight=TRUE, nodeWidth=40,
                    fontSize=15, nodePadding=20)
pb

#save the Sankey network
# Save the HTML file first
##this takes a few seconds
saveWidget(pb, file = "Figs/Sankey.html")

#use webshot toi convert it to pdf/ jpeg
webshot("Figs/Sankey.html", file = "Figs/Sankey.pdf", vwidth = 1500, vheight = 900)
webshot("Figs/Sankey.html", file = "Figs/Sankey.jpeg", vwidth =1500, vheight = 900)
###9.1.4 Option 1: Sankey Diagram with drainage remediation ----
#make a df with the nodes and count vales for each step of sankey diagram
#Step 1
revsan1 <- revln %>%
  group_by(BACI, Restoration.type) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 2
revsan2 <- revln %>%
  group_by(Restoration.type, Method) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 3
revsan3 <- revln %>%
  group_by(Method, DRNUD) %>%
  summarise(Value = n()) %>%
  ungroup()

#changing colnames so that I can add dfs together
colnames(revsan1)<- c("source", "target", "value")
colnames(revsan2)<- c("source", "target", "value")
colnames(revsan3)<- c("source", "target", "value")

#mixdf
revsan <- bind_rows(revsan1, revsan2, revsan3)

#create a df of all the nodes that you'll use
#nodes for step 1
node1 <- revln %>%
  select(BACI, Restoration.type) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 2
node2 <- revln %>%
  select(Restoration.type, Method) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 3
node3 <- revln %>%
  select(Method, DRNUD) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#mixdf
nodes <- bind_rows(node1, node2, node3) %>%
  distinct(combined)

# With networkD3, connection must be provided using id
#reformat the df so that's the case
revsan$IDsource <- match(revsan$source, nodes$combined)-1 
revsan$IDtarget <- match(revsan$target, nodes$combined)-1

#now fix little issues with input data - to make graph more readable
#fix class
nodes$combined <- as.character(nodes$combined)
###make NA 'not'
nodes$combined <- nodes$combined %>%
  replace_na('Not')
###"Bole only harvesting" to bole-only harvesting
nodes[8,1] <- "Bole-only harvest"

###Ceased pumping water out of area to ceased pumping water out
nodes$combined[nodes$combined == "Ceased pumping water out of area"] <- "Ceased pumping water out"

nodes$combined <- as.factor(nodes$combined)

# Make the Network
pb <- sankeyNetwork(Links = revsan, Nodes = nodes,
                    Source = "IDsource", Target = "IDtarget",
                    Value = "value", NodeID = "combined",
                    sinksRight=TRUE, nodeWidth=40,
                    fontSize=25, nodePadding=20)
pb

#save the Sankey network
# Save the HTML file first
##this takes a few seconds
saveWidget(pb, file = "Figs/Sankey-option1.html")

#use webshot toi convert it to pdf/ jpeg
webshot("Figs/Sankey-option1.html", file = "Figs/Sankey-option1.pdf", vwidth = 1500, vheight = 900)
webshot("Figs/Sankey-option1.html", file = "Figs/Sankey-option1.jpeg", vwidth =1500, vheight = 900)
###9.1.5 Option 2: Sankey Diagram with drainage remediation ----
#ch restoration type
levels(revln$Restoration.type)[match("Rewetting",levels(revln$Restoration.type))] <- "Drainage remediation"
#make a df with the nodes and count vales for each step of sankey diagram
#Step 1
revsan1 <- revln %>%
  group_by(Method, Restoration.type) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 2
revsan2 <- revln %>%
  group_by(Restoration.type, BACI) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 3
revsan3 <- revln %>%
  group_by(BACI, DRNUD) %>%
  summarise(Value = n()) %>%
  ungroup()

#changing colnames so that I can add dfs together
colnames(revsan1)<- c("source", "target", "value")
colnames(revsan2)<- c("source", "target", "value")
colnames(revsan3)<- c("source", "target", "value")

#mixdf
revsan <- bind_rows(revsan1, revsan2, revsan3)

#create a df of all the nodes that you'll use
#nodes for step 1
node1 <- revln %>%
  select(Method, Restoration.type) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 2
node2 <- revln %>%
  select(Restoration.type, BACI) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 3
node3 <- revln %>%
  select(BACI, DRNUD) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#mixdf
nodes <- bind_rows(node1, node2, node3) %>%
  distinct(combined)

# With networkD3, connection must be provided using id
#reformat the df so that's the case
revsan$IDsource <- match(revsan$source, nodes$combined)-1 
revsan$IDtarget <- match(revsan$target, nodes$combined)-1

#now fix little issues with input data - to make graph more readable
#fix class
nodes$combined <- as.character(nodes$combined)
###make NA 'not'
nodes$combined <- nodes$combined %>%
  replace_na('Not')
###"Bole only harvesting" to bole-only harvesting
nodes[4,1] <- "Bole-only harvest"

###Ceased pumping water out of area to ceased pumping water out
nodes$combined[nodes$combined == "Ceased pumping water out of area"] <- "Ceased pumping water out"

nodes$combined <- as.factor(nodes$combined)

# Make the Network
pb <- sankeyNetwork(Links = revsan, Nodes = nodes,
                    Source = "IDsource", Target = "IDtarget",
                    Value = "value", NodeID = "combined",
                    sinksRight=TRUE, nodeWidth=40,
                    fontSize=25, nodePadding=20)
pb

#save the Sankey network
# Save the HTML file first
##this takes a few seconds
saveWidget(pb, file = "Figs/Sankey-option2.html")

#use webshot toi convert it to pdf/ jpeg
webshot("Figs/Sankey-option2.html", file = "Figs/Sankey-option2.pdf", vwidth = 1500, vheight = 900)
webshot("Figs/Sankey-option2.html", file = "Figs/Sankey-option2.jpeg", vwidth =1500, vheight = 900)
###9.1.6 Option 3: Sankey Diagram with drainage remediation ----
#ch restoration type
levels(revln$Restoration.type)[match("Rewetting",levels(revln$Restoration.type))] <- "Drainage remediation"
#make a df with the nodes and count vales for each step of sankey diagram
#Step 1
revsan1 <- revln %>%
  group_by(DRNUD, BACI) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 2
revsan2 <- revln %>%
  group_by(BACI, Restoration.type) %>%
  summarise(Value = n()) %>%
  ungroup()

#step 3
revsan3 <- revln %>%
  group_by(Restoration.type, Method) %>%
  summarise(Value = n()) %>%
  ungroup()


#changing colnames so that I can add dfs together
colnames(revsan1)<- c("source", "target", "value")
colnames(revsan2)<- c("source", "target", "value")
colnames(revsan3)<- c("source", "target", "value")

#mixdf
revsan <- bind_rows(revsan1, revsan2, revsan3)

#create a df of all the nodes that you'll use
#nodes for step 1
node1 <- revln %>%
  select(DRNUD, BACI) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 2
node2 <- revln %>%
  select(BACI, Restoration.type) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)

#nodes for step 3
node3 <- revln %>%
  select(Restoration.type, Method) %>%
  pivot_longer(cols = everything(), values_to = "combined") %>%
  distinct(combined)


#mixdf
nodes <- bind_rows(node1, node2, node3) %>%
  distinct(combined)

# With networkD3, connection must be provided using id
#reformat the df so that's the case
revsan$IDsource <- match(revsan$source, nodes$combined)-1 
revsan$IDtarget <- match(revsan$target, nodes$combined)-1

#now fix little issues with input data - to make graph more readable
#fix class
nodes$combined <- as.character(nodes$combined)
###make NA 'not'
nodes$combined <- nodes$combined %>%
  replace_na('Not')
###"Bole only harvesting" to bole-only harvesting
nodes[12,1] <- "Bole-only harvest"

###Ceased pumping water out of area to ceased pumping water out
nodes$combined[nodes$combined == "Ceased pumping water out of area"] <- "Ceased pumping water out"

nodes$combined <- as.factor(nodes$combined)

# Make the Network
pb <- sankeyNetwork(Links = revsan, Nodes = nodes,
                    Source = "IDsource", Target = "IDtarget",
                    Value = "value", NodeID = "combined",
                    sinksRight=TRUE, nodeWidth=40,
                    fontSize=25, nodePadding=20)
pb

#save the Sankey network
# Save the HTML file first
##this takes a few seconds
saveWidget(pb, file = "Figs/Sankey-option3.html")

#use webshot toi convert it to pdf/ jpeg
webshot("Figs/Sankey-option3.html", file = "Figs/Sankey-option3.pdf", vwidth = 1500, vheight = 900)
webshot("Figs/Sankey-option3.html", file = "Figs/Sankey-option3.jpeg", vwidth =1500, vheight = 900)

###9.2.1 Lag ----
#prepping the dfs, putting them back together & then plotting them
#adding the restoration method to each df
lgresrwtfiltnc <- lgresrwtfiltnc %>%
  mutate(Restoration.type = "Rewetting")
lgresftbfiltnc <- lgresftbfiltnc %>%
  mutate(Restoration.type = "Forest to bog")

lgresplt <- bind_rows(lgresrwtfiltnc, lgresftbfiltnc)

#taking out zeroes for aesthetic plotting
lgresplt <- lgresplt %>%
  mutate(Result = ifelse(Result == 0, NA, Result))

#lgresplt make short for accurate 'no change'
lgrespltsh <- lgresplt[c(1,11,21,31,41,51,61,71,81,91,101,111,121,131,141,151,161,171,181,191),]

# Transform df - new row for each observation
lgrespltshr <- lgrespltsh %>%
  uncount(No_change) %>%
  mutate(No_change = 1) %>%
  select(Parameters, No_change, Restoration.type)

#Best boxplot so far: prob final this code boxplt - TRYING Beeswarm double
## trying to add no change with geompoint
ggplot(lgresplt, aes(x=Parameters, y=Result)) + 
  geom_boxplot(outlier.colour="black",
               outlier.size= 1.5) +
  geom_beeswarm(alpha = 0.5, method = "compactswarm") +
  facet_wrap(~Restoration.type, scales = "free_x")+
  #stat_summary(fun.y=mean, geom="point", shape=23, size=8)+
  #geom_jitter(data = lgrespltshr, aes(x = Parameters, y = 0), height = 0)+
  geom_beeswarm(data = lgrespltshr, aes(x = Parameters, y = 0))+
  labs(x = "Determinand", y = "Result score")+
  theme(panel.background = element_rect(fill = "white", colour = "grey50"), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +  # Rotate x labels for better readability
  geom_hline(linetype = 'dotdash', aes(yintercept = 1), color = "black")+
  geom_hline(linetype = 'dotdash', aes(yintercept = -1), color = "black")+
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black")+
  scale_y_continuous(breaks=c(-1,-0.5, 0, 0.5, 1, 1.5))+
  scale_x_discrete(labels=c("Conductivity" = "EC", "NH4..N" = expression('NH'[4]^'+'),
                            "NO3." = expression('NH'[3]^'-'), "Suspended.Solids" = "Susp sol"))

ggsave("Figs/boxpltlag_bw.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/boxpltlag_bw.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

#ch no ch ratio upgrade
ggplot(revchlgmeas, aes(fill=effect, y =count, x = Parameters))+
  geom_bar(position = "fill", stat= "identity")+
  facet_wrap(~ Restoration.type)+
  labs(x = "Determinand", y = "Percentage (%)", fill = "Change type", alt = "plot showing changes and no changes for parameters over immediate timescales")+
  scale_x_discrete(labels= c("MRP..also.ref.to.as.P." = "P", "Suspended.Solids" = "Susp sol",
                             "Conductivity" = "EC", "NH4..N" = expression('NH'[4]^'+'),
                             "NO3." = expression('NH'[3]^'-'), "SO42." = expression('SO'[4]^'2-')))+
  scale_y_continuous(labels = scales::percent)+
  scale_fill_discrete(labels = c("No_change" = "No change"))+
  #facet_wrap(~Restoration.type, scales = "free_x")+
  theme(axis.text.x = element_text(angle = 60, hjust = 1))+
  theme(legend.position="bottom")

ggsave("Figs/percent_barchtchnoch_total_ledg.png", width = 15, height = 9, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/percent_barchtchnoch_total_ledg.jpeg", width = 15, height = 9, units = "cm", scaling = 0.5, dpi = 600)


#Getting summary statistics
lgressumst <- lgresplt %>%
  group_by(Parameters, Restoration.type, Discrepancy) %>%
  summarise(wqmean = mean(Result, na.rm = TRUE),
            wqmedian = median(Result, na.rm = TRUE),
            wqerror = sd(Result, na.rm = TRUE))

view(lgressumst)

###9.2.2 Im ----
#prepping the dfs, putting them back together & then plotting them
#adding the restoration method to each df
imresftbfiltnc <- imresftbfiltnc %>%
  mutate(Restoration.type = "Forest to bog",)
imresrwtfiltnc <- imresrwtfiltnc %>%
  mutate(Restoration.type = "Rewetting",)

imresplt <- bind_rows(imresftbfiltnc, imresrwtfiltnc)

#taking out zeroes for aesthetic plotting
imresplt <- imresplt %>%
  mutate(Result = ifelse(Result == 0, NA, Result))

#take out DOC NC result cause it's ugly & doesn't add anything
#lgresplt make short for accurate 'no change'
imrespltsh <- imresplt[c(1,11,21,31,41,51,61,71,81,91,101,111,121),]

# Transform df - new row for each observation
imrespltshr <- imrespltsh %>%
  uncount(No_change) %>%
  mutate(No_change = 1) %>%
  select(Parameters, No_change, Restoration.type)

#Best boxplot so far: prob final this code boxplt - TRYING Beeswarm double
## trying to add no change with geompoint
ggplot(imresplt, aes(x=Parameters, y=Result)) + 
  geom_boxplot(outlier.colour="black",
               outlier.size= 1.5) +
  geom_beeswarm(alpha = 0.5, method = "compactswarm") +
  facet_wrap(~Restoration.type, scales = "free_x")+
  #stat_summary(fun.y=mean, geom="point", shape=23, size=8)+
  #geom_jitter(data = lgrespltshr, aes(x = Parameters, y = 0), height = 0)+
  geom_beeswarm(data = imrespltshr, aes(x = Parameters, y = 0))+
  labs(x = "Determinand", y = "Result score")+
  theme(panel.background = element_rect(fill = "white", colour = "grey50"), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +  # Rotate x labels for better readability
  geom_hline(linetype = 'dotdash', aes(yintercept = 1), color = "black")+
  geom_hline(linetype = 'dotdash', aes(yintercept = -1), color = "black")+
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black")+
  scale_y_continuous(breaks=c(-1,-0.5, 0, 0.5, 1, 1.5))+
  scale_x_discrete(labels=c("Conductivity" = "EC", "NH4..N" = expression('NH'[4]^'+'),
                            "NO3." = expression('NH'[3]^'-'), "Suspended.Solids" = "Susp sol"))

ggsave("Figs/boxpltim_bw.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/boxpltim_bw.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

#modify df before ch no ch
filt_revchlng <- revchimmeas %>% filter(count != 0)

#im plot
#ch vs nc
#ch no ch ratio upgrade
ggplot(revchimmeas, aes(fill=effect, y =count, x = Parameters))+
  geom_bar(position = "fill", stat= "identity")+
  facet_wrap(~ Restoration.type)+
  labs(x = "Determinand", y = "Percentage (%)", fill = "Change type", alt = "plot showing changes and no changes for parameters over immediate timescales")+
  scale_x_discrete(labels= c("MRP..also.ref.to.as.P." = "P", "Suspended.Solids" = "Susp sol",
                             "Conductivity" = "EC", "NH4..N" = expression('NH'[4]^'+'),
                             "NO3." = expression('NH'[3]^'-'), "SO42." = expression('SO'[4]^'2-')))+
  scale_y_continuous(labels = scales::percent)+
  scale_fill_discrete(labels = c("No_change" = "No change"))+
  #facet_wrap(~Restoration.type, scales = "free_x")+
  theme(axis.text.x = element_text(angle = 60, hjust = 1))+
  theme(legend.position="bottom")

ggsave("Figs/percent_barchtchnoch_total_ledg_im.png", width = 15, height = 9, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/percent_barchtchnoch_total_ledg_im.jpeg", width = 15, height = 9, units = "cm", scaling = 0.5, dpi = 600)

#Getting summary statistics
imressumst <- imresplt %>%
  group_by(Parameters, Restoration.type, Discrepancy) %>%
  summarise(wqmean = mean(Result, na.rm = TRUE),
            wqmedian = median(Result, na.rm = TRUE),
            wqerror = sd(Result, na.rm = TRUE))

view(imressumst)

###9.3.1 Lag water quality effects ----
#This code for plotting whether there's an increase or decrease in water quality post-restoration by the relevant parameters
#ch the improve df
wqch$Improvement <- as.numeric(wqch$Improvement)

#join the wqch & revresplt dfs
lgrespltwq <- left_join(wqch, lgresplt, by = c("Parameters"))
lgrespltwq <- lgrespltwq[!is.na(lgrespltwq$Improvement), ]
lgrespltwq <- lgrespltwq[!is.na(lgrespltwq$Restoration.type), ]

lgrespltwq$Result_waterqual <- lgrespltwq$Improvement * lgrespltwq$Result

print(lgrespltwq)
summary(lgrespltwq)
print(data.frame(lgrespltwq$Result_waterqual, lgrespltwq$Parameters))

#
#filtering just for just the imp bits
#revrespltwq <- revrespltwq %>%
#filter(Restoration.type != "Intensive")

#Classifying the parameters by group
#chemical grouping
lgrespltwq <- lgrespltwq %>%
  mutate(
    Group = case_when(
      Parameters %in% c("pH", "DO", "Suspended.Solids") ~ "Physiochemical",
      Parameters %in% c("DOC", "DIC", "POC") ~ "Carbon",
      Parameters %in% c("NH4..N", "NO3.", "TON") ~ "Nitrogen",
      Parameters %in% c("TP", "SRP", "TRP", "OP") ~ "Phosphorous",
      Parameters %in% c("S") ~ "Sulphur",
      Parameters %in% c("Cl") ~ "Chloride",
      Parameters %in% c("Al", "Zn", "K", "Fe", "Mn", "Mg", "Na", "Ca", "Si") ~ "Metals",
    )
  )

#revrespltwq iterations summing / mean / median
wqperit <- lgrespltwq %>%
  group_by(Restoration.type, WeightRun, Group) %>%
  dplyr::summarise(wqresult = sum(Result_waterqual, na.rm = TRUE),
            wqmean = mean(Result_waterqual, na.rm = TRUE),
            wqmedian = median(Result_waterqual, na.rm = TRUE),
            wqerror = sd(Result_waterqual, na.rm = TRUE))

#IMMEDIATE revrespltwq iterations summing / mean / median
#wqimgrp <- revrespltwq %>%
  group_by(Restoration.type, Group, WeightRun) %>%
  summarise(grpwqresult = sum(Result_waterqual, na.rm = TRUE))

#wqperitim <- wqimgrp %>%
  group_by(Restoration.type, Group) %>%
  summarise(wqresult = sum(grpwqresult, na.rm = TRUE),
            wqmean = mean(grpwqresult, na.rm = TRUE),
            wqmedian = median(grpwqresult, na.rm = TRUE),
            wqerror = sd(grpwqresult, na.rm = TRUE))


#investigating data
ggplot(wqperit, aes(x=wqresult)) + 
  geom_histogram(binwidth = 0.05)

#bar plot per iteration w std deviation
ggplot(wqperit, aes(x = Group, y = wqmean, fill = Restoration.type)) +
  geom_boxplot() +
  facet_wrap(~WeightRun)+
  labs(x = "Restoration Type", y = "Water Quality Result Score") +
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1)+
  geom_errorbar(aes(ymin=wqmean-wqerror, ymax= wqmean+wqerror), width=.2,
                position=position_dodge(.9))+
  scale_x_discrete(labels=c("Carbon" = "C", "Metals" = "M", "Nitrogen" = "N", "Phosphorous" = "P", "Physiochemical" = "Phys"))

ggsave("Figs/lag_meanwqeffects_periteration.png", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)
ggsave("Figs/lag_meanwqeffects_periteration.jpeg", width = 10, height = 6, units = "cm", scaling = 0.5, dpi = 600)

#so the high density ab zero is bc all zeroes incl instead of using NAs
#Looks weird & not informative
#going to make a new  wqresultNA which repl w na
wqperit$wqresultna <- wqperit$wqresult

is.na(wqperit$wqresultna) <- !wqperit$wqresultna

#knitting together final plot
####
boxplt <- ggplot(wqperit, aes(x = Group, y = wqresult, fill = Restoration.type)) +
  geom_boxplot() +
  labs(x = "Chemical Grouping", y = "Water Quality Result Score") +
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1) +
  theme_classic()+
  theme(legend.position = "none")

boxpltfac <- ggplot(wqperit, aes(x = Group, y = wqresult)) +
  geom_boxplot() +
  labs(x = "Chemical Grouping", y = "Water Quality Result Score") +
  facet_wrap(~Restoration.type, scales = "free_x")+
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1) +
  theme_classic()+
  theme(legend.position = "none")+
  scale_x_discrete(labels=c("Carbon" = "C", "Metals" = "M", "Nitrogen" = "N", "Phosphorous" = "P", "Physiochemical" = "Phys"))

boxpltfacread <- ggplot(wqperit, aes(x = Group, y = wqresult)) +
  geom_boxplot() +
  labs(x = "Chemical Grouping", y = "Water Quality Result Score") +
  facet_wrap(~Restoration.type, scales = "free_x", labeller = as_labeller(c('Drainage remediation' = "Drainage remediation (lag)", 'Forest to bog' = "Forest to bog (lag)")))+
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1) +
  theme_classic()+
  theme(legend.position = "none")+
  scale_x_discrete(labels=c("Carbon" = "C", "Metals" = "M", "Nitrogen" = "N", "Phosphorous" = "P", "Physiochemical" = "Phys"))

violinplt <- ggplot(wqperit, aes(x = Restoration.type, y = wqresultna, fill = Restoration.type)) +
  geom_violin()+
  labs(x = "Restoration Type", y = "Water Quality Result Score") +
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1)+
  theme_classic()

violinpltbw <- ggplot(wqperit, aes(x = Restoration.type, y = wqresultna)) +
  geom_violin(fill = "gray")+
  labs(x = "Restoration Type", y = "Water Quality Result Score") +
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1)+
  theme_classic()

violinpltbwread <- ggplot(wqperit, aes(x = Restoration.type, y = wqresultna)) +
  geom_violin(fill = "gray")+
  labs(x = "Restoration Type", y = "Water Quality Result Score") +
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1)+
  labs(x = "Restoration Type (lag)")+
  theme_classic()

#box plot determinant
boxpltdet <- ggplot(wqperit, aes(x = Group, y = wqresult, fill = Restoration.type)) +
  geom_boxplot() +
  labs(x = "Grouping", y = "Water Quality Result Score") +
  geom_hline(linetype = 'dashed', aes(yintercept = 0), color = "black", size =1) +
  theme_classic()+
  theme(legend.position = "none")+
  scale_x_discrete(labels=c("Physiochemical" = "Other"))

boxpltdet

#knitting plotted water quality together
wq_plot <- boxplt +violinplt
wq_plot

#knitting for determinants
wq_plot_det <- boxpltdet +violinplt
wq_plot_det

#save knitted plot
png('Figs/WQ_finalpltknitdifx.png', width = 10, height = 4, units ="in", res = 600)
wq_plot
dev.off()

#save knitted plot
png('Figs/WQ_finalpltknitdifx.jpeg', width = 10, height = 4, units ="in", res = 600)
wq_plot
dev.off()

#save violin plt only
png('Figs/lag_wqeffectsoverall-result-graphab.png', width = 4, height = 4, units ="in", res = 600)
violinpltbw
dev.off()

#save violin plt only
png('Figs/lag_wqeffectsoverall-result-graphab.jpeg', width = 4, height = 4, units ="in", res = 600)
violinpltbw
dev.off()

pltdifrat <- (boxplt+violinplt + plot_layout(widths = c(2, 1), guides = "collect"))

pltdifratdet <- (boxpltdet+violinplt + plot_layout(widths = c(2, 1), guides = "collect"))

#save knitted plot
png('Figs/WQ_finalpltknitdifratdifx.png', width = 10, height = 4, units ="in", res = 600)
pltdifrat
dev.off()

#save knitted plot, other determinants
png('Figs/WQ_finalpltknitdifratdifxdet.png', width = 10, height = 4, units ="in", res = 600)
pltdifratdet
dev.off()

#for the B&W version
#knitting plotted water quality together
wq_plot_bw <- boxpltfac +violinpltbw
wq_plot_bw

#plot dif ratios
pltdifrat_bw <- (boxpltfac+violinpltbw + plot_layout(widths = c(2, 1), guides = "collect"))

#save knitted plot
png('Figs/WQ_finalpltknitdifratdifx_bw.png', width = 10, height = 4, units ="in", res = 600)
pltdifrat_bw
dev.off()

#save knitted plot, other determinants
png('Figs/WQ_finalpltknitdifratdifxdet.png', width = 10, height = 4, units ="in", res = 600)
pltdifratdet
dev.off()

#for the B&W version w lag labels
#knitting plotted water quality together
wq_plot_bw_lab <- boxpltfacread +violinpltbwread
wq_plot_bw_lab

#plot dif ratios
pltdifrat_bw_lab <- (boxpltfacread+violinpltbwread + plot_layout(widths = c(2, 1), guides = "collect"))

#save knitted plot
png('Figs/WQ_finalpltknitdifratdifx_bwlab.png', width = 10, height = 4, units ="in", res = 600)
pltdifrat_bw_lab
dev.off()

#save knitted plot, other determinants
png('Figs/WQ_finalpltknitdifratdifxdet.png', width = 10, height = 4, units ="in", res = 600)
pltdifratdet
dev.off()

###9.3.2 Im water quality effects ----
#join the wqch & revresplt dfs
imrespltwq <- left_join(wqch, imresplt, by = c("Parameters"))
imrespltwq <- imrespltwq[!is.na(imrespltwq$Improvement), ]
imrespltwq <- imrespltwq[!is.na(imrespltwq$Restoration.type), ]

imrespltwq$Result_waterqual <- imrespltwq$Improvement * imrespltwq$Result

print(imrespltwq)
summary(imrespltwq)
print(data.frame(imrespltwq$Result_waterqual, imrespltwq$Parameters))

#
#filtering just for just the imp bits
#revrespltwq <- revrespltwq %>%
#filter(Restoration.type != "Intensive")

#Classifying the parameters by group
#chemical grouping
imrespltwq <- imrespltwq %>%
  mutate(
    Group = case_when(
      Parameters %in% c("pH", "DO", "Suspended.Solids") ~ "Physiochemical",
      Parameters %in% c("DOC", "DIC", "POC") ~ "Carbon",
      Parameters %in% c("NH4..N", "NO3.", "TON") ~ "Nitrogen",
      Parameters %in% c("TP", "SRP", "TRP", "OP") ~ "Phosphorous",
      Parameters %in% c("S") ~ "Sulphur",
      Parameters %in% c("Cl") ~ "Chloride",
      Parameters %in% c("Al", "Zn", "K", "Fe", "Mn", "Mg", "Na", "Ca", "Si") ~ "Metals",
    )
  )

#revrespltwq iterations summing / mean / median
#wqperit <- lagrespltwq %>%
  group_by(Restoration.type, WeightRun, Group) %>%
  summarise(wqresult = sum(Result_waterqual, na.rm = TRUE),
            wqmean = mean(Result_waterqual, na.rm = TRUE),
            wqmedian = median(Result_waterqual, na.rm = TRUE),
            wqerror = sd(Result_waterqual, na.rm = TRUE))

#IMMEDIATE revrespltwq iterations summing / mean / median
wqimgrp <- imrespltwq %>%
group_by(Restoration.type, Group, WeightRun) %>%
  summarise(grpwqresult = sum(Result_waterqual, na.rm = TRUE))

wqperitim <- wqimgrp %>%
group_by(Restoration.type, WeightRun, Group) %>%
  summarise(wqresult = sum(grpwqresult, na.rm = TRUE),
            wqmean = mean(grpwqresult, na.rm = TRUE),
            wqmedian = median(grpwqresult, na.rm = TRUE),
            wqerror = sd(grpwqresult, na.rm = TRUE))


#investigating data
ggplot(wqperitim, aes(x=wqresult)) + 
  geom_histogram(binwidth = 0.05)


# Rewetting language quick fix code ----
#changing rewetting to drainage remediation

#when restoration is a character
lgrespltcheck <- lgresplt
lgresplt$Restoration.type[lgresplt$Restoration.type == 'Rewetting'] <- 'Drainage remediation'

lgrespltshrcheck <- lgrespltshr
lgrespltshr$Restoration.type[lgrespltshr$Restoration.type == 'Rewetting'] <- 'Drainage remediation'

wqperit$Restoration.type[wqperit$Restoration.type == 'Rewetting'] <- 'Drainage remediation'

#when restoration is a factor
revchlgmeascheck <- revchlgmeas
revchimmeasch <- revchimmeas

levels(revchlgmeas$Restoration.type)[match("Rewetting",levels(revchlgmeas$Restoration.type))] <- "Drainage remediation"

levels(revchimmeas$Restoration.type)[match("Rewetting",levels(revchimmeas$Restoration.type))] <- "Drainage remediation"

levels(rev$Restoration.type)[match("Rewetting",levels(rev$Restoration.type))] <- "Drainage remediation"
