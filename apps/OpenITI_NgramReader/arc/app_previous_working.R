################################################################################
# adhfais_app1: Ngram Reader for OpenITI #######################################
################################################################################

# TODO:
# - need to add error handling for cases, when no data is found

################################################################################
# LOCAL Vs GIT RUNS ############################################################
################################################################################

# the app can run off the github, loading only the necessary data each time it
# is requested; the local version is significantly faster though, since no
# loading from github is necessary.
# 
# The following three lines determine how the app will run;
#    depending on whether `switch` is `GIT` or `LOC`, a different source will
#    be preferred; the paths might need some update in the final version.

#switch = "GIT"
switch = "LOC"

gitRepo  <- "https://github.com/maximromanov/ADHFAIS_APPS_DATA_CL/raw/main/" # ADHFAIS_APP1_DATA_CL
locRepo  <- "data_additional/" # FOR LOCAL TESTS

################################################################################
# 0.0 Required libraries #######################################################
################################################################################

library(shiny)
library(shinythemes)
library(data.table)
library(plotly)
require(markdown)
library(stringr)
library(tidyverse)

library(shinybusy)

options(scipen = 999)

source("functions_ngrams.R")

citationTitle <- paste0("<b>Generated with:</b> Maxim Romanov. ADHFAIS APP{ENDIX} 1: NgramReader, 2023 (<b>Data:</b> OpenITI RELEASE 2023.1.7 [CLEAN]);  ", format(Sys.time(), "%b %d, %Y"))

appTitle <- " ADHFAIS APP{ENDIX} 1: NgramReader, 2023 (OpenITI, Release ver. 2023.1.7 [CLEAN])"
citationTitle <- appTitle

################################################################################
# 0.0 Loading Data from Book Classifier ########################################
# (THIS DATA WILL BE LOADING IN THE COMPLETE APP) ##############################
################################################################################

#setwd("/Users/romanov/Dropbox/0_DataAnalysis/ADHFAIS_APPS/adhfais_app1_local/") # for debugging

meta <- readRDS("data_BC/metadata_books.rds")
urls <- readRDS("data_BC/metadata_books_urls.rds") %>% mutate(URL = str_replace(URL, ">[^<]+<", ">URL<"))
dataRaw <- readRDS("data_BC/main_data.rds")
labels <- readRDS("data_BC/comps_labels.rds")
authorsRaw <- readRDS("data_BC/rolling_authors.rds")

compsDummy <- labels %>%
  rename(compsFinal = english) %>%
  select(compsFinal) %>%
  mutate(ngramCount = 0, percentage = 0)

labelsRoll <- labels %>% arrange(english) %>%
  add_row(class = "undefined", translit = "undefined", english = "undefined") %>%
  mutate(order = row_number()) %>% mutate(order = (order - 1) * 1.15)

dataLong <- dataRaw %>%
  pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
  left_join(labels, by = c("comps" = "class")) %>%
  select(bookURI, english, index) %>%
  mutate(english = as.factor(english))

data <- dataRaw %>%
  pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
  left_join(labels, by = c("comps" = "class")) %>%
  select(bookURI, english, index) %>%
  pivot_wider(names_from = english, values_from = index)

authors <- authorsRaw %>%
  left_join(labels, by = c("comps" = "class")) %>%
  select(author, english, final) %>%
  mutate(english = as.factor(english)) %>%
  pivot_wider(names_from = english, values_from = final)

booksClassified <- dataLong %>%
  group_by(bookURI) %>% top_n(1, wt = index) %>%
  separate(bookURI, sep = "(\\.)", into = c("authorURI", "bookTitle"), remove = FALSE) %>%
  select(-bookTitle) %>%
  rename(comparables = english) %>%
  mutate(index = ifelse(index < 0.1, 0, index)) %>%
  mutate(comparables = as.character(comparables)) %>%
  mutate(comparables = ifelse(index == 0, "----", comparables)) %>%
  distinct()

############################################################################################
# 0.1.1 Generating some structures #########################################################
############################################################################################

genresVector <- booksClassified$comparables %>% unique()
periodTibble <- sprintf("%04d", seq(25, 1500, 25)) %>%
  as_tibble() %>% rename(period = value) %>%
  mutate(ngramCount = 0)

genresDummy <- ""

for(g in genresVector){
  temp <- periodTibble %>%
    mutate(compsFinal = g)
  ifelse(genresDummy == "", genresDummy <- temp, genresDummy <- genresDummy %>% add_row(temp))
}

genresDummy <- genresDummy %>%
  filter(compsFinal != "----") %>%
  select(compsFinal, period, ngramCount)
  
  
# ID, ngram, period, count
ngramDummy <- seq(25, 1500, 25) %>% as_tibble() %>%
  rename(period = value) %>% mutate(period = sprintf("%04d", period)) %>%
  mutate(ID = 0, ngram = "undefined", count = 0) %>%
  select(ID, ngram, period, count)


############################################################################################
# 0.1 Loading Data #########################################################################
############################################################################################

periodCounts <- meta %>%
  mutate(period = as.integer(substring(bookURI, 1, 4))) %>%
  mutate(period = plyr::round_any(period, 25, f = ceiling)) %>%
  group_by(period) %>%
  summarise(tokenCount = sum(tok_length))

dataFolder <- "./data/" #dataFolder <- "/Users/romanov/Dropbox/0_DataAnalysis/ADHFAIS_APPS/adhfais_app1/data/"

# NB: to speed up start, only one can be loaded and others are loaded only when requested?!

unigrams <- readRDS(paste0(dataFolder, "data_1grams5up_HI.rds"))
bigrams  <- readRDS(paste0(dataFolder, "data_2grams5up_HI.rds"))
trigrams <- readRDS(paste0(dataFolder, "data_3grams5up_HI.rds"))

bigramsLO  <- list.files(dataFolder, pattern = "data_2grams5up_LO_.*")
trigramsLO <- list.files(dataFolder, pattern = "data_3grams5up_LO_.*")

bookIDs <- readRDS(paste0(dataFolder, "metadata_bookID_bookURI_frozen.rds"))

################################################################################
# PERIOD TICK LABELS ###########################################################
################################################################################

AH2CE <- function(AH) {
  CE <- round(AH - AH/33 + 622)
  return(CE)
}

periodsAH <- c(0, 200, 400, 600, 800, 1000, 1200, 1400)
periodsAH <- seq(0,1500, 100)
periodsCE <- AH2CE(periodsAH)

xChronLabels <- paste0(periodsAH, "/", periodsCE)
xChronValues <- periodsAH

################################################################################
# PREPARING REGEXES FROM SUBMITTED QUIERIES ####################################
################################################################################

labelVar1 <- function(searchVar){
  searchVar <- str_replace_all(searchVar, "^#", "")
  searchVar <- strsplit(searchVar, "#")[[1]]
  label <- str_replace(searchVar[1], "^#| +$", "")
  return(label)
}

labelVar2 <- function(searchVar){
  searchVar <- str_replace_all(searchVar, "^#| +", "")
  searchVar <- strsplit(searchVar, "#")[[1]]
  searchVar <- searchVar[2:length(searchVar)]
  searchVar <- paste0(searchVar, collapse = "|")
  searchVar <- paste0("(RE: ", searchVar, ")")
  return(searchVar)
}

labelVar <- function(searchVar){
  return(paste(labelVar1(searchVar), labelVar2(searchVar))) 
}

regexVar <- function(searchVar){
  searchVar <- str_replace_all(searchVar, "^#| +", "")
  searchVar <- strsplit(searchVar, "#")[[1]]
  searchVar <- searchVar[2:length(searchVar)]
  searchVar <- paste0(searchVar, collapse = "|")
  searchVar <- paste0("", searchVar, "")
  print(searchVar)
  return(searchVar)
}

unifiedRegex <- function(searchVars){
  regexVector <- c()
  for (searchVar in searchVars){
    regexVector <- append(regexVector, regexVar(searchVar))
  }
  regexVector <- paste0(regexVector, collapse = "|")
  regexVector <- paste0("\\b(", regexVector, ")\\b")
  return(regexVector)
}


#searchVar <- c("#ilá #Alyh[mn]?a?")
#searchVar <- c("#ilá #Aly")
#searchVar <- c("#tasalṭana #[wf]?y?tslTn")
#labelVar1(searchVar)
#labelVar2(searchVar)
#labelVar(searchVar)
#unifiedRegex(searchVar)

#regexTest <- "#ḥaddaṯanā #[wf]?Hdvn[Ay] #[wf]?Axbrn[Ay]"
#labelVar(regexTest)
#searchVarsTest <- c("#ḥaddaṯanā #[wf]?HdvnA #vnA", "#aḫbaranā #test2 #[wf]?AxbrnA #AnA", "#anbaʾanā #[wf]?AnbAnA #nA")
#unifiedRegex(searchVarsTest[1])

#unigrams %>% filter(str_detect(ngramTR, unifiedRegex(searchVarsTest[3])))

################################################################################
# ID TO FILENAME FUNCTIONS #####################################################
################################################################################

#idToFname <- function(prefix, ngramType, ngramID){
#  fileSuffix <- plyr::round_any(ngramID, 1000, f = ceiling) / 1000
#  fileName <- sprintf(paste0(prefix, ngramType, "gram_%06d.rds"), fileSuffix)
#  return(fileName)
#}


idToFnameChrono <- function(ngramType, ngramID){
  fileSuffix <- plyr::round_any(ngramID, 1000, f = ceiling) / 1000 # 5000
  fileName <- sprintf(paste0("chrono_", ngramType, "gram_%09d.rds"), fileSuffix)
  return(fileName)
}

idToFnameBooks <- function(ngramType, ngramID){
  fileSuffix <- plyr::round_any(ngramID, 100, f = ceiling) / 100 # 500
  fileName <- sprintf(paste0("books_", ngramType, "gram_%09d.rds"), fileSuffix)
  return(fileName)
}

################################################################################
## This function gets the ids of sought-for ngrams #############################
################################################################################

# searchVars <- c("#ilá #Aly", "#ilá #Alyh[mn]?a?"); ngramType <- 1

filterData <- function(ngramType, searchVars){
  # ngramType <- "1"; searchVars <- searchVarsTest
  unifiedRegexTemp <- unifiedRegex(searchVars)
  
  print(ngramType)
  print(searchVars)
  
  # generating relevant ngramTable
  # NB: ngram data can be loaded here, instead of above; or, at least, unigrams can be loaded
  #     globally once, but bigrams and trigrams only loaded upon request; once requested they
  #     can stay loaded, but not loaded until actually requested;
  if   (ngramType == "1") {
    print("processing unigrams")
    ngramTable <- unigrams %>% filter(str_detect(ngramTR, unifiedRegexTemp)) }
  else if (ngramType == "2") {
    print("processing bigrams")
    ngramTable <- bigrams  %>% filter(str_detect(ngramTR, unifiedRegexTemp)) }
  else if (ngramType == "3") {
    print("processing trigrams")
    ngramTable <- trigrams %>% filter(str_detect(ngramTR, unifiedRegexTemp)) }
  else if (ngramType == "2L") {
    print("processing bigrams LO")
    ngramTable <- bigram %>% filter(str_detect(ngramTR, unifiedRegexTemp))
    # bigramsLO  <- list.files(dataFolder, pattern = "data_2gramsLO_.*")
    for (f in bigramsLO){
      tempData <- readRDS(paste0(dataFolder, f)) %>% filter(str_detect(ngramTR, unifiedRegexTemp))
      ngramTable <- ngramTable %>% add_row(tempData)
    }
  }
  else if (ngramType == "3L") {
    print("processing trigrams LO")
    ngramTable <- trigram %>% filter(str_detect(ngramTR, unifiedRegexTemp))
    # trigramsLO  <- list.files(dataFolder, pattern = "data_3gramsLO_.*")
    for (f in trigramsLO){
      tempData <- readRDS(paste0(dataFolder, f)) %>% filter(str_detect(ngramTR, unifiedRegexTemp))
      ngramTable <- ngramTable %>% add_row(tempData)
    }
  } else {print("unknown ngram type...")}
  
  nTypeVar <- as.integer(str_replace(ngramType, "L", ""))
  ngramTable <- ngramTable %>% mutate(nType = nTypeVar)
  print(ngramTable)
  
  resultsTemp <- ""
  
  for (searchVar in searchVars){
    #print(searchVar)
    
    if (searchVar != ""){
      labelTemp <- labelVar(searchVar) 
      regexTemp <- unifiedRegex(searchVar) # searchVar <- regexTest # unifiedRegex(searchVar)
      matches <- str_detect(ngramTable$ngramTR, regexTemp) # ngramTable <- unigrams
      tempRes <- ngramTable %>%
        filter(str_detect(ngramTable$ngramTR, regexTemp)) %>%
        mutate(label = labelTemp) %>%
        select(ID, label, ngramTR)
      
      ifelse(
        resultsTemp == "",
        resultsTemp <- tempRes,
        resultsTemp <- resultsTemp %>% add_row(tempRes)
      )
    }
  }
  
  resultsTemp <- resultsTemp %>%
    mutate(chronoFile = idToFnameChrono(nTypeVar, ID)) %>%
    mutate(bookFile   = idToFnameBooks(nTypeVar, ID))
  
  print(resultsTemp)
  
  #closeAllConnections() # necessary, otherwise there will be too many open connections
  print("> RESULTS TEMP")
  return(resultsTemp)
}

################################################################################
## This function gets all the chronological and book data ######################
################################################################################

# takes the table produced with filterData() as the main argument
# saves results into a list and returns a list of two multiple tibbles

#filtDT <- filterData("1", searchVar)
#filtDT <- filterData("2", searchVar)

# > the getData function must be corrected: 
#   - the problem is that, somehow, my data is a bit messed up and is not symmetrical (`25` is often missing,
#     or, actually, some other columns...)
#   - this can be easily resolved with data reformatting: pivot_long > add all > pivot_wider

closeAllConnections() # necessary, otherwise there will be too many open connections

getData <- function(filtDT) {
  # CHRONODATA
  keyIDs <- filtDT$ID
  chronoFiles <- filtDT$chronoFile %>% unique()
  chronoData <- ""
  
  if (switch == "LOC") {
    print("LOC")
    mainPath <- paste0(locRepo, "ngrams_per_period/")

    for (cf in chronoFiles) {
      pathTemp <- paste0(mainPath, cf)
      #print(urlTemp)
      dataTemp <- readRDS(pathTemp) %>% mutate(ID = as.integer(ID)) %>%
        filter(ID %in% keyIDs) %>% replace(is.na(.), 0) %>%
        pivot_longer(cols = matches("^\\d+$"), names_to = "period", values_to = "count") %>%
        mutate(period = sprintf("%04d", as.integer(period)))
      
      closeAllConnections()
      
      #> here: the data must be pivoted, filtered
      #print(dataTemp)
      ifelse (
        chronoData == "",
        chronoData <- dataTemp,
        chronoData <- chronoData %>% add_row(dataTemp)
      )
    }    
    
  } else {
    print("GIT")
    mainPath <- paste0(gitRepo, "ngrams_per_period/")
    
    for (cf in chronoFiles) {
      pathTemp <- paste0(mainPath, cf)
      #print(urlTemp)
      dataTemp <- readRDS(url(pathTemp, "rb")) %>% mutate(ID = as.integer(ID)) %>%
        filter(ID %in% keyIDs) %>% replace(is.na(.), 0) %>%
        pivot_longer(cols = matches("^\\d+$"), names_to = "period", values_to = "count") %>%
        mutate(period = sprintf("%04d", as.integer(period)))
      
      closeAllConnections()
      
      #> here: the data must be pivoted, filtered
      #print(dataTemp)
      ifelse (
        chronoData == "",
        chronoData <- dataTemp,
        chronoData <- chronoData %>% add_row(dataTemp)
      )
    }
  }
  
  
  # > now convert back to the wide format
  chronoData <- chronoData %>% add_row(ngramDummy) %>%
    mutate(period = as.integer(period)) %>%
    pivot_wider(names_from = period, values_from = count, names_sort = T, values_fill = 0) %>%
    filter(ngram != "undefined")
  
  print(">>> chronoData 1")
  print(chronoData)
  
  print(">>> chronoData 2")
  chronoData <- filtDT %>%
    left_join(chronoData, by = c("ID" = "ID")) %>%
    select(-chronoFile, -bookFile) %>%
    replace(is.na(.), 0)
  print(chronoData)
  
  print(">>> chronoGraph")
  chronoGraph <- chronoData %>%
    #pivot_longer(cols = `25`:`1400`, names_to = "period", values_to = "count") %>%
    pivot_longer(cols = matches("^\\d+$"), names_to = "period", values_to = "count") %>%
    group_by(label, period) %>%
    summarize(countFinal = sum(count), ngramAll = paste(unique(ngram), collapse = " ٬ ")) %>%
    mutate(period = as.integer(period)) %>%
    filter(period <= 1400) %>% filter(period >= 100) %>%
    pivot_wider(names_from = period, values_from = countFinal, names_sort = T, values_fill = 0)
  
  maxValueInPeriods <- chronoData %>%
    #pivot_longer(cols = `25`:`1400`, names_to = "period", values_to = "count") %>%
    pivot_longer(cols = matches("^\\d+$"), names_to = "period", values_to = "count") %>%
    group_by(label, period) %>%
    summarize(countFinal = sum(count), ngramAll = paste(unique(ngram), collapse = " ٬ ")) %>%
    mutate(period = as.integer(period)) %>%
    filter(period <= 1400) %>% filter(period >= 100) %>% ungroup() %>%
    select(countFinal) %>% max()
  
  print(">>> chronoTable")
  chronoTable <- chronoData %>%
    #pivot_longer(cols = `25`:`1400`, names_to = "period", values_to = "count") %>%
    pivot_longer(cols = matches("^\\d+$"), names_to = "period", values_to = "count") %>%
    mutate(period = as.integer(period)) %>%
    mutate(period = plyr::round_any(period, 100, f = ceiling)) %>%
    filter(period <= 1400) %>%  filter(period >= 200) %>%
    group_by(label, period, ngram) %>%
    #summarize(countFinal = sum(count), ngramAll = paste(unique(ngram), collapse = " ٬ ")) %>%
    summarize(countFinal = sum(count)) %>%
    mutate(period = as.integer(period)) %>%
    pivot_wider(names_from = period, values_from = countFinal, names_sort = T, values_fill = 0) %>%
    ungroup() %>% select(-label)
  
  ngrams <- chronoData %>% select(ID, ngram)
  
  # BOOKDATA
  print(">>> bookData")
  bookFiles <- filtDT$bookFile %>% unique()
  bookData <- ""
  
  # LOC / GIT Logic
  
  # chrUrl <- paste0(gitRepo, "ngrams_per_book/")
  # for (cf in bookFiles) {
  #   urlTemp <- paste0(chrUrl, cf)
  #   print(urlTemp)
  #   dataTemp <- readRDS(url(urlTemp, "rb")) %>% mutate(ID = as.integer(ngramID))
  #   ifelse (
  #     bookData == "",
  #     bookData <- dataTemp,
  #     bookData <- bookData %>% add_row(dataTemp)
  #   )
  # }
  
  if (switch == "LOC") {
    print("LOC --- books")
    mainPath <- paste0(locRepo, "ngrams_per_book/")
    
    for (cf in bookFiles) {
      pathTemp <- paste0(mainPath, cf)
      print(pathTemp)
      dataTemp <- readRDS(pathTemp) %>% mutate(ID = as.integer(ngramID))
      ifelse (
        bookData == "",
        bookData <- dataTemp,
        bookData <- bookData %>% add_row(dataTemp)
      )
    }
    
  } else {
    print("GIT --- books")
    mainPath <- paste0(gitRepo, "ngrams_per_book/")
    for (cf in bookFiles) {
      pathTemp <- paste0(mainPath, cf)
      print(pathTemp)
      dataTemp <- readRDS(url(pathTemp, "rb")) %>% mutate(ID = as.integer(ngramID))
      ifelse (
        bookData == "",
        bookData <- dataTemp,
        bookData <- bookData %>% add_row(dataTemp)
      )
      closeAllConnections()
    }
  }
  
  
  
  bookData <- filtDT %>%
    left_join(bookData, by = c("ID" = "ID")) %>%
    left_join(ngrams, by = c("ID" = "ID")) %>%
    left_join(bookIDs, by = c("bookID" = "bookID")) %>%
    select(ID, label, ngramTR, ngram, count, bookURI)
  print(bookData)
  
  # > summary by books :: table
  print(">>> bookDataSummary")
  bookDataSummary <- bookData %>% select(-ID) %>%
    group_by(label, bookURI) %>%
    #summarize(countTotal = sum(count), ngramAll = paste(ngramTR, collapse = ", ")) %>%
    summarize(countTotal = sum(count), ngramAll = paste(ngram, collapse = " ٬ ")) %>%
    left_join(booksClassified, by = c("bookURI" = "bookURI")) %>%
    mutate(finalCat = ifelse(index < 0.3, "undefined", comparables)) %>%
    ungroup() %>%
    left_join(meta, by = c("bookURI" = "bookURI")) %>% select(-arabic) %>%
    mutate(countRel = countTotal / tok_length) %>% mutate(countRel = signif(countRel, digits = 3)) %>%
    # add links to the actual files
    left_join(urls, by = c("bookID" = "bookID"), relationship = "many-to-many") %>% #select(-bookURI) %>% rename(bookURI = URL) %>%
    select(label, bookURI, URL, countTotal, countRel, tok_length, compsFinal = finalCat, compsValue = index, compsPrelim = comparables, ngramAll) %>%
    arrange(desc(countTotal))
  print(bookDataSummary)
  
  # > summary by authors :: table
  print(">>> authorDataSummary")
  authorDataSummary <- bookData %>%
    left_join(meta, by = c("bookURI" = "bookURI")) %>% select(-bookID, -arabic) %>%
    left_join(booksClassified, by = c("bookURI" = "bookURI"), relationship = "many-to-many") %>% select(-comparables, -index) %>%
    group_by(label, authorURI) %>%
    #summarize(countTotal = sum(count), ngramAll = paste(ngramTR, collapse = ", ")) %>%
    summarize(countTotal = sum(count), tokTotal = sum(tok_length), ngramAll = paste(unique(ngram), collapse = " ٬ ")) %>%
    ungroup() %>%
    mutate(countRel = countTotal / tokTotal, .before = ngramAll) %>% mutate(countRel = signif(countRel, digits = 3)) %>%
    select(label, authorURI, countTotal, countRel, tokTotal, ngramAll) %>%
    arrange(desc(countTotal))
  
  # > summary by genres/comparables: total :: radar graph > must be by types !!!
  print(">>> genreDataSummaryTotal")
  genreDataSummaryTotal <- bookDataSummary %>%
    group_by(label, compsFinal) %>%
    summarize(ngramCount = sum(countTotal)) %>%
    mutate(percentage = ngramCount / sum(ngramCount)) %>% mutate(percentage = signif(percentage, digits = 4)) %>%
    ungroup()
  print(genreDataSummaryTotal)
  
  # NORMALIZATION genreDataSummaryTotal :: add missing values
  labelTemp <- unique(genreDataSummaryTotal$label)
  finalTemp <- ""
  for (i in labelTemp){
    temp <- compsDummy %>%
      mutate(label = i, .before = compsFinal)
    ifelse(finalTemp == "", finalTemp <- temp, add_row(finalTemp, temp))
  }
  
  print("FINAL")
  print(finalTemp)
  
  genreDataSummaryTotal <- finalTemp %>%
    add_row(genreDataSummaryTotal) %>%
    group_by(label, compsFinal) %>%
    summarize(ngramCount = sum(ngramCount), percentage = sum(percentage))
  
  print("NORMALIZE genreDataSummaryTotal :: add missing values")
  print(genreDataSummaryTotal)
  # NORMALIZATION FINISHED
  
  # WORKHERE
  # > summary by genres/comparables: periods :: chrono graph
  print(">>> genreDataSummaryPeriods")
  genreDataSummaryPeriods <- bookDataSummary %>%
    mutate(period = as.integer(substring(bookURI, 1, 4))) %>%
    mutate(period = plyr::round_any(period, 25, f = ceiling)) %>%
    mutate(period = sprintf("%04d", period)) %>% arrange(period) %>%
    group_by(label, compsFinal, period) %>%
    summarize(ngramCount = sum(countTotal)) %>% ungroup() %>% 
    add_row(genresDummy) %>%
    mutate(label = ifelse(is.na(label), "dummy", label)) %>%
    group_by(label, compsFinal, period) %>% 
    summarize(ngramCount = sum(ngramCount)) %>% ungroup() %>% 
    #mutate(ngramCountMax = max(ngramCount)) %>% 
    mutate(ngramCountNorm = ngramCount/maxValueInPeriods) %>% select(-ngramCount) %>%
    pivot_wider(names_from = period, values_from = ngramCountNorm, names_sort = T, values_fill = 0) %>%
    arrange(compsFinal) %>%
    #mutate(order = row_number(), .after = compsFinal) %>% mutate(order = (order - 1) * 1.15) %>%
    pivot_longer(cols = `0025`:`1500`, names_to = "periods", values_to = "freqsNorm") %>%
    mutate(periods = as.integer(periods)) %>% filter(periods <= 1400, periods >= 100) %>% filter(label != "dummy")
  
  print(genreDataSummaryPeriods)
  
  print("NORMALIZATION :: genreDataSummaryPeriods")
  # NORMALIZATION :: genreDataSummaryPeriods
  labelsRoll <- labels %>% arrange(english) %>%
    add_row(class = "undefined", translit = "undefined", english = "undefined") %>%
    mutate(order = row_number()) %>% mutate(order = (order - 1) * 1.15) %>%
    rename(compsFinal = english) %>% select(compsFinal, order)
  
  gdsCmp <- tibble(compsFinal = unique(labelsRoll$compsFinal))
  gdsLab <- tibble(label = unique(genreDataSummaryPeriods$label))
  gdsPer <- tibble(periods = seq(100, 1400, 25))
  
  finalGDS <- gdsCmp %>% expand(gdsCmp, gdsLab, gdsPer) %>%
    mutate(freqsNorm = 0) %>%
    #left_join(labelsRoll) %>%
    select(label, compsFinal, periods, freqsNorm) %>%
    unique()
  print("finalGDS")
  print(finalGDS)
  
  genreDataSummaryPeriods <- genreDataSummaryPeriods %>%
    add_row(finalGDS) %>%
    left_join(labelsRoll) %>%
    group_by(label, compsFinal, order, periods) %>%
    summarize(freqsNorm = sum(freqsNorm))
  
  print("NORMALIZED: genreDataSummaryPeriods")
  print(genreDataSummaryPeriods)
  
  genreDataSummaryTotal <- finalTemp %>%
    add_row(genreDataSummaryTotal) %>%
    group_by(label, compsFinal) %>%
    summarize(ngramCount = sum(ngramCount), percentage = sum(percentage))
  
  print("NORMALIZE genreDataSummaryPeriods :: add missing values")
  print(genreDataSummaryPeriods)
  # NORMALIZATION FINISHED
  
  closeAllConnections() # necessary, otherwise there will be too many open connections
  
  results <- list(# TEMP - start
    bookData = bookData,
    # TEMP - end
    chronoGraph = chronoGraph,
    chronoTable = chronoTable,
    booksTable = bookDataSummary,
    authorsTable = authorDataSummary,
    compsTotalGraph = genreDataSummaryTotal,
    compsPeriodsGraph = genreDataSummaryPeriods)
  print(">>> DATA PROCESSED SUCCESFULY")
  return(results)
  #return(chronoTable)
}

#searchVarsTest <- c("#ḥaddaṯanā #[wf]?Hdvn[Ay] #test1", "#aḫbaranā #test2 #[wf]?Axbrn[Ay]", "#anbaʾanā #[wf]?AnbAn[Ay] #test3")
#searchVarsTest <- c("#ḥaddaṯanā #[wf]?Hdvn[Ay]")

#searchVar <- c("#tasalṭana #[wf]?y?tslTn")
#filtDT <- filterData("1", searchVarsTest)
#test <- getData(filtDT)
#searchVar <- "#al-Qāhiraŧ #[wfb]?AlqAhro"
#test <- getData(filterData("1", searchVarsTest))

#test[["bookData"]]
#chronoGraph <- test[["chronoGraph"]]
#test[["chronoTable"]]
#test[["authorsTable"]]
#bookDataSummary <- test[["booksTable"]]
#compsTotalGraph <- test[["compsTotalGraph"]]
#compsPeriodsGraph <- test[["compsPeriodsGraph"]]


################################################################################
## NGRAM VIZ FUNCTIONS #########################################################
################################################################################

radarPlotWidth  <- 1200
radarPlotHeight <-  800

rollPlotWidth  <- 1200
rollPlotHeight <-  800

chronoPlotWidth  <- 1200
chronoPlotHeight <-  500

# TEMPORARY VALUES #############################################################
multiplier <- 1
timeVar <- format(Sys.time(), "D%Y%m%dT%H%M%S")
smoothVar <- 0.3
relOrAbs <- "absolute"
colors <- c("black", "#0383c0", "darkgreen", "red", "orange", "black", "#000000")

################################################################################
# NGRAMS OVER TIME #############################################################
################################################################################

# one function, different views:
# - smoothing done through a changing slider parameter
# - the same function produces abs and rel
# - 

chronoNgrams <- function(chronoGraph, smoothVar, relOrAbs, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0("ADHFAIS_APP1_", timeVar, "_Ngrams_chronoGraph_", relOrAbs),
    width = 1200, height = 500
  )
  
  dataTemp <- chronoGraph %>%
    #pivot_longer(cols = `25`:`1400`, names_to = "period", values_to = "frequencies") %>%
    pivot_longer(cols = matches("^\\d+$"), names_to = "period", values_to = "frequencies") %>%
    mutate(period = as.integer(period)) %>%
    left_join(periodCounts, by = c("period" = "period")) %>% select(-ngramAll) %>%
    mutate(freqAbs = frequencies, freqRel = frequencies/tokenCount) %>%
    select(label, period, freqAbs, freqRel)
  
  if (relOrAbs == "absolute") {
    temp <- dataTemp %>% mutate(freq = freqAbs) %>% select(label, period, freq)
  } else {
    temp <- dataTemp %>% mutate(freq = freqRel) %>% select(label, period, freq)
  }
  
  print(">>> DATA BEFORE SMOOTHING...")
  print(temp)
  #print(temp$freq)

  # apply smoothing :: variable between 0.1 (no smoothing) and 0.3
  if (smoothVar == 0.1) {
    temp <- temp
  } else {
    temp <- temp %>%
      mutate(freq = replace_na(freq, 0)) %>%
      group_by(label) %>%
      mutate(freq = predict(loess(freq ~ period, span = smoothVar))) %>%
      mutate(freq = ifelse(freq < 0, 0, freq))
  }
  
  print(">>> DATA AFTER SMOOTHING...")
  print(temp)
  
  fig <- plot_ly(temp, x = ~period, y = ~freq, split = ~label,
                 line = list(color = ~label, width = 2),
                 #marker = list(color = ~label),
                 type = 'scatter',
                 mode = 'lines+markers+text',
                 width = chronoPlotWidth*multiplier,
                 height = chronoPlotHeight*multiplier)

  if (smoothVar == 0.1) {
    yTitle = paste0(relOrAbs, " frequencies (no smoothing)")
  } else {
    yTitle = paste0(relOrAbs, " frequencies with LOESS smoothing (", smoothVar, ")")
  }
  
  #xChronLabels <- paste0(periodsAH, "/", periodsCE)
  #xChronValues <- periodsAH
  
  yAxis <- list(tickfont = list(color = "black"), showticklabels = TRUE, side = "left", title = yTitle)
  xAxis <- list(
    ticktext = as.list(xChronLabels),
    tickvals = as.list(xChronValues),
    tickmode = "array",
    tickfont = list(color = "black"),
    showticklabels = TRUE,
    side = "bottom",
    title = citationTitle)
  
  # FINAL
  fig <- fig %>% layout(
    font = list(family = "Brill", size = 14),
    showlegend = T,
    legend = list(x = 0.75, y = 1, font = list(family = "Courier New", size = 16, color = 'black')),
    xaxis  = xAxis, yaxis  = yAxis) %>%
    config(toImageButtonOptions = saveConfig)
  fig
}

#compsTotalGraph <- test[["compsTotalGraph"]]
#timeVar <- format(Sys.time(), "D%Y%m%dT%H%M%S")
#radarPlotNgrams(compsTotalGraph, multiplier, timeVar)
#chronoNgrams(chronoGraph, 0.15, "relative", multiplier, timeVar)

################################################################################
# NGRAMS OVER COMPS RADAR ######################################################
################################################################################

radarPlotNgrams <- function(compsTotalGraph, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0("ADHFAIS_APP1_", timeVar, "_Ngrams_in_Comps_RADAR"),
    width = 1200, height = 900
  )
  
  #print(compsTotalGraph)
  topValue <- max(compsTotalGraph$percentage)
  
  temp <- compsTotalGraph %>% select(-ngramCount) %>%
    pivot_wider(names_from = compsFinal, values_from = percentage, values_fill = 0)
  
  fig <- plot_ly(
    type = 'scatterpolar',
    fill = 'toself',
    #line = list(color = colors[1]), #'rgb(0, 100, 0)'),
    fill = "toself",
    #fillcolor = colors[1], #"rgba(0, 100, 0, 0.6)",
    mode = 'lines+markers+text',
    width = radarPlotWidth*multiplier,
    height = radarPlotHeight*multiplier,
  ) %>% config(toImageButtonOptions = saveConfig)
  
  items <- temp$label %>% unique
  
  # ADD THE RESULTS - TRACE BY TRACE
  colorCounter <- 1
  for (i in items) {
    traceTemp <- compsTotalGraph %>% filter(label == i) %>% select(-ngramCount) %>%
      arrange(compsFinal) %>%
      pivot_wider(names_from = compsFinal, values_from = percentage, values_fill = 0)
    
    colorCounter <- colorCounter + 1
    color <- colors[colorCounter]
    
    print("radarPlotNgrams:: data")
    print(traceTemp)
    
    fig <- fig %>%
      add_trace(
        name = i,
        r = as.numeric(traceTemp[1,][2:length(colnames(traceTemp))]),
        theta = colnames(traceTemp)[2:length(colnames(traceTemp))]
        #fill = "toself", #"rgba(255, 255, 0, 0.6)" # rgb(3,131,192)
        #fillcolor = colors[colorCounter], # colors[colorCounter],
        #line = list(color = colors[colorCounter]), # list(color = colors[colorCounter]),
        #marker = list(color = colors[colorCounter]) # list(color = colors[colorCounter])
      )
  }
  
  # FINAL
  fig <- fig %>% layout(
    font = list(family = "Brill", size = 14),
    images = list(  
      list(  
        #source = qrCodeOnlineLink,  
        xref = "paper",  
        yref = "paper",  
        x = 1.00,  
        y = 0.0,
        sizex = 0.15,  
        sizey = 0.15,  
        xanchor="right",  
        yanchor="bottom" 
      )
    ),
    polar = list(
      radialaxis = list(
        visible = T,
        range = c(-0.1, topValue) # instead of 1, this should be a selected value (highest from percentage)
      )
    ),
    showlegend = T)
  fig
}

#compsTotalGraph <- test[["compsTotalGraph"]]
#timeVar <- format(Sys.time(), "D%Y%m%dT%H%M%S")
#radarPlotNgrams(compsTotalGraph, multiplier, timeVar)

################################################################################
# COMPS OVER TIME ##############################################################
################################################################################

# > a subset 

NgramsCompsOverTimeWithGGPLOT <- function(compsPeriodsGraph, ngramVal, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0("ADHFAIS_APP1_", timeVar, "_Ngram_Comps_Over_Time"),
    width = 1200, height = 600
  )
  
  print(ngramVal)
  print(labelVar(ngramVal))
  
  print(compsPeriodsGraph)
  
  # ngramVal <- ""
  if (ngramVal == ""){
    graphHeader <- "Nothing has been selected..."
    p <- ggplot() + xlim(0, 1) + ylim(0, 1) +theme_void() +
      annotate("text", x = 0.5, y = 0.5, label = graphHeader, 
               size = 6, colour = "black")
      
  } else {
    graphHeader <- paste0("Results for: ", labelVar(ngramVal))
    # renormalize
    maxValueAbsolute <- max(compsPeriodsGraph$freqsNorm)
    temp <- compsPeriodsGraph %>%
      filter(label == labelVar(ngramVal)) %>%
      #mutate(freqsMax = max(freqsNorm)) %>% 
      mutate(freqsNorm = (freqsNorm/maxValueAbsolute)) %>%
      #mutate(freqsNorm = ifelse(is.na(freqsNorm), 0, freqsNorm)) %>%
      #mutate(y1 = freqsNorm + order, y2 = ifelse(freqsNorm == 0, NA, freqsNorm + order))
      mutate(y1 = freqsNorm + order, y2 = ifelse(freqsNorm == 0, NA, freqsNorm + order)) %>%
      mutate(y3 = ifelse(freqsNorm == 0, NA, y2))
    
    print("NgramsCompsOverTimeWithGGPLOT:: data")
    print(temp)
    
    # LABELS
    labelsRoll2 <- temp %>% select(compsFinal, order) %>% distinct()
    breaksL <- labelsRoll2$order
    labelsL <- labelsRoll2$compsFinal
    
    labelsX <- seq(100, 1400, 100)
    
    p <- ggplot(temp) +
      geom_step(aes(x = periods, y = y1, col=compsFinal), size = 0.25) +
      geom_step(aes(x = periods, y = y2, col=compsFinal), size = 0.5) +
      geom_point(aes(x = periods, y = y3, col=compsFinal), size = 0.75) +
      
      #scale_color_manual(values = rep(colors[2], times=length(labelsL))) +
      scale_color_manual(values = rep(c("darkgreen"), times=length(labelsL))) + #HERE colors[colorCounter]
      theme_minimal(base_family = "Brill", base_size = 12) +
      labs(
        title = graphHeader, #paste0("Rolling assessment of: ", selectedBook),
        y = "", # paste0("Rolling assessment of: ", selectedBook),
        x = "", #paste0("Rolling assessment of: ", selectedBook))
      ) +
      theme(#plot.title = element_text(hjust=0.0),
        legend.position = "none",
        #axis.text.x = element_blank(), #remove x axis labels
        #axis.ticks.x = element_blank(), #remove x axis ticks
        #axis.text.y = element_blank(),  #remove y axis labels
        #axis.title.y = element_text(size = 18, vjust = 1),
        axis.text.y = element_text(size = 14, face = "italic", hjust=0, vjust=1),
        axis.ticks.y = element_blank()  #remove y axis ticks
      ) +
      scale_y_continuous(breaks = breaksL, labels = labelsL) +
      scale_x_continuous(breaks = labelsX, labels = labelsX)
  }
  #p 
  ggplotly(p, tooltip = "label",
           width = rollPlotWidth*multiplier,
           height = rollPlotHeight*multiplier) %>%
    config(toImageButtonOptions = saveConfig)
}

#multiplier <- 1
#timeVar <- format(Sys.time(), "D%Y%m%dT%H%M%S")
#ngramVal <- "#aḫbaranā #[wf]?Axbrn[Ay]"
#ngramVal <- "#tasalṭana #[wf]?y?tslTn"
#NgramsCompsOverTimeWithGGPLOT(compsPeriodsGraph, ngramVal, multiplier, timeVar)

############################################################################################
# 1.0 User Interface #######################################################################
############################################################################################

ui <- shinyUI(
  
  navbarPage(
    theme = shinytheme("readable"), # spacelab+, simplex, readable+, lumen, journal, united,
    #theme = "united.min.css",
    
    div(img(src = "RM_600.png", height = "25"), appTitle, windowTitle = appTitle),
    
    # THE FOLLOWING UPDATES THE COLOR OF THE CODE TEXT STYLE
    tags$head(
      tags$style(HTML("
      code{padding: 2px 4px;
            font-size: 90%;
            color: #0091FA;
            background-color: #ffffff;
            border-radius: 4px;
      }"))
    ),
    
    
    tabPanel(title = "Ngram Data Analyses",
             
             # BUSY SPINNERS
             # epic spinners: "flower", "pixel", "hollow-dots", "intersecting-circles", "orbit",
             # "radar", "scaling-squares", "half-circle", "trinity-rings", "fulfilling-square",
             # "circles-to-rhombuses", "semipolar", "self-building-square", "swapping-squares",
             # "fulfilling-bouncing-circle", "fingerprint", "spring", "atom", "looping-rhombuses",
             # "breeding-rhombus" - fixed size
             # spinkit: "double-bounce", "circle", "bounce", "folding-cube", "rotating-plane",
             #"cube-grid", "fading-circle", "dots", "cube"
             add_busy_spinner(spin = "circle",
                              color = "#0091FA",
                              position = "full-page",
                              margins = c(10, 10),
                              height = "200px",
                              width = "200px",
                              onstart = TRUE),
             add_busy_bar(color = "#0091FA", height = "5px"),
             # BUSY SPINNERS
             
             sidebarPanel(width = 3,
                          includeMarkdown("./www/intro_ngram_short.md"),
                          #textInput(inputId="text1", label = "Ngram Group", value = "#(?) Ibn al-Jawzī #.*q[Aw]l_Abn_Aljwzy"),# #(?) Ibn al-Jawzī #.*_Abn_Aljwzy
                          textInput(inputId="prefix", label = "Filename Prefix (optional)", value = "transmission_terms"),
                          hr(style = "border-top: 1px solid #000000;"),
                          textInput(inputId="text1", label = "Ngram Group 1", value = "#ḥaddaṯa-nā #[wf]?Hdvn[Ay]"), #
                          textInput(inputId="text2", label = "Ngram Group 2", value = "#aḫbara-nā #[wf]?Axbrn[Ay]"),
                          textInput(inputId="text3", label = "Ngram Group 3", value = "#anbaʾa-nā #[wf]?AnbAn[Ay]"),
                          #textInput(inputId="text4", label = "Line 4", value = ""),
                          #textInput(inputId="text5", label = "Line 5", value = ""),
                          #includeMarkdown("./www/transliteration.md"), br(),
                          actionButton(inputId="go", label="Show results"), br(), br(),
                          radioButtons(inputId = "ngramTypeSelector",
                                       label = "ngram Type",
                                       choiceNames = list("1", "2", "3", "2L", "3L"),
                                       choiceValues = list("1", "2", "3", "2L", "3L"),
                                       selected = "1",
                                       inline = TRUE,
                                       width = "100%"),
                          sliderInput("ngramSmoothing", "Chronological Ngrams Smoothing", min = 0.1, max = 0.3, value = 0.20, step = 0.01),
                          markdown("The default value of 0.2 appears to be a good option for chronological ngrams; you can adjust this value within the provided window."),
                          sliderInput("ngramPlotSize", "Graph sizing", min = 0.1, max = 2, value = 1.0, step = 0.1),
                          markdown("You can move the slider to the left/right to decrease/increase the size of graphs in order to adjust it to your screen."),
                          includeMarkdown("https://raw.githubusercontent.com/maximromanov/ADHFAIS_APPS_DATA_CL/main/citations_for_apps/adhfais_app1.md"), br(),
                          p("Last update: 2023-07-12"),
                          
             ),
             mainPanel(
               h3("General Instructions"),
               includeMarkdown("./www/intro_short.md"), br(),
               
               h3("Graphs of Relative and Absolute Frequencies of Ngrams"),
               #includeMarkdown("./www/ngrams_chrono.md"), br(),
               downloadButton("chronoAbsDownload", "Download Data"), br(),
               plotlyOutput('chronoAbs', width = "auto", height = "auto"), br(),
               plotlyOutput('chronoRel', width = "auto", height = "auto"), br(),
               
               h3("Distribution of Ngrams over Comparables: Radar Graph"),
               #includeMarkdown("./www/ngrams_over_genres.md"), br(),
               plotlyOutput('compsRadar', width = "auto", height = "auto"), br(),
               
               h3("Distribution of Ngrams over Comparables: Chronological perspective"),
               #includeMarkdown("./www/ngrams_over_genres_chrono.md"), br(),
               plotlyOutput('compsOverTime1', width = "auto", height = "auto"), br(),
               plotlyOutput('compsOverTime2', width = "auto", height = "auto"), br(),
               plotlyOutput('compsOverTime3', width = "auto", height = "auto"), br(),
               
               h3("Distribution of Ngrams over Comparables"),
               #includeMarkdown("./www/ngrams_over_genres_data"), br(),
               DT::dataTableOutput('compsTotalGraph'),
               downloadButton("compsTotalGraphDownload", "Download Data"),
               
               h3("Results by Centuries (for each individual ngram)"),
               #includeMarkdown("./www/ngrams_byCenturies_data"), br(),
               DT::dataTableOutput('chronoTableOut'),
               downloadButton("chronoTableOutDownload", "Download Data"),
               
               h3("Results by Authors"),
               #includeMarkdown("./www/ngrams_byAuthors_data"), br(),
               DT::dataTableOutput('authorsTableOut'),
               downloadButton("authorsTableOutDownload", "Download Data"),
               
               h3("Results by Books"),
               #includeMarkdown("./www/ngrams_byBooks_data"), br(),
               DT::dataTableOutput('booksTableOut'),
               downloadButton("booksTableOutDownload", "Download Data"), br(),
      
             )
             
    ),
    
    # tabPanel(title = "About",
    #          sidebarPanel(
    #            #h4("Transliteration scheme"),
    #            includeMarkdown("./www/development_version.md"),br(),
    #            includeMarkdown("./www/citation.md")
    #          ),
    #          mainPanel(
    #            includeMarkdown("./www/intro.md")
    #          )
    # )
  )
)



############################################################################################
# 2.0 Server ###############################################################################
############################################################################################

server <- function(input, output) {
  
  timeVar <- eventReactive(input$go, {format(Sys.time(), "D%Y%m%dT%H%M%S")})
  smoothVar <- eventReactive(input$go, {input$ngramSmoothing})
  sizeVar <- eventReactive(input$go, {input$ngramPlotSize})
  
  prefix <- eventReactive(input$go, {input$prefix})

  textVar1 <- eventReactive(input$go, {input$text1})
  textVar2 <- eventReactive(input$go, {input$text2})
  textVar3 <- eventReactive(input$go, {input$text3})
  
  mainData <- eventReactive(input$go,
                            {getData(filterData(
                              input$ngramTypeSelector,
                              c(input$text1, input$text2, input$text3)
                            ))})
  
  # mainData <- reactive({
  #   validate(
  #     need(nrow(mainDataTest) != 0, "No results for your search! Make sure to transliterate your query correctly.")
  #   )
  #   mainDataTest
  # })
  
  # TABLES & TABLE DOWNLOAD
  output$chronoTableOut  <- DT::renderDataTable({mainData()[["chronoTable"]]}, options = list(pageLength = 10, autoWidth = TRUE))
  output$chronoTableOutDownload <- downloadHandler(filename = function() {paste("ADHFAIS_APP1_", prefix(), "_", timeVar(),  "_chronoTableOut.tsv", sep="")},
                                                    content = function(file) {write.table({mainData()[["chronoTable"]]}, file, sep = "\t", row.names = FALSE)})

  output$authorsTableOut <- DT::renderDataTable({mainData()[["authorsTable"]]}, options = list(pageLength = 10, autoWidth = TRUE))
  output$authorsTableOutDownload <- downloadHandler(filename = function() {paste("ADHFAIS_APP1_", prefix(), "_", timeVar(), "_authorsTableOut.tsv", sep="")},
                                                    content = function(file) {write.table({mainData()[["authorsTable"]]}, file, sep = "\t", row.names = FALSE)})
  
  output$booksTableOut   <- DT::renderDataTable({mainData()[["booksTable"]]}, options = list(pageLength = 10, autoWidth = TRUE), escape = FALSE)
  output$booksTableOutDownload <- downloadHandler(filename = function() {paste("ADHFAIS_APP1_", prefix(), "_", timeVar(), "_booksTableOut.tsv", sep="")},
                                                    content = function(file) {write.table({mainData()[["booksTable"]]}, file, sep = "\t", row.names = FALSE)})
  
  output$compsTotalGraph   <- DT::renderDataTable({mainData()[["compsTotalGraph"]]}, options = list(pageLength = 17, autoWidth = TRUE))
  output$compsTotalGraphDownload <- downloadHandler(filename = function() {paste("ADHFAIS_APP1_", prefix(), "_", timeVar(), "_compsTotalGraph.tsv", sep="")},
                                                    content = function(file) {write.table({mainData()[["compsTotalGraph"]]}, file, sep = "\t", row.names = FALSE)})
  
  # GRAPHS
  # NOTE: use sizeVar() i you want to resize only when the "GO" button is clicked; this will rerun everything
  #       use input$ngramPlotSize to simply resize the plot, without rerunning everything; this is better in this case
  #       similarly with smoothVar() and input$ngramSmoothing
  
  output$chronoAbs     <- renderPlotly(chronoNgrams({mainData()[["chronoGraph"]]}, input$ngramSmoothing, "absolute", input$ngramPlotSize, paste0(prefix(), "_", timeVar())))
  output$chronoAbsDownload <- downloadHandler(filename = function() {paste("ADHFAIS_APP1_", prefix(), "_", timeVar(),  "_chronoGraphAbsolute.tsv", sep="")},
                                                   content = function(file) {write.table({mainData()[["chronoGraph"]]}, file, sep = "\t", row.names = FALSE)})
  
  output$chronoRel     <- renderPlotly(chronoNgrams({mainData()[["chronoGraph"]]}, input$ngramSmoothing, "relative", input$ngramPlotSize, paste0(prefix(), "_", timeVar())))
  output$compsOverTime1 <- renderPlotly(NgramsCompsOverTimeWithGGPLOT({mainData()[["compsPeriodsGraph"]]}, textVar1(), input$ngramPlotSize, paste0(prefix(), "_", timeVar(), "_1")))
  output$compsOverTime2 <- renderPlotly(NgramsCompsOverTimeWithGGPLOT({mainData()[["compsPeriodsGraph"]]}, textVar2(), input$ngramPlotSize, paste0(prefix(), "_", timeVar(), "_2")))
  output$compsOverTime3 <- renderPlotly(NgramsCompsOverTimeWithGGPLOT({mainData()[["compsPeriodsGraph"]]}, textVar3(), input$ngramPlotSize, paste0(prefix(), "_", timeVar(), "_3")))
  output$compsRadar    <- renderPlotly(radarPlotNgrams({mainData()[["compsTotalGraph"]]}, input$ngramPlotSize, paste0(prefix(), "_", timeVar())))
  
  #test[["bookData"]]
  #test[["chronoGraph"]]
  #test[["chronoTable"]]
  #test[["authorsTable"]]
  #test[["booksTable"]]
  #test[["compsTotalGraph"]]
  #test[["compsPeriodsGraph"]]
  
}

############################################################################################
# 3.0 Start Your Engines! ##################################################################
############################################################################################

shinyApp(ui = ui, server = server)