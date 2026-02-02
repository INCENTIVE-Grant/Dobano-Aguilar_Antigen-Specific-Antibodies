#!/usr/bin/env Rscript
##
## Quick script to perform basic QC on the (already nicely formatted) file
## from ISGlobal.
##
## Largely check for consistency in naming in various columns.
##
## VERSION HISTORY
## [2024-10-03 MeD] Initial version
## [2025-10-20 MeD] Updated for modified upload using Controlled Vocabulary.
##
##********************************************************************************
library(AnalysisHeader)
library(readxl)
source('Controlled-Vocab.R')

PROGRAM <- 'parse-Dobaño-Aguilar-Ab-binding-data.R'
VERSION <- 'v2.0'
options(warn=1, width=80)

runInfo <- collectRunInfo(programName=PROGRAM, version=VERSION)

## Formal names of strains used in the HI study. Do these match here?
## Note: the standard says that when 'A' strains have the HxNx
## information added, it should not be separated by a '/', but rather
## added in parentheses.  That is: "A/Brisbane/02/2018/H1N1" -->
## "A/Brisbane/02/2018(H1N1)".
KnownStrains <-    c("A/Brisbane/02/2018 (H1N1)",              "A/Brisbane/57/2007 (H1N1)",
                     "A/California/07/2019 (H1N1)",            "A/Darwin/9/2021 (H3N2)",
                     "A/Hong Kong/4801/2014 (H3N2)",           "A/Panama/2007/1999 (H3N2)",
                     "A/Singapore/INFIMH-16-0019/2016 (H3N2)", "A/Switzerland/9715293/2013 (H3N2)",
                     "A/Tasmania/503/2020 (H3N2)",             "A/Victoria/2570/2019 (H1N1)",
                     "A/Wisconsin/588/2019 (H1N1)",            "B/Austria/1359417/2021",
                     "B/Phuket/3073/2013",                     "B/Washington/02/2019")

## Translate shortened flu virus strain names to the WHO canonical form
StrainName <- data.frame(
    Nickname=c("A/Brisbane/H1N1",                 "A/California/H1N1",
               "A/Darwin/H3N2",                   "A/Guangdong-Maonan/H1N1",
               "A/Hong Kong/H3N2",                "A/Panama/H3N2",
               "A/Singapore/H3N2",                "A/Tasmania/H3N2",
               "A/Wisconsin/H1N1",                "B/Austria",
               "B/Phuket",                        "B/Washington",
               "B/Austria/Vic",                   "B/Phuket/Yam",   # QIV1 alternative spellings
               "B/Washington/Vic"
               ),

    ## WHO Strain Name
    Strain=c("A/Brisbane/02/2018 (H1N1)",              "A/California/04/2009 (H1N1)",
             "A/Darwin/9/2021 (H3N2)",                 "A/Guangdong-Maonan/SWL1536/2019 (H1N1)",
             "A/Hong Kong/45/2019 (H3N2)",             "A/Panama/2007/1999 (H3N2)",
             "A/Singapore/INFIMH-16-0019/2016 (H3N2)", "A/Tasmania/503/2020 (H3N2)",
             "A/Wisconsin/588/2019 (H1N1)",            "B/Austria/1359417/2021",
             "B/Phuket/3073/2013",                     "B/Washington/02/2019",
             "B/Austria/1359417/2021",                 "B/Phuket/3073/2013",
             "B/Washington/02/2019"
             ),
    stringsAsFactors=FALSE
)

expectedColNames <- c("plateid", "isotype", "strain", "sample_type",
                      "id", "QIV", "group", "visit", "timepoint",
                      "dilution", "urea")

dHorz <- paste(rep('=', 80), collapse='')
sHorz <- paste(rep('-', 80), collapse='')

## File I/O
inFiles <- c('INCENTIVE_long_ELDERLY.xlsx', 'INCENTIVE_long_INFANTS_CHILDREN.xlsx')
expectedSheets <- c('incentive_elderly_long', 'incentive_child&inf_long')
StartTime <- Sys.time()
Today <- format(StartTime, '%Y-%m-%d')
outFile <- paste0('INCENTIVE_QIV1_2_3-Antigen-Specific-Antibodies_', VERSION, '_', Today, '.csv')
pltFile <- paste0('INCENTIVE_QIV1_2_3-Antigen-Specific-Antibodies_', VERSION, '_', Today, '.pdf')
logName <- paste0(gsub('\\.R$', '', PROGRAM), '_', Today, '.log')

## Open the log file and collect all STDOUT & STDERR into the log file
if( !interactive() ) {
    cat("\n*** Redirecting program reporting to Log File:", logName, "\n")
    LogFile <- file(logName, open='wt')
    sink(LogFile)
    sink(LogFile, type='message')

    pdf(file=pltFile, width=10, height=8, paper='USr', pointsize=10)
}

print(runInfo)

cat("\nFILENAMES:\n",
    "\tInput: ", paste(inFiles, collapse=', '), "\n",
    "\t\tWorksheets:\n\t\t\t",
    paste(expectedSheets, collapse='\n\t\t\t'), "\n",
    "\tCSV: ", outFile, "\n",
    "\tPlot: ", pltFile, "\n",
    "\tLog: ", logName, "\n\n",
    sep='')

##********************************************************************************
##                               SUBROUTINES
##********************************************************************************
## Data are well organized. Minor re-write to CSV to have consistent columns
## names and contents.
##
## What columns to which older columns?
## For HI data, I had:
##    SubjectID = Patient ID
##    Trial     = { QIV1, QIV2, QIV3}
##    Assay     = { HI }
##    Strain    = { WHO name for flu virus }
##    Day       = { D000, D003-8, D028, D030, D058, D180, D360, FoldChange, PostVaxMax, PreVac, Responder }
##    Value     = { numerical value, including 1 or 0 for TRUE or FALSE }
##
## For this new data set there are many more kinds of values:
##    plateid   = On which plate was sample run. Useful for QC
##    well      = In which well was sample run. Expressed as both a well number, 1-384 and position
##    isotype   = { IgA, IgG, IgG1, IgG2, IgG3, IgG3, IgM }
##    strain    = { Concatonated, shortened virus name UNDERSCORE { HA, NA, HA_vacc21, HA_vacc22 } }
##    sample_type = { BL, PC, TS } = Blank, Standard, Sample
##    id        = { Subject ID or sample type }
##    QIV       = { QIV1, QIV2, QIV3 }
##    group     = { elderly, children, infants }
##    visit     = { V2, V5, BL, PC }
##    timepoint = { D0, D28 } = see D000, D028, above
##    age       = Patient age
##    age_range = Shingle of patient age: { 60-66, 67-73, 74-79 }
##    sex       = { Female, Male }
##    dilution  = Numerical dilution of standard or sample
##    urea      = Addition of 4 M urea or not
##    mfi       = Measurement
##    log10mfi  = log10(mfi), above
##
## Arnaud Marchand Data:
##    "SampleType", "Trial", "SubjectID", "Day", "Assay", "Strain", "Protein", "StrainProt",
##    "Dilution","Value","Plate","Well"
rewriteLongData <- function(d) {
    expectedCols <- c("plateid", "well", "isotype", "strain", "sample_type", "id",
                      "QIV", "group", "visit", "dilution", "urea", "mfi", "log10mfi"
                      )
    stopifnot(expectedCols %in% colnames(d) )

    ## Create an empty (single-row) data frame. Delete this row before returning result.
    ## NOTE: Avoid returning NA in factor columns so that selection of items is well defined.
    emptyCol <- rep(NA, nrow(d))
    res <- data.frame(
        SampleType=d$sample_type,      # { BL, PC, TS } = blank, standard, sample
                                       #     --> Blank, Stnd, Samp
        Trial=d$QIV,                   # { QIV1, QIV2, QIV3 } only
        SubjectID=d$id,                # Taken from 'id'. Not a perfect match to Becky's data
        Day=emptyCol,                  # Complicated to compute here. See below.
        Assay=emptyCol,                # { Antigen-specific Antibodies }
        Strain=emptyCol,               # { WHO-nomenclature for strain }
        Protein=emptyCol,              # { HA or NA }
        StrainProt=d$strain,           # Name from 'strain' column
        Isotype=d$isotype,             # { IgA, IgG, IgG1, IgG2, IgG3, IgM }
        UreaPresent=ifelse(d$urea=='urea', TRUE, FALSE),
        Dilution=as.numeric(d$dilution), # Amount that Blank, Standard or Sample was diluted
        Value=d$mfi,                   # Numeric value measured
        ValueUnit=rep('MFI', nrow(d)), # Median Fluorescence Intensity, MFI
        PlateID=d$plateid,             # ID of plate (384-well) on which sample was run
        Well=d$well,                   # Well in which sample was run (1 - 384)
        stringsAsFactors=FALSE)

    ## Clean up, change around, etc the new result, 'res'
    res$Assay <- 'SpecAb'  # FIXME: Better abbreviation for "Antigen-specific Antibodies"
    res$Protein <- gsub('_vacc[0-9]*$', '', gsub('^[^_]*_', '', res$StrainProt))

    res$Strain  <- gsub('_.*$', '', res$StrainProt)
    inx <- match(res$Strain, StrainName$Nickname)
    res$Strain <- StrainName$Strain[inx]
    stopifnot(is.na(res$Strain) == FALSE)

    ## Convert Protein "NA" to a more R-friendly name
    res$Protein[ res$Protein == "NA" ] <- 'pNA'
    res$Protein[ res$Protein == "HA" ] <- 'pHA'

    ## Dilutions of NA mean "no dilution". Dilutions of '0' mean "no
    ## dilution".  By using the multiplicative identity, 1.0, I can
    ## have a number mean "no dilution" and not require special
    ## handling ...
    res$Dilution <- ifelse(is.na(res$Dilution), 1.0,
                    ifelse(res$Dilution == 0, 1.0, res$Dilution))

    ## Convert the (spelling of) sample types
    inx <- !is.na(res$SampleType)
    res$SampleType[inx] <- ifelse(res$SampleType[inx] == 'BL', 'Blank',
                           ifelse(res$SampleType[inx] == 'PC', 'Stnd',
                           ifelse(res$SampleType[inx] == 'TS', 'Samp', 'Error')))

    ## Want no 'NA' Trial values. If "no trial", say so.
    inx <- is.na(res$Trial) & !(res$SubjectID %in% c('ERA001', 'ERA002'))
    if(any(res$SampleType[inx] == 'Samp') ) {
        cat("Samples found not associated with a Trial:\n")
        print(res[inx,])
    }
    stopifnot( res$SampleType[inx] %in% c('Blank', 'Stnd') )
    inx <- is.na(res$Trial)
    inxST <- inx & (res$SampleType == 'Blank')
    res$Trial[inxST] <- 'BL'
    inxST <- inx & (res$SampleType == 'Stnd')
    res$Trial[inxST] <- 'PC'
    inxST <- inx & (res$SampleType == 'Samp')
    res$Trial[inxST] <- 'None'

    ## Convert "Visit" into "Day" to match HAI data. Depends on which Trial.
    if(any(res$Trial %in% 'QIV1')) {
        res$Day <- ifelse(d$visit == 'V2', 'D000',
                   ifelse(d$visit == 'V5', 'D028', 'Control'))
    }
    if(any(res$Trial %in% c('QIV2', 'QIV3'))) {
        res$Day <- ifelse(is.na(d$visit), 'Control',
                   ifelse(d$visit == 'V1', 'D000',
                   ifelse(d$visit == 'V3', 'D030',
                   ifelse(d$visit == 'V4', 'D058', 'Error'))))
    }
    cat(sHorz, "\nConverting 'Visit' to 'Day'.\nTable of 'Day':\n")
    print(table(res$Day, useNA='ifany'))

    ## Return newly formed, slightly altered result
    invisible(res)
}

##********************************************************************************
##                               MAIN ROUTINE
##********************************************************************************

## Create an empty data structure to hold the WHOLE dataset
result <- NULL

## Loop over the two input files
for(f in inFiles) {
    cat(dHorz, "\nReading file:", f, "\n")
    sheetNames <- excel_sheets(f)
    cat("\tSheets:", paste(sheetNames, collapse=', '), "\n")
    ind <- match(sheetNames, expectedSheets)
    ind <- ind[ is.na(ind) == FALSE ]

    ## Read in the actual data sheet
    dat <- read_excel(path=f, sheet=expectedSheets[ind])
    cat(sHorz, "\nRead a sheet of: ", nrow(dat), " rows x ", ncol(dat), " cols.\n", sep='')
    cat("\nColumns and Types:\n")
    print(data.frame(Number=1:ncol(dat),
                     Name=colnames(dat),
                     Type=unname(sapply(dat, typeof)),
                     stringsAsFactors=FALSE
                     ))

    cat("\nColumn values:\n")
    for(cn in colnames(dat)) {
        if(cn %in% expectedColNames) {
            cat("\nValues in column '", cn, "':\n", sep='')
            ## Replace text 'NA' with a real NA, if present
            inx <- dat[[cn]] == 'NA'
            if(sum(inx) > 0) {
                cat("\tReplacing ", sum(inx), " 'NA' with real NA.\n", sep='')
                dat[[cn]][inx] <- NA
            }
            print(table(dat[[cn]], useNA='ifany'))
        }
    }

    ## Check that the "Log10 of MFI" is what it appears to be
    if( ('mfi' %in% colnames(dat)) & ('log10mfi' %in% colnames(dat)) ) {
        err <- log10(dat$mfi) - dat$log10mfi
        if(any(abs(err) > 1e-14) ) {
            plot(density(err, na.rm=TRUE))
            rug(err)
        }
    }

    ## Add the existing data set in 'dat' to the output data frame, 'result'
    result <- rbind(result, rewriteLongData(dat) )
}

##********************************************************************************
## Revamp the "StrainProt" column
## Place 'sa' data into a "cube": Subject, Day, Strain, Prot, Isotype
strainprots <- sort(unique(result$StrainProt))

cat("\nReplace Strain-Protein tag\n")
print(table(result$StrainProt, useNA='ifany'))

## Make new Strain Protein names
newSP <- NULL
for(nm in strainprots) {
    inx <- which(result$StrainProt == nm)[1]
    newSP <- c(newSP,
               paste0(result$Protein[inx], '_', gsub('^([AB]/[A-Za-z ]*)[/-].*$', '\\1', result$Strain[inx]))
               )
}

print(data.frame(Old=strainprots, New=newSP))

## Now, replace in the dataset
for(i in seq_along(strainprots)) {
    inx <- result$StrainProt == strainprots[i]
    result$StrainProt[inx] <- newSP[i]
}

cat("\nReplacement complete:\n")
print(table(result$StrainProt, useNA='ifany'))

##********************************************************************************
cat("\n", dHorz, "\nOutputing the full result data frame:\n\t", outFile, "\n", sep='')

## Clean up SubjectID that changes between Trials
result$SubjectID[ result$SubjectID == 'blanc' ] <- 'BL'

if(1 == 1) {
    ## Perform the CSV creation
    write.csv(result, file=outFile, row.names=FALSE)
} else {
    ## Don't write CSV and say so in the log
    cat("\n*** CSV not created.\n\n")
}



##********************************************************************************
## Close up
doneTime <- Sys.time()
if( !interactive() ) {
    cat("\nCompleted:", format(doneTime, "%Y-%m-%d %H:%M:%S"), "\n")
    cat("\tElapsed time:", doneTime - StartTime, "\n")

    ## Close up the log file (file = NULL)
    sink(type='message')
    sink()
    close(LogFile)
}

cat("Completed:",  format(doneTime, "%Y-%m-%d %H:%M:%S"), "\n")

##********************************************************************************
## End Of File
