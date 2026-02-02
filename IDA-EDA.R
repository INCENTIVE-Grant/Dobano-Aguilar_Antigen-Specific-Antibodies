## This code now is just a receptical for material ripped out of
## "parse-Dobaño-Aguilar-Ab-binding-data.R", as I convert it to
## just a CSV maker.
##
##********************************************************************************

## Curve Fitting (5PL) Routines
library(lattice)
library(nplr)

source('getInitial.R')
source('fit5pl.R')


##********************************************************************************
## Data plots

## Initial overview of the standard curves
for(plate in sort(unique(result$Plate))) {
    ## Plot a whole plate of standard curves at a time
    print(xyplot(Value ~ Dilution | StrainProt + Isotype, data=result,
                 subset= (SampleType == 'Stnd') & (Trial == 'PC') & (PlateID == plate),
                 group=UreaPresent,
                 scales=list(x = list(log = 10), y = list(log = 10)),
                 xlab='Dilution', ylab='MFI',
                 main=paste0("Standard Curves on plate: ", plate)
                 ))
}

for(plate in sort(unique(result$Plate))) {
    ## Plot a whole plate of sample values
    print(densityplot(~ Value | StrainProt + Isotype, data=result,
                      subset= (SampleType == 'Samp') & (PlateID == plate) & (UreaPresent==FALSE),
                      scales=list(x = list(log = 10)),
                      plot.points='rug',
                      xlab='Dilution', ylab='MFI',
                      main=paste0("Standard Curves on plate: ", plate)
                      ))
}

## Plot a whole plate of BLANK values
print(dotplot(Value ~ PlateID | StrainProt + Isotype, data=result,
              subset= (SampleType == 'Blank') & (UreaPresent==FALSE),
                                        #scales=list(y = list(log = 10)),
              xlab='Plate', ylab='MFI', las=2,
              main=paste0("Blanks on Plates")
              ))

## Subset just the immunoglobin
for(isotype in sort(unique(result$Isotype))) {
    for(plate in sort(unique(result$Plate))) {
        print(xyplot(Value ~ Dilution | StrainProt, data=result,
                     subset= (SampleType == 'Stnd') & (Trial == 'PC') & (PlateID == plate) &
                         (Isotype == isotype),
                 group=UreaPresent,
                 scales=list(x = list(log = 10), y = list(log = 10)),
                 xlab='Dilution', ylab='MFI',
                 main=paste0('Std Curves, Isotype ', isotype, ', plate: ', plate)
                 ))
    }
}

print(xyplot(Value ~ Dilution | Isotype, data=result,
             group=PlateID,
             subset= (SampleType == 'Stnd') & StrainProt == 'pHA_A/Brisbane' & UreaPresent==FALSE,
             scales=list(x = list(log = 10), y = list(log = 10)),
             xlab='Dilution', ylab='MFI',
             main=paste0('Std Curves')
             ))

##********************************************************************************
## Try some curve fitting by nplr
isotypes <- sort(unique(result$Isotype))
strains  <- sort(unique(result$Strain))
plates   <- sort(unique(result$PlateID))

fivePL <- function(x, A, B, xmid, D, S) {
    y <- A + (D - A)/(1 + exp(log(2^(1/S) - 1) + B * (xmid - x)))^S
    return(y)
}

addFivePL <- function(x, m, numpts=100, ...) {
    xrng <- range(x, na.rm=TRUE)
    if(par('xlog') == TRUE) {
        ## Plot x-axis is logged. Space points accordingly.
        xpts <- 10^seq(log(xrng[1]), log(xrng[2]), length=numpts)
    } else {
        xpts <- seq(xrng[1], xrng[2], length=numpts)
    }
    y <- fivePL(xpts, A=coef(m)['A'], B=coef(m)['B'], xmid=coef(m)['xmid'],
                D=coef(m)['D'], S=coef(m)['S'])
    lines(xpts, y, ...)
}


for(isotype in isotypes) {
    for(strain in strains) {
        for(plate in plates) {
            cat("Fitting: Isotype='", isotype, "' Strain='", strain, "' Plate='", plate, "'\n", sep='')
            inxStnd <- result$SampleType == 'Stnd' & result$Isotype == isotype &
                result$Strain == strain & result$Plate == plate & result$UreaPresent == FALSE
            inxSamp <- result$SampleType == 'Samp' & result$Isotype == isotype &
                result$Strain == strain & result$Plate == plate & result$UreaPresent == FALSE
            inxBlnk <- result$SampleType == 'Blank' & result$Isotype == isotype &
                result$Strain == strain & result$Plate == plate & result$UreaPresent == FALSE
            cat("\tCount of Standard Points:", sum(inxStnd), "\n")
            if(sum(inxStnd) > 0) {
                cat("\tValue of Blanks:", paste(result$Value[inxBlnk], collapse=', '), "\n")
                cat("\tRange of Sample Values:", paste(range(result$Value[inxSamp]), collapse=' - '), "\n")
            }
            ## Display the data
            plot(result$Dilution[inxStnd], result$Value[inxStnd], log='xy',
                 xlab='Dilution', ylab='MFI',
                 main=paste0(isotype, ' x ', strain, " on plate ", plate))

            ##m <- nplr(x=result$Dilution[inxStnd], y=convertToProp(result$Value[inxStnd]))
            m <- fit5pl(x=result$Dilution[inxStnd], y=result$Value[inxStnd])

            ## Add information if the curve did fit
            pltRng <- 10^par('usr')
            if(class(m) != 'nls') {
                print(m)
                text(pltRng[1], pltRng[4], m, adj=c(-0.3, 1.3), cex=0.8)
            } else {
                x <- result$Dilution[inxStnd]
                xrng <- range(x, na.rm=TRUE)
                addFivePL(x, m, col='red')
                blanks <- result$Value[inxBlnk]
                points( rep(xrng[1] + (xrng[2] - xrng[1]) * 0.2, length(blanks)), blanks, col='blue')
                coefStr <- paste(paste0(names(coef(m)), "=", signif(coef(m), 4)), collapse=', ')
                text(pltRng[1], pltRng[4], coefStr, adj=c(-0.3, 1.3), cex=0.8)
            }
        }
    }
}

## Material for plotting outlier
if(1 == 0) {
    isotype <- 'IgM'
    strain <- strains[2]
    ## Run the inner loop above to set "inxSamp"
    inxD0 <- inxSamp & result$Day == 'D000'
    inxD28 <- inxSamp & result$Day == 'D028'
    ## Plot the "outlier"
    plot(result$Value[inxD0], result$Value[inxD28],
         xlab='Day 0 (MFI)', ylab='Day 28 (MFI)',
         main='IgM x A/California/04/2009')
    text(900, 36000, 'ATW070', adj=c(-0.5, 1.2))
}

