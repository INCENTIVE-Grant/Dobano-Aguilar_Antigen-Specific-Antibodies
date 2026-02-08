# Antigen-Specific Antibodies Assay

The CSV file,
`INCENTIVE_QIV1_2_3-Antigen-Specific-Antibodies_v1.3_2025-03-27.csv`,
contains the same data as the Excel files,
`INCENTIVE_long_ELDERLY.xlsx` and
`INCENTIVE_long_INFANTS_CHILDREN.xlsx`.  The difference is a small
change in the format. All files are in _long-format_, however the CSV
file has had its header names changed to be consistent with the HI
Assay files. In addition, some of the _names_ within a column, such as
the names of the virus strains, have been converted to their canonical
form.

The CSV file is derived programatically from the Excel files.

## Column definitions of the CSV file

The columns of the CSV file are:

SampleType
: What _type_ of sample value is measured. Options are: 'Blank' =
  Sample Blank, 'Stnd' = Standard, 'Samp' = Patient Sample

Trial
: This row is from which clinical trial: *QIV1*, *QIV2*, or *QIV3*. Controls, etc are from trial 'None'.

SubjectID
: The ID used for this subject in the trial. In addition, non-sample data, e.g. controls are
  given _names_ that represent their control status: BL for blank, PC for standards, etc.

Day
: The day within the study that this sample was taken from the
  subject. Can be "D000" (Day 0), "D028" (Day 28), "D030" (Day 30), or
  "D058" (Day 58).

Assay
:  "Antigen-specific antibodies" is the name of all these assays shown as "SpecAb"

Strain
: Which influenza virus strain was the source of the protein antigen tested

Protein
: Which protein was tested, HA or NA, in this assay. (Beware of the string, "NA", here meaning neuraminadase).

StrainProt
: A short name combining the virus strain with the name of the protein tested. Taken directly from
  the Excel files. E.g."A/Brisbane/H1N1\_HA"

Isotype
: Which antibody _isotype_ was tested for specificity: IgA, IgG, IgG1, IgG2, IgG3, or IgM

UreaPresent
: A TRUE or FALSE value for the presence of Urea in the assay. Used as part of the antibody _affinity_ assay

Dilution
: A number recording the amount of dilution that the sample had.

Value
: What numerical _value_ was measured. In this assay, all measurements are in MFI: median fluorescence intensity

ValueUnit
: The unit of measure of the _Value_, above. In this data set all ValueUnits are "MFI".

PlateID
: An _identifier_ for the 384-plate on which this sample was run

Well
: The well on the plate which contained this sample.

