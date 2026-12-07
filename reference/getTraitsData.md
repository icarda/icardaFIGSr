# Getting Trait Data for Given Accessions

Return a data frame with scores for a specific trait for given
accessions.

## Usage

``` r
getTraitsData(IG, traitID)
```

## Arguments

- IG:

  Accession numbers.

- traitID:

  Unique identifier of trait (from
  [`getTraits`](https://icarda.github.io/icardaFIGSr/reference/getTraits.md)).

## Value

A data frame with scores for the trait specified in `traitID` for the
accessions given in `IG`.

## Details

Valid inputs for `traitID` can be fetched using the
[`getTraits`](https://icarda.github.io/icardaFIGSr/reference/getTraits.md)
function.

## Author

Khadija Aouzal, Amal Ibnelhobyb, Zakaria Kehel, Fawzy Nawar

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires an ICARDA Genebank account (you are prompted to log in)
# Check trait ID for septoria and get septoria data for durum wheat
durum <- getAccessions(crop = 'Durum wheat', coor = TRUE)
durumTraits <- getTraits(crop = 'Durum wheat')
septoria <- getTraitsData(IG = durum$AccessionNumber, traitID = 145)
} # }
```
