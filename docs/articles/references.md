# bib

``` r
library(rbibutils)
```

``` r
rbibutils::bibConvert( "art1.nbib", "art1.bib", informat = "nbib", outformat = "bibtex" )
```

    $infile
    [1] "art1.nbib"

    $outfile
    [1] "art1.bib"

    $nref_in
    [1] 1

    $nref_out
    [1] 1

``` r
rbibutils::bibConvert( "art2.nbib", "art2.bib", informat = "nbib", outformat = "bibtex" )
```

    $infile
    [1] "art2.nbib"

    $outfile
    [1] "art2.bib"

    $nref_in
    [1] 1

    $nref_out
    [1] 1
