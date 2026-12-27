# Read the mapping from GTAP's regions and sectors to the model's

The default keeps the UAE and 29 of its partners separate, and puts the
smaller partners with an agreement in force in one group. To change the
groups, copy the two files from
`system.file("extdata", package = "UAEopenCepa")`, edit the last two
columns, and pass the new paths.

## Usage

``` r
read_mapping(
  regions = system.file("extdata/regions_uae.csv", package = "UAEopenCepa"),
  sectors = system.file("extdata/sectors_uae.csv", package = "UAEopenCepa")
)
```

## Arguments

- regions, sectors:

  Paths of the CSV files. Region and sector codes can have up to 10
  letters and digits.

## Value

A list with two data frames, `regions` and `sectors`: GTAP's code, the
model's code and a label

## Examples

``` r
mapping <- read_mapping()
head(mapping$regions)
#>   gtap                 name    region                label
#> 1  are United Arab Emirates       uae United Arab Emirates
#> 2  ind                India     india                India
#> 3  isr               Israel    israel               Israel
#> 4  tur              Türkiye   turkiye              Türkiye
#> 5  idn            Indonesia indonesia            Indonesia
#> 6  aus            Australia australia            Australia
unique(mapping$sectors$label)
#>  [1] "Agriculture"                         
#>  [2] "Other mining"                        
#>  [3] "Oil and gas"                         
#>  [4] "Processed food"                      
#>  [5] "Textiles and clothing"               
#>  [6] "Other manufacturing"                 
#>  [7] "Petroleum products and chemicals"    
#>  [8] "Metals"                              
#>  [9] "Machinery, electronics and vehicles" 
#> [10] "Utilities and construction"          
#> [11] "Trade, hotels and recreation"        
#> [12] "Transport and logistics"             
#> [13] "Finance, communications and business"
#> [14] "Public services and housing"         
```
