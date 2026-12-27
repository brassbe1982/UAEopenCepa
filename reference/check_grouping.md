# Check a user's own regions and sectors

The country under study stays a region of its own. Goods and services
stay apart, because lower trade costs are entered separately for each.

## Usage

``` r
check_grouping(mapping, country = "uae", gtap = "are")
```

## Arguments

- mapping:

  Result of read_mapping()

- country:

  Region code of the country under study in the mapping

- gtap:

  GTAP's code of that country

## Value

The mapping, or an error that says what to change

## Examples

``` r
mapping <- check_grouping(read_mapping())
# All services in one sector
services <- mapping$sectors$gtap %in% c("trd", "otp", "wtp", "atp", "whs", "cmn", "ofi", "ins",
                                            "rsa", "obs")
mapping$sectors$sector[services] <- "business"
mapping$sectors$label[services] <- "Business services"
mapping <- try(check_grouping(mapping))
```
