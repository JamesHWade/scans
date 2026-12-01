# Built-in takeaway prompt presets for scans chat

`scans_chat_prompts()` returns a named character vector of curated
prompts for getting executive takeaways, failure breakdowns, resource
analyses, and concrete next-step priorities from a trajectory cohort.
Pass a custom named character vector to `scans_chat(prompts = )` to
tailor the quick-prompt bar, or `NULL` to omit it.

## Usage

``` r
scans_chat_prompts()
```

## Value

A named character vector mapping short button labels to full prompt
strings.

## See also

[`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md),
[`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md)

## Examples

``` r
names(scans_chat_prompts())
#> [1] "Top takeaways"    "Failure patterns" "Latency & tokens" "Next fixes"      
```
