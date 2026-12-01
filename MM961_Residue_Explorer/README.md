# Residue Explorer

Shiny app for the MM961 project. It lets the ThinTin Toy Traders analysts upload their residue results, see which readings need investigating, and get the numbers and plots they need for their reports.

## Running it

Required packages:

```r
install.packages(c("shiny", "ggplot2", "nortest", "htmltools"))
```

Open `app.R` in RStudio and click Run App. Keep the `www` folder with the R files or the styling won't load. The client's CSV files aren't in the repo, so upload one when the app opens.

To run it straight from GitHub:

```r
shiny::runGitHub(repo = "REPOSITORY-NAME",
                 username = "GITHUB-USERNAME",
                 ref = "FULL-COMMIT-HASH")
```

## Files

- `app.R`: the UI and server
- `analysis.R`: functions for reading the CSV, preparing the data, flagging and the review decisions
- `functions.R`: the statistician's two functions, unchanged
- `www/style.css`: colours, fonts and layout
- `tests/check_analysis.R`: tests for `analysis.R`

## Using the app

Upload a CSV with the date in the first column and one column per product, then pick a product and a date range. The default rules are the client's: any reading above 140, or 3 or more readings in a row above 70 (both in µg per part). They can be changed in the sidebar.

On the time plot, red triangles need investigating, green circles are fine and teal crosses are excluded readings. Clicking a point, or choosing it from the dropdown, shows its date and row number in the file. Flagged readings can be excluded or kept, and this can be undone. The counts, density plot and Anderson-Darling p-value update straight away. Both plots can be downloaded as PNGs.

## Design decisions

Blank cells mean the product wasn't made that day, so they are dropped before flagging. They are not zeros. The whole file is flagged first and then filtered to the dates, so a run that starts before the reporting period still gets picked up. Excluding a reading doesn't change the flags.

Each reading gets its row number before anything is filtered or sorted, so it always matches the original file. "Data row" doesn't count the header and "CSV row" does. If a file has a blank line in the middle, the CSV row will be off by one after it, because `read.csv()` skips blank lines. The client files don't have this problem.

Exclusions are remembered when the product, dates or rules change, and cleared when a new file is uploaded. Excluded points stay on the time plot so they can still be seen, but they're left out of the counts, density plot and test.

If anything in the file is wrong (a bad date, text in a results column, a negative number), the whole file is rejected with a message saying what's wrong. The app doesn't try to guess.

The Anderson-Darling test needs at least 8 positive readings, and they can't all be the same, so this is checked before `ad_pvalue()` is called. The density plot needs at least 2. A small p-value just means the positive readings probably aren't normal. It doesn't say anything about whether the product is safe.

Nothing is saved after the app is closed. The client didn't ask for that.

## Colours and accessibility

Text can only be white or teal, and teal didn't have enough contrast on the original Blush, Cream or Sunshine (AA needs 4.5:1). Those three backgrounds were lightened, and the original colours are kept as borders. Ratios from the WebAIM checker:

| Text | Background | Before | New background | After |
|---|---|---:|---|---:|
| White | Teal `#2F7F7B` | 4.72 | same | 4.72 |
| Teal | Blush `#E8A0B4` | 2.27 | `#FFF9FB` | 4.54 |
| Teal | Cream `#FFF8EE` | 4.48 | `#FFFAF2` | 4.54 |
| Teal | Sunshine `#F2B705` | 2.60 | `#FFFAE2` | 4.50 |

Red and green stay in the plot because the analysts are used to them. One analyst is red-green colour blind, so each status also has its own shape and there's a legend. The dropdown lets readings be selected without a mouse. The app also has alt text on the plots, a skip link and visible focus outlines. Nunito is used if it's installed, otherwise Arial.

The app was checked with Lighthouse, tota11y (`shinya11y`), keyboard only and a colour-blindness simulator. Lighthouse flagged the icons on the download buttons, so they were removed. tota11y found the file name box had no label, so one was added.

## Testing

Tested with both client files, all products, different dates and rules, excluding and restoring, the downloads, and some broken files to check the error messages.

Expected results for the full date range with default rules and nothing excluded:

| Site | Product | Included | Zero | Positive | Flagged | AD p-value |
|---|---|---:|---:|---:|---:|---:|
| A | TT101 | 119 | 21 | 98 | 9 | 1.23e-11 |
| A | TT204 | 76 | 22 | 54 | 1 | 6.78e-12 |
| A | TT317 | 51 | 5 | 46 | 0 | 0.00155 |
| B | TT402 | 39 | 6 | 33 | 5 | 1.12e-5 |
| B | TT415 | 22 | 4 | 18 | 1 | 2.04e-7 |
| B | TT433 | 18 | 2 | 16 | 0 | 0.685 |
| B | TT458 | 14 | 4 | 10 | 3 | 0.250 |

For example, the 152 reading for TT101 on 1 June 2026 is data row 106 (CSV row 107). Excluding it leaves 118 readings: 21 zeros and 97 positive.

To run the tests from the repo folder:

```sh
Rscript tests/check_analysis.R
```

Add the folder with the client files at the end to check the numbers above too:

```sh
Rscript tests/check_analysis.R "C:/path/to/client-csv-files"
```

## AI use

This project is level 4 for AI use. ChatGPT and Claude were used to help write the first version of the app, the tests and this README, and for debugging and accessibility fixes. Everything was tested and checked by the author.
