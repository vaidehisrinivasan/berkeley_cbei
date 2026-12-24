# Consumption-Based Emissions in Berkeley, California

**[View the site](https://vaidehisrinivasan.github.io/berkeley_cbei/)** | **[Read the technical note](technical_note/Technical_Note.pdf)**

![Cover of the site, showing a map of Berkeley filled with five spending categories](preview.png)

A scroll-driven site that estimates household carbon footprints across nine Berkeley ZIP codes. A consumption-based emissions inventory attributes emissions to the goods and services consumed within a community.

## Findings

- An average Berkeley resident's footprint is about 10,200 kg CO₂e per year.
- Modeled per capita emissions vary by a factor of three, from about 5,700 kg in 94704 to about 16,700 kg in 94708.
- Transportation (33.1%) and housing (22.3%) are the largest categories.

## Method

For each ZIP code:

1. Median household income (ACS 2022) places it in a national income bracket.
2. Average spending for that bracket (BLS Consumer Expenditure Survey 2022, Table 1203) is multiplied by an emissions intensity per dollar in five categories.
3. The result is scaled by the number of households and divided by population.

Income sets the spending bracket, so the link between income and emissions is an assumption of the model. ZIP 94720 (UC Berkeley campus) is excluded because of limited household data. The [technical note](technical_note/Technical_Note.pdf) covers sources and limitations.

## Files

| Path | Contents |
|---|---|
| `index.html`, `styles.css`, `script.js` | The site, in plain HTML, CSS, and JavaScript with no libraries |
| `data.js` | Numbers and ZIP code shapes used by the site, written by `build_data.R` |
| `data/` | Source data and the R scripts that run the model |
| `technical_note/` | Technical note, its source, and its figures |
| `fonts/` | Fonts and their license |

## Run it

Open `index.html` in a browser. To rebuild the numbers and figures:

```sh
Rscript data/build_data.R
Rscript technical_note/figures.R
```

R packages: `readxl`, `dplyr`, `tidyr`, `jsonlite`, `ggplot2`. `data/get_acs.R` also needs `tidycensus` and a Census API key.

## Author

[Vaidehi Srinivasan](https://www.linkedin.com/in/vaidehi-srinivasan/)
