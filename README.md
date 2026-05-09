# BBC News and Plymouth Air Quality Analysis

## Project Aims
This coursework analyses BBC News articles alongside DEFRA UK-AIR measurements for Plymouth. The BBC side focuses on article cleaning, topic and region classification, publishing patterns, Zipf's law, and sentiment analysis. The air-quality side combines Plymouth Centre and Tavistock Road monitoring data to study pollutant summaries, time-of-day patterns, daily NO2 behaviour, and sliding-window correlations between pollutants.

## Datasets
- BBC News CSV: `bbc_news_20220307_20240703.csv`
- DEFRA air-quality CSVs for Plymouth, 2020-2025: packaged in `data_polution.zip`
- The DEFRA archive contains hourly CSVs for the `PLYM` and `PLYR` monitoring sites for each year from 2020 to 2025.

## Methods
- `tidyverse` data wrangling and plotting
- Date-time processing with `lubridate`
- Text processing and sentiment analysis with `tidytext` and the NRC lexicon
- Zipf's law analysis using word frequency ranking and log-log regression
- Sliding-window pollutant correlation analysis with `zoo`

## Requirements
Install these R packages before running the script:
- `tidyverse`
- `lubridate`
- `tidytext`
- `zoo`

## How to Run
1. Open this folder in R or RStudio.
2. Make sure `analysis.R`, `bbc_news_20220307_20240703.csv`, and `data_polution.zip` are in the same directory.
3. Run:

```r
source("analysis.R")
```

or from the terminal:

```bash
Rscript analysis.R
```

The script unzips `data_polution.zip` into a local `data_polution/` folder if needed, then builds the cleaned BBC and DEFRA analysis objects in `analysis_results`.
