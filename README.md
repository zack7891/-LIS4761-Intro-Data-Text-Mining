# LIS4761 Intro to Data Text Mining

**[Open in the browser](https://zack7891.github.io/demos/text-mining/)**

Course files: lab and homework reports, a Shiny app, and saved sentiment-analysis objects.

## What's here

- `Lab1.nb.html`, `Lab2.nb.html`, `Lab 3.nb.html`: lab reports (rendered R Markdown HTML).
- `HW1.nb.html`, `LinearHW.nb.html`, `HW-Sentiment.nb.html`, `HW-MapData.nb.html`, `SVM Homework.nb.html`: homework reports (rendered HTML).
- `app.R`: Shiny app comparing US state population measures (x axis, y axis and point size can be chosen).
- `app.html`: rendered copy of `app.R`.
- `Sentiment.RData`: saved objects from the sentiment analysis (`sentimentTweets`, `tidy_tweets`, `words_tdm`, `words_m`, `freq`, `word_d`, and others).

## How to run

Shiny app (R 4.3.3, with shiny, tidyverse, gdata and rsconnect installed):

```
Rscript -e 'shiny::runApp("app.R", port = 4123, launch.browser = FALSE)'
```

Verified: the app starts and serves its page (HTTP 200 on `/`). The plot needs `~/nst-est2011-01.xls` (US Census state estimates), which is not in the repo, so the server side cannot draw the plot until that file is present.

Sentiment objects: `load("Sentiment.RData")` loads the saved objects. Some of them were created with the `tm` and `sentimentr` packages, which must be installed to use them fully.

The HTML reports are static. Their R Markdown sources are not in the repo, so they were not re-run.
