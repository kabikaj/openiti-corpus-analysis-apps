---
title: "Work Classifier, v.2022.06"
author: "Maxim Romanov, Universität Hamburg"
output:
  html_document: default
  pdf_document: 
    latex_engine: xelatex
---

## Work Classifier

This is an experiment on the classification of works from the Arabic Written Tradition as it is represented by the OpenITI Corpus. Each work is measured against a group of texts—termed “paragons” here—that have been selected to represent a particular type of texts (“genre”?). With this approach we can avoid “hard” classification where any given work has to be squeezed into a particular category at the expense of being excluded from others. The value of the approach in an ability to model “genre” freely and test multiple “paragons”. What the results already show is that none of the texts belongs squarely in one category or another, but rather displays signals of different strength in multiple categories.

**“Select a book”**. You can search for a text in the “Select a book” menue. You can delete the title and start typing the name of an author or the title of the book—it should show up, if it is in OpenITI. You can also use the “List of Works” table below to check if what you arte interested in is in the data. Unfortunately, at the moment you cannot select a book from the table. The title of the book must be entered in the “Select a book” menue.

**“Paragons”**. You can find which texts were included into “paragons” in the table below. You may not agree with what texts were selected for “paragons”. Feel free to suggest your categories/genres and texts that represent those categories.

**Graphs.** For each selected text the graph shows the strength of the “signal” for specific groups of texts. In some cases you may find that a selected text has very weak signal for every category, which simply means that the relevant category has not been modeled. This approach can accommodate any number of experimental groupings.

**Additional options via Legend.** In the top right corner you can click on items in the legend to show them on the graph:

- `Ng11`, `Ng12`, `Ng3` refer to the use of ngrams in modeling: `Ng11` — unigrams only; `Ng12` — unigrams and bigrams; `Ng22` — bigrams only.
- `Complete`/`Sample`. `Complete` refers to the use of complete texts in *paragons*; `Sample` refers to the use of samples. *Sampling*: 1) if texts are smaller than 300,000 tokens, they are used in full; 3) if texts are larger than 300,000 tokens, three slices of 100,000 tokens are taken from the beginning, the middle and the end of the text.
- `*` (asterisk) means that the values have been rescaled between 0 and 1. The signal values are lower for `Ng12` and `Ng22`, but the distribution of the signal between categories is much crispier: what we would expect to be secondary categories for a given text are less pronounced with `Ng12` paragons, if compared to `Ng11` paragons.

## Updates

- 2022-07-06:
  - `Ng12` and `Ng22` are now rescaled;
  - `Ng11 (Complete)` and `Ng12 (Complete)` are now both shown by default; other curves can be toggled on/off in the legend.
  - The signal is now shown in two tabs: broader categories and narrower categories.