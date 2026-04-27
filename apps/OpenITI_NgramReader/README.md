# ADHFAIS NgramReader

The latest version (2023-07-11), which uses OpenITI pre-release CLEAN version with 8,525 unique texts (although some texts are excluded, since they are beyond 1980, which is a cut-off date).

- ngram data is ready, but somehow, the number of thrigrams is significantly lower this time around; this might be explaned by the clea version of the corpus;

- the app now may work in two different modes: LOCal and GIThub; in the first case it loads data from the local source; in the secodn --- from github. The first one is faster;

- the data files from `/data_BC/` still requires updating; it does work with the old data, but the old data misses metadata on the latest portion of texts; the genre classification is also outdated; there may be other issues as well;