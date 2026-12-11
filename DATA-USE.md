# Data use

This is the one statement of how SportsDataverse data may be used. It applies to every public, active
SportsDataverse data repository (the `-data` and `-raw` repositories) and to their GitHub release assets.
Archived repositories keep the license files they had when they were archived.

1. **The compilation is CC BY 4.0.** SportsDataverse licenses its own work in the data under the
   [Creative Commons Attribution 4.0 International license](https://creativecommons.org/licenses/by/4.0/):
   how the data was collected, parsed, cleaned, joined and modeled, and the files as assembled. Credit it
   as "Data: SportsDataverse (sportsdataverse.org), CC BY 4.0", with a link to the repository or release.
2. **Upstream provider terms apply separately.** Most of the data starts with ESPN, the NBA, WNBA, NHL,
   PWHL, NCAA, MLB, NFL or another provider. SportsDataverse can't grant rights those providers hold, and
   the CC BY 4.0 grant doesn't override their terms. League and team names and logos, and betting lines or
   odds that appear in the data, aren't covered by it.
3. **Private research is free.** Downloading, storing, analyzing and modeling the data for private,
   personal or academic research needs no fee and no permission from SportsDataverse. You don't need to
   ask first. Publishing noncommercial work built on it (papers, teaching material, free sites) is fine on
   our side with the credit line above; the providers' terms still apply to the underlying data.
4. **Commercial use is your call.** SportsDataverse can't clear commercial use of upstream data for you.
   If you plan a paid product, public display or trading, read the relevant providers' terms and decide
   for yourself, with your own legal advice if it matters.

## Practical notes

- Get the data from the GitHub release assets or through the packages' loaders (sportsdataverse-py,
  hoopR, wehoop, cfbfastR, fastRhockey, baseballr and the rest), not by scraping websites. Cache what you
  download instead of fetching the same asset over and over.
- Release assets are replaced when a season is rebuilt. For reproducible work, record each asset's
  update time and digest when you download it.
- Share what you derive (metrics, ratings, figures, models) with the credit line above. Link to the
  releases rather than re-hosting bulk copies of the files.
- The code in the package repositories is under each package's own license (mostly MIT). This note is
  about the data.
- This isn't legal advice. Questions go in an issue on
  [sportsdataverse-data](https://github.com/sportsdataverse/sportsdataverse-data/issues).
