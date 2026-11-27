# Response to the reviewers (second round)

## Reviewer 1

### Major comment 1

> *The main text should more consistently distinguish the published (draw-based) uncertainty intervals of the original age-standardised rates (used for the pairwise-overlap calculations) from the derived intervals, which should be presented only as order-of-magnitude indicators. If posterior draws remain obtainable from IHME, recomputing the key ratios and percent changes on the draws would remove this limitation.*

- **Definitions.** Section 3.3.1 now defines two terms and uses them consistently. *Published UIs* are the GBD intervals of the original rates (computed by IHME from posterior draws); they accompany every rate in the tables and figures and are the only intervals used in the pairwise-overlap calculation. *Derived (approximate) UIs* are the intervals we constructed for percent changes and male:female ratios; they are order-of-magnitude indicators of uncertainty only and are not used for tests, rankings, or to claim a difference between years, sexes or jurisdictions.
- **Abstract.** The Methods now state that the derived intervals are order-of-magnitude indicators only. In the Results, rates are given with published UIs, percent changes with “approximate 95% UI derived from the published bounds”, and the pairwise-overlap statement (which uses published UIs) is a separate sentence.
- **Tables 1 and 2.** Captions and a footer in Table 1 now state that rates are shown with published UIs, that percent-change intervals are derived approximations, and that the red/green colouring (derived interval entirely above or below zero) is descriptive and not a significance test.
- **Limitations (Section 5.6).** The statement on derived UIs now contrasts them explicitly with the published, draw-based UIs of the original rates.

Regarding posterior draws: the public GHDx download used for this study provides point estimates with lower and upper UI bounds only. Obtaining draws would require a separate data request to IHME, which we have not made. We agree that computing the percent changes and ratios on the draws is the preferred approach, and say so in Sections 3.3.2 and 5.6. Because the derived intervals are now labelled and used strictly as order-of-magnitude indicators, and no inferential claim in the paper rests on them, we believe the limitation is appropriately handled in this revision. The helper functions that compute the derived quantities are isolated in the code and can be replaced by draw-based calculations if draws become available.

### Major comment 2

> *Absolute case and death counts were not extracted. Stable or modestly changing age-standardised rates can coexist with a rising absolute burden. Either extract the “Number” metric… or expand the existing limitation to quantify the expected direction and approximate magnitude of change in absolute numbers given the documented demographic shift.*

The study was designed around age-standardized and age-specific rates, which are the appropriate measure for comparing risk across states and over time, and adding counts would require extending the extraction and re-validating the full pipeline and all outputs, which we consider outside the scope of this study. We have instead made the limitation explicit and quantitative.

### Major comment 3

> *Table 1 and Figure 1 still present the three comparators side-by-side without a sufficiently prominent visual or textual distinction. A short footnote in Table 1 and a clarifying sentence in the Figure 1 legend would help.*

In Table 1 the high-income and high-SDI aggregates are now marked with a dagger (†), and a footer states that these aggregates include the U.S., that contrasts with them are attenuated by construction and are not independent comparisons, and that the European Union is the only comparator that does not include the U.S. The same text is in the table caption. The Figure 1 caption now states that only the European Union is independent of the U.S. and that the high-income and high-SDI aggregates (†) include the U.S.

### Minor comment 1

> *Table 1 and Table 2 appear fragmented across pages with incomplete headers on continuation pages.*

We changed the table layouts so that each page of a split table is fully labelled. Table 1 no longer uses vertically merged cells (the measure name is repeated on every row), and Table 2 now has a single-row header in place of a two-row spanning header, so that the complete header can repeat on every page. Both tables are also saved as stand-alone, editable Word files (`output/tables/table1.docx` and `table2.docx`), which we will supply to production so the tables can be typeset cleanly.

### Minor comment 2

> *Two figure files (fig2.svg, fig3.svg) produced conversion errors. Confirm that high-resolution, journal-ready versions of all figures are available.*

Figures 2 and 3 are the combined population-pyramid and age-by-period panels, which are large SVG files with many elements and are the likely cause of the conversion errors. For all five main-text figures, the code now also produces journal-ready copies as vector PDF and as PNG, converted from the SVG files, in `output/figures/journal/` (Methods, Section 3.4). We will upload these with the revision, and can supply other formats (e.g., TIFF or EPS) if the journal requires them.

### Minor comment 3

> *The Abstract Results sentence is dense. Consider leading with the 2021 US rates and the primary 1990–2021 percent changes, then placing the pairwise-overlap statement at the end of the paragraph.*

Done.

### Minor comment 4

> *The sentence in Section 4.1 enumerating the number of years in which the US point estimate exceeded each comparator could be moved to Supporting Information.*

The two long sentences were removed from Section 4.1 and replaced by a single pointer. The counts for all six measures and all three comparators are now in a new Supporting Info 11 (a CSV file and a table), and the Discussion (Section 5.2) refers to it.

### Minor comment 5

> *One co-author still lacks an ORCID in the author block.*

Thank you. One co-author (Mohammadreza Soltani) does not have an ORCID iD and none is available.

### Minor comment 6

> *Supporting Information, the GitHub repository (commit 16f52d8) and the Zenodo archive are exemplary. A brief README note that states the exact command or Quarto render needed to regenerate Table 1 and Table 2 from the archived RDS files would further improve accessibility.*

We have added a section to the repository README (“Regenerating Table 1 and Table 2”). From the repository root, `quarto render index.qmd --to docx` reads the RDS files in `data/` and regenerates both tables; the tables are also saved as `output/tables/table1.docx` and `output/tables/table2.docx`. Figures that already exist are not rebuilt. The README also lists the R packages needed, including `rsvg` for the journal-ready figure copies. Upon acceptance we will tag a release for the accepted version, archive it on Zenodo, and cite the final version and DOI in the published manuscript.
