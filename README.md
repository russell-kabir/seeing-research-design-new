# Seeing Research Design

An interactive companion for teaching educational research methods. It covers the nine research designs in Nygren (2026), a PRISMA 2020 flow diagram builder, Cohen's d and power, p-values, chi-square, probability distributions, the central limit theorem, correlation and R², a meta-analysis tab for pooling class cohorts, two corpus tools (Writing development and AUT scoring), and a Research clinic where students self-assess their thesis projects.

Everything is bilingual in plain English and Japanese. The **EN / EN+日 / 日本語** switch at the top right shows English, both, or Japanese; the choice is remembered in each browser.

**▶ Open the app:** https://russell-kabir.github.io/seeing-research-design-new/

The app runs entirely in your browser, so there's nothing to install. The first visit takes 10–30 seconds to load.

## Run it in R instead
```r
install.packages(c("shiny", "bslib"))
shiny::runGitHub("seeing-research-design-new", "russell-kabir", subdir = "app")
```

## Files
| | |
|---|---|
| `app/app.R` | The main app: UI, simulations, statistics, PRISMA diagram, bilingual helpers (`L()`, `P()`, `Lh()`, `Lc()`) |
| `app/textmetrics.R` | Text measures in base R: CSV reading (UTF-8 BOM / Shift-JIS), tokens, lexical diversity, articles, causal connectives, Krippendorff's α |
| `app/writing.R` | Writing development tab |
| `app/cite.R` | Version number, references, the shared *Cite & methods* page, and each tab's methods text |
| `app/syntax.R` | Clause-based syntactic complexity (L2SCA measures from a udpipe dependency parse), loaded only when that box is ticked |
| `app/vocabprofile.R`, `app/data/wordlists/` | Vocabulary profiling and its word lists (NGSL/TSL, CEFR-J, lemmas) |
| `app/aut.R`, `app/aut_codebook.R` | AUT scoring tab and the Wahbeh codebook (with Japanese labels and keyword hints) |
| `app/viz-writing.js` | Charts, AUT coding keys, and in-browser semantic distance (transformers.js) |
| `app/data/templates/` | CSV templates for students: one paragraph per row, one AUT idea per row |
| `app/corr.R` | Correlation & R² tab: Tyler Vigen's spurious correlations, the ENRO reading data, and R² as overlapping circles (Heiss, 2021) |
| `app/clinic.R` | Research clinic tab: project self-check, plan, and lab board |
| `app/data/enro_japan_subset.csv` | 129 Japanese L2 readers from the ENRO project (de-identified: no IDs, dates or free-text fields) |
| `app/meta.R`, `app/meta_engine.R` | Meta-analysis tab and its statistics in base R (checked against `metafor::rma()`) |
| `app/viz-meta.js` | D3 drawing for the meta-analysis tab: cohort small multiples, forest, true-effect distribution, moderators, funnel, leave-one-out, cumulative |
| `app/viz-corr.js` | D3 drawing for the two new tabs |
| `apps_script/clinic_board.gs` | Optional Google Sheet backend for the shared lab board |
| `app/viz.js` | D3 drawing and animation (R sends it data with `session$sendCustomMessage()`) |
| `app/style.css` | Styling |
| `app/d3.min.js` | D3 v7.9.0 |
| `.github/workflows/deploy.yml` | Rebuilds and republishes the website whenever `main` changes |

## Research clinic: connecting the shared lab board
Without setup the clinic runs in demo mode: each student can self-check, copy or download their plan, but posts stay in their own browser. To collect everyone's answers in one Google Sheet:

1. At script.google.com, create a project, paste `apps_script/clinic_board.gs`, and run `setup()`. This creates the Sheet.
2. **Deploy → New deployment → Web app**, Execute as *Me*, access *Anyone*. Copy the URL ending in `/exec`.
3. Paste it into `CLINIC_URL` at the top of `app/clinic.R` and push. The site rebuilds itself.

Run `clearPosts()` in the script editor before a new class. The board code (`kabirlab`) must match in both files.

## Using the full ENRO file
On the *Correlation & R²* tab, open **Use your own CSV** and load any CSV. Numeric columns become variables and text columns with 2–8 categories (for example L1 vs. L2, or country) become groups, so the full ENRO download can be used to compare Japanese and non-Japanese readers. The file never leaves the browser.

## Writing development tab
Load a CSV with **one paragraph per row** (`student_id, project, attempt, version, text`; save from Excel as *CSV UTF-8*). Tick the measures and download one row of results per paragraph:

* **Counts**: words, types, sentences.
* **Lexical diversity**: TTR, Guiraud's R, MATTR (50-word window), MTLD (McCarthy & Jarvis, 2010, or the TAALED convention), HD-D (42-word sample, 0–1 scale; ×42 for the sum some tools report). HD-D, MATTR and the TAALED MTLD match the Python `lexical_diversity` package.
* **Sentence complexity proxies**: mean length of sentence, subordinators and coordinators per sentence. These are surface counts, not parsed clauses, so use them to compare texts processed the same way (e.g. ICNALE/NICE written vs. edited).
* **Clause-based syntactic complexity** (off by default; tick it to use): the L2SCA counts and ratios of Lu (2010), computed from a Universal Dependencies parse with the `udpipe` R package and its English EWT model (~16 MB, downloaded from GitHub once per visit). The tab gives T-units, clauses, MLT, MLC, C/S, C/T, T/S, DC/C, DC/T, CT/T, CP/C, CP/T, CN/C, CN/T, VP/T, plus the number of sentence-opening signpost words ("First of all,", "In conclusion,") and MLT with those words removed. Signposts lengthen T-units without adding clauses, so compare the two MLTs when the teaching targets signposting. The rules follow the L2SCA Tregex definitions, so treat the values as close estimates of L2SCA rather than identical ones. On L2SCA's two sample texts the counts are within one or two units of the original. In the browser, `udpipe` is installed from the webR package repository when the box is ticked. If that fails, the tab says so and the other measures still work. In desktop R, run `install.packages("udpipe")` first.
* **Articles**: the, a/an, rate per 100 words, and spelling-based a/an flags to check by hand.
* **Causal connectives** after Halliday & Hasan (1976): every cell of the causal row, plus an optional "extended" set (thus, that's why…). Ambiguous words (so, then, for, otherwise) get rules and a review flag; the concordance CSV has a `keep` column for hand-checking.
* **"I think"** count and rate.
* **Vocabulary profile** (sub-tab 5): each word is reduced to its headword and checked against NGSL 1.01 + TOEIC Service List 1.1 (bands 1–500, 501–1000, 1001–2000, 2001–2801, supplementary, TSL) or the CEFR-J Wordlist 1.5 + Octanove C1/C2 (A1–C2). You get % of tokens per level, off-list words, a colour-coded paragraph, a mean CEFR-J level, and a word-by-word CSV. Any other list (e.g. a licensed JACET8000 or SVL12000) can be uploaded as a CSV with `headword, level`.

### Citing it
The *Cite & methods* sub-tab writes a Method paragraph in English and Japanese, with references, from the measures that are ticked. Every results download ends with `app_version` and `app_settings` columns. `SOURCES.md` lists the source of each measure and `CITATION.cff` gives the software citation. For a new release, change the version in `app/cite.R` and `CITATION.cff`, then tag it on GitHub.

## Meta-analysis tab
A two-stage, cohort-level ("internal" or "mini") meta-analysis for repeated classes, built around the FLCA × speaking self-efficacy (S-SE) cohorts of 8-week courses.

1. **Cohorts & effect sizes.** Load the consolidated student file (one row per student per wave, CSV UTF-8). Columns such as `Cohort`, `Role`, `StudentID`, `FLCA_overall15` and `SSE_mean` are recognised automatically, and cohort codes like `FA2020` become `cohort_term`, `cohort_year` and a chronological `cohort_time`. Each cohort gives one effect: the X–Y correlation in one wave (Fisher's z), or the standardized mean change between two waves (needs IDs). The tab:
   * ignores blank IDs and flags students in more than one cohort, with an option to keep each student's first cohort only;
   * removes duplicate records of the same student in one cohort and wave, and reports where they were;
   * computes Cronbach's α per cohort from item columns (prefixes such as `FLCA_item` and `SSE_`), flags items with negative item–rest correlations (reverse-keying checks), and can correct each r for unreliability as a sensitivity analysis.
   Nothing is uploaded; the file stays in the browser. Student data are not stored in this repository.
2. **Pooling & heterogeneity.** Common-effect or random-effects (REML or DerSimonian–Laird) models, optional Knapp–Hartung adjustment, a forest plot (click a cohort to leave it out), Q, I², H², τ with Q-profile CIs, the prediction interval, and the distribution of true effects. A "heterogeneity lab" multiplies every cohort's n to show I² rising while τ stays put (Borenstein et al., 2017).
3. **Moderators.** Subgroups or meta-regression (one or several moderators), QM/F tests, R², residual heterogeneity, a permutation test (Higgins & Thompson, 2004) and a confounding check across moderators.
4. **Robustness & bias.** Contour-enhanced funnel plot with Egger's test, leave-one-out, cumulative meta-analysis in time order, and a table comparing estimators.
5. **Tips, write-up & code.** Twelve checks for an internal meta-analysis, a bilingual Method/Results draft that follows the current settings, and a matching `metafor` script.

The estimators reproduce `metafor` (estimates, SEs, CIs, τ², I², H², Q, prediction intervals, Q-profile CIs, meta-regression, Egger's test, leave-one-out, SMCR/ZCOR effect sizes and permutation p-values) to within rounding.

## AUT scoring tab
Load a CSV with **one idea per row** (`student_id, item, response_order, condition, response`). Items such as 新聞, レンガ, 封筒, ハンガー map to the Wahbeh et al. codebook; other objects get a custom codebook typed on the Code tab. Code with the keyboard (1–9/0/q… category, i not possible, a/s/d elaboration, j/k/l originality, Enter next, n next uncoded), download the coded file, and reload it to continue. The Scores tab gives fluency, flexibility, elaboration and originality per participant × item × condition. The Two raters tab gives percent agreement, Krippendorff's α and a disagreement list for a third rater.

Semantic distance: either compute it in the browser (a multilingual sentence model, ~120 MB, downloaded once from Hugging Face; responses stay on the computer) or export a SemDis-ready CSV for https://cap.ist.psu.edu/semdis and load the results back. Japanese was not among the languages validated for multilingual SemDis (Patterson et al., 2023), so the tab reports how semantic distance correlates with your own originality codes and with response length.

The *Cite & methods* sub-tab writes a Method paragraph in English and Japanese, with references, for the scores that are ticked. It warns about uncoded responses and unconfirmed keyword categories.

## Credits
Design summaries are paraphrased, with page references, from Nygren, T. (2026). *Experimental methods and statistics for educational research: With examples from teaching and learning in history and social studies.* Uppsala University Publications (CC BY-NC-ND). The PRISMA 2020 flow diagram template is from Page, M. J., et al. (2021). *BMJ, 372*, n71 (CC BY 4.0). The visual style is inspired by explorable explanations such as Seeing Theory, R Psychologist and mfviz.com. Spurious correlations are from Tyler Vigen, [tylervigen.com](https://www.tylervigen.com/spurious-correlations) (CC BY 4.0). The R² circles follow Heiss, A. (2021), [Visualizing the explained variance of a regression with Euler diagrams](https://www.andrewheiss.com/blog/2021/08/21/r2-euler/). Reading data: Siegelman, N., et al. (2024). Rethinking first language–second language similarities and differences in English proficiency: Insights from the ENglish Reading Online (ENRO) project. *Language Learning, 74*(1), 249–294. https://doi.org/10.1111/lang.12586. AUT codebook: Wahbeh, H., Cannard, C., Yount, G., Delorme, A., & Radin, D. (2024). Creative self-belief responses versus manual and automated alternate use task scoring: A cross-sectional study. *Journal of Creativity, 34*(3), 100088 (Supplemental Data). Causal connectives: Halliday, M. A. K., & Hasan, R. (1976). *Cohesion in English*. Longman. Word lists: Browne, C., Culligan, B., & Phillips, J. (2013). *The New General Service List* (1.01) and Browne & Culligan, *The TOEIC Service List* (1.1), CC BY-SA 4.0, https://www.newgeneralservicelist.com; *The CEFR-J Wordlist Version 1.5*, compiled by Yukio Tono, Tokyo University of Foreign Studies (via Open Language Profiles); Octanove Vocabulary Profile C1/C2 1.0, CC BY-SA 4.0; English lemmatization list by Michal Boleslav Měchura, ODbL. The files in `app/data/wordlists/` keep those licences. Meta-analysis benchmarks: Plonsky & Oswald (2014); Teimouri, Goetze & Plonsky (2019); Botes, Dewaele & Greiff (2020); Zhou, Chiu, Dong & Zhou (2023). Other data, including the demo paragraphs, AUT responses and the 12 meta-analysis demo cohorts, are simulated or illustrative.
