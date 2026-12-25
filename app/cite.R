# =============================================================================
# Version, settings and citation text · バージョン・設定・引用文
# Used by the Writing tab: stamps every download with the version and settings, and writes
# a Method paragraph (English / Japanese) with references for the measures that are ticked.
#
# At each release: change APP_VERSION and APP_YEAR here, and version / date-released in CITATION.cff.
# data/BUILD holds the commit; the GitHub workflow writes it when the site is built.
# =============================================================================

APP_VERSION <- "1.0.0"
APP_YEAR <- "2026"
APP_REPO <- "https://github.com/russell-kabir/seeing-research-design-new"
APP_BUILD <- tryCatch(substr(trimws(readLines("data/BUILD", n = 1, warn = FALSE)), 1, 7), error = function(e) "", warning = function(w) "")
if (!length(APP_BUILD) || is.na(APP_BUILD)) APP_BUILD <- ""

app_stamp <- function() paste0(APP_VERSION, if (nzchar(APP_BUILD)) paste0("+", APP_BUILD) else "")

# References (APA 7). Keys are used in WR_SOURCES below; SOURCES.md is the readable copy.
WR_REFS <- c(
  app = sprintf("Kabir, R. S. (%s). Seeing Research Design (Version %s) [Computer software]. GitHub. %s", APP_YEAR, APP_VERSION, APP_REPO),
  templin = "Templin, M. C. (1957). Certain language skills in children: Their development and interrelationships. University of Minnesota Press.",
  guiraud = "Guiraud, P. (1954). Les caractères statistiques du vocabulaire. Presses Universitaires de France.",
  mattr = "Covington, M. A., & McFall, J. D. (2010). Cutting the Gordian knot: The moving-average type–token ratio (MATTR). Journal of Quantitative Linguistics, 17(2), 94–100. https://doi.org/10.1080/09296171003643098",
  mj2007 = "McCarthy, P. M., & Jarvis, S. (2007). vocd: A theoretical and empirical evaluation. Language Testing, 24(4), 459–488.",
  mj2010 = "McCarthy, P. M., & Jarvis, S. (2010). MTLD, vocd-D, and HD-D: A validation study of sophisticated approaches to lexical diversity assessment. Behavior Research Methods, 42(2), 381–392. https://doi.org/10.3758/BRM.42.2.381",
  taaled = "Kyle, K., Crossley, S. A., & Jarvis, S. (2021). Assessing the validity of lexical diversity indices using direct judgements. Language Assessment Quarterly, 18(2), 154–170. https://doi.org/10.1080/15434303.2020.1844205",
  wolfe = "Wolfe-Quintero, K., Inagaki, S., & Kim, H.-Y. (1998). Second language development in writing: Measures of fluency, accuracy, & complexity. University of Hawai‘i, Second Language Teaching & Curriculum Center.",
  hunt = "Hunt, K. W. (1965). Grammatical structures written at three grade levels (NCTE Research Report No. 3). National Council of Teachers of English.",
  lu = "Lu, X. (2010). Automatic analysis of syntactic complexity in second language writing. International Journal of Corpus Linguistics, 15(4), 474–496. https://doi.org/10.1075/ijcl.15.4.02lu",
  straka = "Straka, M., & Straková, J. (2017). Tokenizing, POS tagging, lemmatizing and parsing UD 2.0 with UDPipe. In Proceedings of the CoNLL 2017 Shared Task: Multilingual Parsing from Raw Text to Universal Dependencies (pp. 88–99). Association for Computational Linguistics. https://doi.org/10.18653/v1/K17-3009",
  wijffels = "Wijffels, J. (2026). udpipe: Tokenization, parts of speech tagging, lemmatization and dependency parsing with the 'UDPipe' 'NLP' toolkit [R package]. https://doi.org/10.32614/CRAN.package.udpipe",
  silveira = "Silveira, N., Dozat, T., de Marneffe, M.-C., Bowman, S. R., Connor, M., Bauer, J., & Manning, C. D. (2014). A gold standard dependency corpus for English. In Proceedings of the Ninth International Conference on Language Resources and Evaluation (LREC'14) (pp. 2897–2904). European Language Resources Association. https://aclanthology.org/L14-1067/",
  hh = "Halliday, M. A. K., & Hasan, R. (1976). Cohesion in English. Longman.",
  ngsl = "Browne, C., Culligan, B., & Phillips, J. (2013). The New General Service List (Version 1.01) [Word list]. https://www.newgeneralservicelist.com",
  tsl = "Browne, C., & Culligan, B. (2016). The TOEIC Service List (Version 1.1) [Word list]. https://www.newgeneralservicelist.com/toeic-service-list",
  cefrj = "Tono, Y. (n.d.). The CEFR-J Wordlist (Version 1.5) [Word list]. Tokyo University of Foreign Studies. http://www.cefr-j.org/download.html",
  octanove = "Octanove Labs. (n.d.). Octanove Vocabulary Profile C1/C2 (Version 1.0) [Word list]. https://github.com/openlanguageprofiles/olp-en-cefrj",
  lemmas = "Měchura, M. (n.d.). Lemmatization lists [Data set]. GitHub. https://github.com/michmech/lemmatization-lists"
)

# Which references each tick box needs. Boxes that are this app's own counts have none.
WR_SOURCES <- list(
  counts = character(0),
  ld = c("templin", "guiraud", "mattr", "mj2007", "mj2010"),
  complex = "wolfe",
  syntax = c("hunt", "lu", "straka", "wijffels", "silveira"),
  articles = character(0),
  causal = "hh",
  ithink = character(0),
  vocab = c("ngsl", "tsl", "cefrj", "octanove", "lemmas")
)
wr_refs_for <- function(fams, taaled = FALSE) {
  k <- c("app", unlist(WR_SOURCES[intersect(names(WR_SOURCES), fams)]), if (taaled && "ld" %in% fams) "taaled")
  unname(sort(WR_REFS[unique(k)]))
}

# One short line that travels with every download, e.g.
# "mtld=mj2010(TTR<=.72); extended_connectives=on; hdd_sample=42; ..."
wr_settings <- function(fams, taaled, ext, udpipe_version = "") {
  paste(c(
    if ("ld" %in% fams) c(if (taaled) "mtld=taaled(TTR<.72,min10words)" else "mtld=mj2010(TTR<=.72)", "hdd_sample=42", "mattr_window=50"),
    if ("causal" %in% fams) paste0("extended_connectives=", if (ext) "on" else "off"),
    if ("vocab" %in% fams) "wordlists=NGSL1.01+TSL1.1,CEFR-J1.5+OctanoveC1C2_1.0",
    if ("syntax" %in% fams) paste0("parser=udpipe", udpipe_version, "/english-ewt-ud-2.5-191206")), collapse = "; ")
}
add_stamp <- function(df, settings) {
  if (is.null(df) || !nrow(df)) return(df)
  df$app_version <- app_stamp(); df$app_settings <- settings
  df
}

# Method paragraph. n = paragraphs; n42 / n50 = paragraphs too short for HD-D / MATTR.
wr_methods <- function(fams, taaled, ext, n, n42, n50, udpipe_version = "", custom_list = FALSE, lang = "en") {
  has <- function(f) f %in% fams
  build <- if (nzchar(APP_BUILD)) sprintf(if (lang == "en") ", build %s" else "、ビルド %s", APP_BUILD) else ""
  if (lang == "en") {
    out <- sprintf("The %d paragraphs were analyzed with the Writing tab of Seeing Research Design (Version %s%s; Kabir, %s).", n, APP_VERSION, build, APP_YEAR)
    if (has("counts")) out <- c(out, "Words, word types, and sentences were counted automatically.")
    if (has("ld")) {
      out <- c(out, sprintf("Lexical diversity was measured with the type–token ratio (Templin, 1957), Guiraud's index (Guiraud, 1954), MATTR (50-word window; Covington & McFall, 2010), HD-D (42-word samples, 0–1 scale; McCarthy & Jarvis, 2007, 2010), and MTLD (McCarthy & Jarvis, 2010), %s.",
        if (taaled) "with factors ending below a TTR of .72 after at least 10 words, the convention used in TAALED (Kyle et al., 2021)" else "with factors ending at a TTR of .72 or below"))
      if (n42 + n50 > 0) out <- c(out, sprintf("Paragraphs shorter than the minimum length had no score for that measure (HD-D: %d; MATTR: %d).", n42, n50))
    }
    if (has("complex")) out <- c(out, "Sentence complexity was estimated with mean length of sentence (Wolfe-Quintero et al., 1998) and with the number of subordinating and coordinating words per sentence, which are surface counts rather than parsed clauses.")
    if (has("syntax")) out <- c(out, sprintf("Clause-based syntactic complexity was estimated with the measures of Lu (2010), including measures based on the T-unit (Hunt, 1965). Unlike the original L2SCA, clauses were identified from a Universal Dependencies parse made with the udpipe R package (%sStraka & Straková, 2017; Wijffels, 2026) and its English EWT 2.5 model (Silveira et al., 2014), so the values are estimates of L2SCA scores.",
      if (nzchar(udpipe_version)) paste0("Version ", udpipe_version, "; ") else ""))
    if (has("articles")) out <- c(out, "Articles (the, a, an) were counted automatically, and possible a/an errors were flagged from spelling and [checked by hand].")
    if (has("causal")) out <- c(out, sprintf("Causal connectives were identified with a word list based on Halliday and Hasan (1976)%s, and [ambiguous / all] hits were [checked by hand].", if (ext) ", with additional expressions (e.g., thus, that's why) counted separately" else ""))
    if (has("ithink")) out <- c(out, "Uses of \"I think\" were counted automatically.")
    if (has("vocab")) out <- c(out, sprintf("Vocabulary was profiled against the New General Service List 1.01 (Browne et al., 2013) with the TOEIC Service List 1.1 (Browne & Culligan, 2016), and against the CEFR-J Wordlist 1.5 (Tono, n.d.) with the Octanove C1/C2 list (Octanove Labs, n.d.), after words were reduced to headwords with a lemmatization list (Měchura, n.d.).%s",
      if (custom_list) " [Describe your own uploaded word list here.]" else ""))
    out <- c(out, "As a check, [n]% of the paragraphs were rescored with [tool, version]; the largest difference was [x].")
    paste(out, collapse = " ")
  } else {
    out <- sprintf("%d 段落を、Seeing Research Design（Version %s%s；Kabir, %s）の Writing タブで分析した。", n, APP_VERSION, build, APP_YEAR)
    if (has("counts")) out <- c(out, "語数、異なり語数、文数は自動で数えた。")
    if (has("ld")) {
      out <- c(out, sprintf("語彙の多様性の指標には、TTR（Templin, 1957）、Guiraud 指数（Guiraud, 1954）、MATTR（50語の窓；Covington & McFall, 2010）、HD-D（42語の標本、0〜1の尺度；McCarthy & Jarvis, 2007, 2010）、MTLD（McCarthy & Jarvis, 2010）を用いた。MTLD では、%s。",
        if (taaled) "TAALED の方式（Kyle et al., 2021）に従い、10語以上で TTR が .72 を下回った時点で区切った" else "TTR が .72 以下になった時点で区切った"))
      if (n42 + n50 > 0) out <- c(out, sprintf("必要な語数に満たない段落は、その指標を欠損とした（HD-D：%d 段落、MATTR：%d 段落）。", n42, n50))
    }
    if (has("complex")) out <- c(out, "文の複雑さは、平均文長（Wolfe-Quintero et al., 1998）と、1文あたりの従属・等位の標識の数で推定した。後者は構文解析によらない表層的な数である。")
    if (has("syntax")) out <- c(out, sprintf("節にもとづく統語的複雑さは、T ユニット（Hunt, 1965）にもとづくものを含む Lu（2010）の指標で推定した。ただし、元の L2SCA とは異なり、R パッケージ udpipe（%sStraka & Straková, 2017; Wijffels, 2026）と英語 EWT 2.5 モデル（Silveira et al., 2014）による Universal Dependencies の解析から節を特定したため、値は L2SCA の推定値である。",
      if (nzchar(udpipe_version)) paste0("Version ", udpipe_version, "；") else ""))
    if (has("articles")) out <- c(out, "冠詞（the, a, an）は自動で数え、a/an の誤りの候補は綴りから抽出し、［手作業で確認した］。")
    if (has("causal")) out <- c(out, sprintf("因果の接続表現は、Halliday and Hasan（1976）にもとづく語のリストで特定し%s、［あいまいなもの／すべて］を［手作業で確認した］。", if (ext) "（thus、that's why などの追加の表現は別に集計）" else ""))
    if (has("ithink")) out <- c(out, "“I think” の使用回数は自動で数えた。")
    if (has("vocab")) out <- c(out, sprintf("語彙は、レマ化リスト（Měchura, n.d.）で見出し語に戻したうえで、New General Service List 1.01（Browne et al., 2013）と TOEIC Service List 1.1（Browne & Culligan, 2016）、および CEFR-J Wordlist 1.5（Tono, n.d.）と Octanove C1/C2（Octanove Labs, n.d.）に照合した。%s",
      if (custom_list) "［自分で読み込んだ語彙リストの説明をここに書く。］" else ""))
    out <- c(out, "確認のため、段落の［n］％を［ツール名、バージョン］で再計算したところ、差は最大で［x］であった。")
    paste(out, collapse = "")
  }
}
