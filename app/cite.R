# =============================================================================
# Version, settings and citation text · バージョン・設定・引用文
# Shared by every tab that has a "Cite & methods" page:
#   app_stamp(), add_stamp()    version and settings columns for downloads
#   WR_REFS                     every reference, in one place
#   cite_panel_ui(id, ...)      the page: notes on the left, text boxes on the right
#   cite_panel_text(id, ...)    the text boxes: Method (EN), Method (JA), references
# Below them, one section per tab writes that tab's Method text (wr_* Writing, aut_* AUT).
# To add a tab: put its references in WR_REFS, write its methods function, and call the two panel functions.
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
  guilford = "Guilford, J. P., Christensen, P. R., Merrifield, P. R., & Wilson, R. C. (1978). Alternate Uses: Manual. Sheridan Supply Company.",
  wahbeh = "Wahbeh, H., Cannard, C., Yount, G., Delorme, A., & Radin, D. (2024). Creative self-belief responses versus manual and automated alternate use task scoring: A cross-sectional study. Journal of Creativity, 34(3), 100088.",
  hayes = "Hayes, A. F., & Krippendorff, K. (2007). Answering the call for a standard reliability measure for coding data. Communication Methods and Measures, 1(1), 77–89. https://doi.org/10.1080/19312450709336664",
  reimers = "Reimers, N., & Gurevych, I. (2020). Making monolingual sentence embeddings multilingual using knowledge distillation. In Proceedings of the 2020 Conference on Empirical Methods in Natural Language Processing (EMNLP) (pp. 4512–4525). Association for Computational Linguistics. https://doi.org/10.18653/v1/2020.emnlp-main.365",
  beaty = "Beaty, R. E., & Johnson, D. R. (2021). Automating creativity assessment with SemDis: An open platform for computing semantic distance. Behavior Research Methods, 53(2), 757–780. https://doi.org/10.3758/s13428-020-01453-w",
  patterson = "Patterson, J. D., Merseal, H. M., Johnson, D. R., Agnoli, S., Baas, M., Baker, B. S., Barbot, B., Benedek, M., Borhani, K., Chen, Q., Christensen, J. F., Corazza, G. E., Forthmann, B., Karwowski, M., Kazemian, N., Kreisberg-Nitzav, A., Kenett, Y. N., Link, A., Lubart, T., . . . Beaty, R. E. (2023). Multilingual semantic distance: Automatic verbal creativity assessment in many languages. Psychology of Aesthetics, Creativity, and the Arts, 17(4), 495–507. https://doi.org/10.1037/aca0000618",
  lemmas = "Měchura, M. (n.d.). Lemmatization lists [Data set]. GitHub. https://github.com/michmech/lemmatization-lists"
)

refs_text <- function(keys) paste(unname(sort(WR_REFS[unique(c("app", keys))])), collapse = "\n\n")

add_stamp <- function(df, settings) {
  if (is.null(df) || !nrow(df)) return(df)
  df$app_version <- app_stamp(); df$app_settings <- settings
  df
}

# "Version 1.0.0, build abc1234" as it appears in the Method text
version_text <- function(lang = "en") paste0("Version ", APP_VERSION,
  if (nzchar(APP_BUILD)) paste0(if (lang == "en") ", build " else "、ビルド ", APP_BUILD) else "")

# ---- The shared page ----------------------------------------------------------
# intro = c(en, ja); tips = list of c(en, ja) for this tab; controls = extra inputs above the version line
cite_panel_ui <- function(id, intro, tips = list(), controls = NULL) {
  div(class = "tool",
    div(class = "ctrl-col",
      h4(L("Method text for your thesis", "卒業論文の「方法」の文章")),
      P(intro[1], intro[2], cls = "small"),
      controls,
      div(class = "verdict small good", L(sprintf("You are using version %s.", app_stamp()), sprintf("使用中のバージョン：%s", app_stamp()))),
      div(class = "note", mini(L("Before you paste it", "貼り付ける前に")),
        tags$ul(
          LI("Fill in or delete everything in [brackets]. Only say you checked something if you did.",
             "［　］の中は自分で書きかえるか、削除してください。確認したと書けるのは、実際に確認したことだけです。"),
          lapply(tips, function(t) LI(t[1], t[2])),
          LI("Keep your input CSV and the CSVs you download. Their last two columns record the version and settings.",
             "入力の CSV とダウンロードした CSV は保管してください。最後の2列にバージョンと設定が記録されます。"),
          LI("In your reference list, put titles in italics.", "参考文献リストでは、書名・雑誌名などを斜体にしてください。")))),
    div(class = "fig-col wide", uiOutput(paste0(id, "_cite_text"))))
}

# warnings = list of c(en, ja), shown above the text
cite_panel_text <- function(id, en, ja, refs, warnings = list()) {
  box <- function(key, title, value, rows, lang = NULL) {
    bid <- paste0(id, "_cite_", key)
    tagList(h4(title),
      tags$textarea(id = bid, class = "wr-cite-box", readonly = NA, rows = rows, lang = lang, value),
      div(class = "btn-row", tags$button(type = "button", class = "btn btn-ghost btn-sm", onclick = sprintf("ERL.copyBox('%s', this)", bid), L("Copy", "コピー"))))
  }
  tagList(
    lapply(warnings, function(w) div(class = "verdict small warn", L(w[1], w[2]))),
    box("en", L("Method (English)", "方法（英語）"), en, 11),
    box("ja", L("Method (Japanese)", "方法（日本語）"), ja, 9, "ja"),
    box("refs", L("References", "参考文献"), refs, 12))
}

# ---- Writing tab --------------------------------------------------------------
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
  refs_text(c(unlist(WR_SOURCES[intersect(names(WR_SOURCES), fams)], use.names = FALSE), if (taaled && "ld" %in% fams) "taaled"))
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
# Method paragraph. n = paragraphs; n42 / n50 = paragraphs too short for HD-D / MATTR.
wr_methods <- function(fams, taaled, ext, n, n42, n50, udpipe_version = "", custom_list = FALSE, lang = "en") {
  has <- function(f) f %in% fams
  if (lang == "en") {
    out <- sprintf("The %d paragraphs were analyzed with the Writing tab of Seeing Research Design (%s; Kabir, %s).", n, version_text(), APP_YEAR)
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
    out <- sprintf("%d 段落を、Seeing Research Design（%s；Kabir, %s）の Writing タブで分析した。", n, version_text("ja"), APP_YEAR)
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

# ---- AUT tab ------------------------------------------------------------------
# rep = ticked results (flu, flex, elab, orig, len, agree, sd, semdis); s = facts about the data:
#   n, np, items (data frame: item, en, ja, custom), has_cond, n_invalid, english (any English responses),
#   agree (list: n, alpha = named numbers) or NULL, sd_model, sd (r with originality: r, n) or NULL, japanese
aut_alpha <- function(a) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", a))
aut_default_model <- function(m) grepl("paraphrase-multilingual", m, fixed = TRUE)
aut_ref_keys <- function(rep, s) c("guilford", "wahbeh",
  if ("agree" %in% rep) "hayes",
  if ("sd" %in% rep && aut_default_model(s$sd_model)) "reimers",
  if ("semdis" %in% rep) "beaty",
  if (any(c("sd", "semdis") %in% rep) && s$japanese) "patterson")

aut_methods <- function(rep, s, lang = "en") {
  has <- function(k) k %in% rep
  en <- lang == "en"; it <- s$items; std <- it[!it$custom, , drop = FALSE]; cus <- it[it$custom, , drop = FALSE]
  join <- function(x) {
    if (!en) return(paste(x, collapse = "、"))
    if (length(x) < 2) x else if (length(x) == 2) paste(x, collapse = " and ") else paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
  }
  codes <- c("valid", if (has("flex")) "category", if (has("elab")) "elaboration", if (has("orig")) "originality")
  cj <- c(valid = "妥当性", category = "カテゴリー", elaboration = "精緻性", originality = "独創性")
  ce <- c(valid = "validity", category = "category", elaboration = "elaboration", originality = "originality")
  rated <- c(if (has("elab")) "elaboration", if (has("orig")) "originality")
  out <- character(0); add <- function(...) out <<- c(out, sprintf(...))
  if (en) {
    add("Responses to the Alternate Uses Task (AUT; Guilford et al., 1978) were scored with the AUT tab of Seeing Research Design (%s; Kabir, %s).", version_text(), APP_YEAR)
    add("The data were %d responses from %d participants to %d object%s (%s).", s$n, s$np, nrow(it), if (nrow(it) == 1) "" else "s", join(it$en))
    add("Each response was coded for %s by %s%s.", join(unname(ce[codes])), if (has("agree")) "two raters" else "[one rater / two raters]", if (nrow(std)) ", using the codebook of Wahbeh et al. (2024)" else ", following the scoring rules of Wahbeh et al. (2024)")
    if (has("flex") && nrow(cus)) add("Categories for %s were made for this study [describe how].", join(cus$en))
    if (has("flex")) add("The app suggested categories from keywords, and [the rater confirmed or changed every one].")
    add("Uses judged not possible with the object were excluded (n = %d).", s$n_invalid)
    unit <- if (s$has_cond) "each participant, object, and condition" else "each participant and object"
    if (has("flu") || has("flex")) add("For %s, %s.", unit, join(c(if (has("flu")) "fluency was the number of valid responses", if (has("flex")) "flexibility was the number of different categories")))
    if (length(rated)) add("%s rated from 0 to 2 for each response, and the score for %s was the [highest / mean] rating.",
      if (length(rated) == 2) "Elaboration and originality were" else paste0(toupper(substr(rated, 1, 1)), substring(rated, 2), " was"), unit)
    if (has("len")) add("Response length was the mean number of characters%s per valid response, not counting spaces and punctuation.", if (s$english) " [or words, for English responses]" else "")
    if (has("agree")) add("For the %d responses coded [independently] by both raters, Krippendorff's alpha (Hayes & Krippendorff, 2007) was %s. [Disagreements were settled by ...]", s$agree$n,
      join(paste(aut_alpha(s$agree$alpha), "for", ce[names(s$agree$alpha)])))
    if (has("sd")) {
      add("Semantic distance was calculated as 1 minus the cosine similarity between the object name and each response, with the multilingual sentence model %s%s. The score for %s was the [mean / highest] distance across valid responses.",
        if (nzchar(s$sd_model)) s$sd_model else "[name of the model]", if (aut_default_model(s$sd_model)) " (Reimers & Gurevych, 2020)" else " [cite the model]", unit)
    }
    if (has("semdis")) add("Responses were also scored with the SemDis platform (Beaty & Johnson, 2021), using [model and settings].")
    if (s$japanese && (has("sd") || has("semdis"))) add("Japanese was not among the 12 languages tested by Patterson et al. (2023), so semantic distance scores for Japanese responses should be interpreted with caution.")
    if (has("sd") && !is.null(s$sd)) add("Across responses, semantic distance correlated with rated originality at r = %s (n = %d).", aut_alpha(s$sd$r), s$sd$n)
    paste(out, collapse = " ")
  } else {
    add("代替用途課題（AUT；Guilford et al., 1978）の回答を、Seeing Research Design（%s；Kabir, %s）の AUT タブで採点した。", version_text("ja"), APP_YEAR)
    add("データは、参加者 %d 名による %d 種類の物（%s）への %d 件の回答である。", s$np, nrow(it), join(it$ja), s$n)
    add("%sの評定者が、Wahbeh et al.（2024）の%sに従って、各回答の%sをコーディングした。", if (has("agree")) "2名" else "［1名／2名］", if (nrow(std)) "コードブック" else "採点規則", join(unname(cj[codes])))
    if (has("flex") && nrow(cus)) add("%sのカテゴリーは本研究で作成した［作成方法を書く］。", join(cus$ja))
    if (has("flex")) add("カテゴリーの候補はアプリがキーワードから示し、［評定者がすべて確認または修正した］。")
    add("その物では不可能と判断した用途は除外した（%d 件）。", s$n_invalid)
    unit <- if (s$has_cond) "参加者・物・条件ごと" else "参加者・物ごと"
    if (has("flu") || has("flex")) add("%sに、%sとした。", unit, join(c(if (has("flu")) "妥当な回答の数を流暢性", if (has("flex")) "異なるカテゴリーの数を柔軟性")))
    if (length(rated)) add("%sは回答ごとに 0〜2 で評定し、%sの［最大値／平均値］を得点とした。", paste(unname(cj[rated]), collapse = "と"), unit)
    if (has("len")) add("回答の長さは、妥当な回答1件あたりの平均文字数%s（空白と記号を除く）とした。", if (s$english) "［英語の回答では語数］" else "")
    if (has("agree")) add("2名が［独立に］コーディングした %d 件の回答について、Krippendorff の α（Hayes & Krippendorff, 2007）は%sであった。［不一致は……により決定した。］", s$agree$n,
      join(paste0(cj[names(s$agree$alpha)], "で ", aut_alpha(s$agree$alpha))))
    if (has("sd")) add("意味的距離は、多言語の文モデル %s%sを用い、物の名前と各回答のコサイン類似度を 1 から引いて求めた。%sに、妥当な回答の［平均値／最大値］を得点とした。",
      if (nzchar(s$sd_model)) s$sd_model else "［モデル名］", if (aut_default_model(s$sd_model)) "（Reimers & Gurevych, 2020）" else "［モデルの出典］", unit)
    if (has("semdis")) add("また、SemDis（Beaty & Johnson, 2021）でも［モデルと設定］を用いて採点した。")
    if (s$japanese && (has("sd") || has("semdis"))) add("日本語は Patterson et al.（2023）が検証した12言語に含まれていないため、日本語の回答の意味的距離は慎重に解釈する必要がある。")
    if (has("sd") && !is.null(s$sd)) add("回答レベルでの意味的距離と独創性の評定との相関は r = %s（n = %d）であった。", aut_alpha(s$sd$r), s$sd$n)
    paste(out, collapse = "")
  }
}

# One line for the app_settings column, and the model name read back when a coded file is reloaded
aut_settings <- function(map, coder, n_kw, sd_model) paste(c(
  paste0("codebooks=", paste(names(map), map, sep = ":", collapse = ",")),
  if (nzchar(coder)) paste0("coder=", coder),
  paste0("unconfirmed_keyword_categories=", n_kw),
  if (nzchar(sd_model)) paste0("sd_model=", sd_model)), collapse = "; ")
aut_model_from <- function(x) { m <- regmatches(x, regexpr("(?<=sd_model=)[^;]+", x, perl = TRUE)); if (length(m)) trimws(m[1]) else "" }
