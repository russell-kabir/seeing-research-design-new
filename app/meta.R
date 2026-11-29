# =============================================================================
# Meta-analysis tab: a two-stage, cohort-level ("internal" or "mini")
# meta-analysis, built for repeated course cohorts such as the FLCA ×
# speaking self-efficacy (S-SE) data from successive 8-week classes.
#   Stage 1: one effect size per cohort (Fisher's z of r, or a standardized
#            pre–post change), computed from student-level rows in the browser.
#   Stage 2: common- and random-effects pooling, heterogeneity (Q, I², H², τ,
#            prediction interval), moderators (subgroups, meta-regression,
#            permutation test), robustness (funnel/Egger, leave-one-out,
#            cumulative), and a write-up with matching metafor code.
# Statistics: meta_engine.R (base R; checked against metafor::rma()).
# Sourced by app.R, which defines L(), P(), Lh(), Lc(), LI(), sel(), fig() etc.
# =============================================================================

# ---- Simulated demo cohorts (clearly labelled as simulated) -------------------
ma_demo <- function() with_seed(2026, {
  cohorts <- data.frame(
    cohort = c("2016-1", "2017-1", "2017-2", "2018-1", "2019-1", "2019-2", "2020-1", "2021-1", "2022-1", "2023-1", "2024-1", "2025-1"),
    year = c(2016, 2017, 2017, 2018, 2019, 2019, 2020, 2021, 2022, 2023, 2024, 2025),
    course = c("Standard", "Ecotonos", "Standard", "Rocket", "Ecotonos", "Rocket", "Ecotonos", "Rocket", "Standard", "Ecotonos", "Rocket", "Ecotonos"),
    mode = c(rep("in-person", 6), "online", "online", rep("in-person", 4)),
    n = c(24, 31, 19, 38, 27, 22, 35, 29, 41, 26, 33, 30), stringsAsFactors = FALSE)
  sim <- cohorts$course != "Standard"
  rho_pre <- tanh(atanh(-.55) + .28 * (cohorts$mode == "online") + rnorm(nrow(cohorts), 0, .07))
  ids <- 0; out <- list(); repeaters <- character(0)
  for (j in seq_len(nrow(cohorts))) {
    n <- cohorts$n[j]
    id <- sprintf("S%03d", ids + seq_len(n)); ids <- ids + n
    if (j %in% c(5, 9, 11)) { pick <- sample(unlist(lapply(out, function(o) unique(o$student_id))), 2); id[1:2] <- pick }   # students who retook the course
    z1 <- rnorm(n); z2 <- rnorm(n)
    f0 <- 3.2 + .7 * z1
    s0 <- 3.7 + .9 * (rho_pre[j] * z1 + sqrt(1 - rho_pre[j]^2) * z2)
    f1 <- f0 - (.15 + .25 * sim[j]) + rnorm(n, 0, .42)
    s1 <- s0 + (.20 + .35 * sim[j]) + rnorm(n, 0, .5)
    major <- sample(c("Education", "Humanities", "Science"), n, TRUE, prob = c(.5, .3, .2))
    cl <- function(x, lo, hi) round(pmin(hi, pmax(lo, x)), 2)
    pre <- data.frame(student_id = id, cohort = cohorts$cohort[j], year = cohorts$year[j], course = cohorts$course[j], mode = cohorts$mode[j],
                      major = major, wave = "pre", flca = cl(f0, 1, 5), sse = cl(s0, 1, 6), stringsAsFactors = FALSE)
    post <- pre; post$wave <- "post"; post$flca <- cl(f1, 1, 5); post$sse <- cl(s1, 1, 6)
    drop <- sample(n, max(1, round(n * .08)))           # a few students missed the post survey
    post$flca[drop] <- NA; post$sse[drop] <- NA
    out[[j]] <- rbind(pre, post)
  }
  do.call(rbind, out)
})
MA_DEMO <- ma_demo()

# Cohort codes such as "FA2020" or "SP2023": add term, year and a chronological order
ma_derive <- function(df) {
  cc <- guess_col(names(df), c("cohort", "class", "section"), NULL); if (is.null(cc)) return(df)
  lab <- as.character(df[[cc]]); m <- regmatches(lab, regexec("^([A-Za-z]+)[ _-]?((19|20)[0-9]{2})$", lab))
  ok <- vapply(m, length, 0) == 4
  if (mean(ok[!is.na(lab) & nzchar(lab)]) < .8) return(df)
  term <- toupper(vapply(m, function(z) if (length(z) == 4) z[2] else NA_character_, ""))
  yr <- as.numeric(vapply(m, function(z) if (length(z) == 4) z[3] else NA_character_, ""))
  off <- c(SP = .1, SPRING = .1, SU = .2, SUMMER = .2, FA = .3, FALL = .3, AU = .3, WI = .4, WINTER = .4)
  df$cohort_term <- term; df$cohort_year <- yr; df$cohort_time <- yr + ifelse(is.na(off[term]), .5, off[term])
  df
}
# Cronbach's alpha for a block of item columns, plus items whose item-rest correlation is negative (maybe not reverse-scored)
ma_alpha <- function(M) {
  M <- as.matrix(M); M <- M[stats::complete.cases(M), , drop = FALSE]; k <- ncol(M)
  if (k < 2 || nrow(M) < 5) return(list(a = NA, neg = character(0)))
  a <- k / (k - 1) * (1 - sum(apply(M, 2, stats::var)) / stats::var(rowSums(M)))
  ir <- vapply(seq_len(k), function(j) suppressWarnings(stats::cor(M[, j], rowSums(M[, -j, drop = FALSE]))), 0)
  list(a = a, neg = colnames(M)[is.finite(ir) & ir < 0])
}
ma_items <- function(cols, prefix) if (!nzchar(prefix %||% "")) character(0) else cols[grepl(paste0("^", gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", prefix), "[0-9]+$"), cols)]

ma_num <- function(df) { df[] <- lapply(df, function(x) { if (is.character(x)) { x[trimws(x) == ""] <- NA; utils::type.convert(x, as.is = TRUE) } else x }); df }
ma_lab <- function(scale) switch(scale, r = c("Correlation r", "相関 r"), z = c("Fisher's z", "フィッシャーの z"), d = c("Standardized mean change (g)", "標準化平均変化（g）"))
ma_bt <- function(x, scale) if (scale == "r") tanh(x) else x
ma_fmt <- function(x, k = 2) { if (is.null(x) || length(x) == 0 || !is.finite(x)) return("—"); s <- formatC(x, format = "f", digits = k); sub("^(-?)0\\.", "\\1.", s) }
ma_fmt_signed <- function(x, k = 2) { s <- ma_fmt(x, k); if (s != "—" && x < 0) sub("^-", "−", s) else s }

# ---- Vital tips (bilingual) -----------------------------------------------------
MA_TIPS <- list(
  list(k = "indep", en = "One effect size per cohort per analysis. Pre- and post-course data come from the same students, so they are not independent: analyse one wave at a time (or model the dependence with a multilevel meta-analysis, metafor::rma.mv, or robust variance estimation).",
       ja = "1つの分析につき、1コホート1つの効果量。授業前と授業後のデータは同じ学生から得られているので独立ではありません。時点ごとに分析するか、依存性をモデル化しましょう（多層メタ分析 metafor::rma.mv や頑健分散推定）。"),
  list(k = "double", en = "Students who took the course twice appear in two cohorts. Keep only their first record (or run the analysis with and without them and report both). The tab counts them for you when you map an ID column.",
       ja = "授業を2回受けた学生は2つのコホートに現れます。最初の記録だけを残しましょう（または、含めた場合と除いた場合の両方を分析して報告します）。ID の列を指定すると、このタブがその人数を数えます。"),
  list(k = "z", en = "Pool correlations as Fisher's z and report them back as r. On the z scale the sampling variance is simply 1/(n − 3), whatever the size of r.",
       ja = "相関はフィッシャーの z に変換して統合し、r に戻して報告します。z の尺度では、標本誤差の分散は r の大きさに関係なく 1/(n − 3) になります。"),
  list(k = "few", en = "With few cohorts (k below about 10–15), use REML with the Knapp–Hartung adjustment, and report the confidence interval for τ². It will be wide; say so.",
       ja = "コホートが少ないとき（k がおよそ10〜15未満）は、REML と Knapp–Hartung 調整を使い、τ² の信頼区間を報告しましょう。区間は広くなります。それをはっきり書きましょう。"),
  list(k = "tau", en = "Report τ and the prediction interval, not only I². I² is a proportion: it grows as cohorts get bigger even when the real spread (τ) stays the same (Borenstein et al., 2017). Try the ×n slider on the Pooling tab.",
       ja = "I² だけでなく、τ と予測区間を報告しましょう。I² は割合なので、本当のばらつき（τ）が同じでも、コホートが大きくなるほど大きくなります（Borenstein et al., 2017）。統合のタブの ×n スライダーで確かめましょう。"),
  list(k = "mods", en = "Moderators are cohort-level and observational. Choose them in advance, keep roughly 10 cohorts per moderator, check whether they are confounded (e.g., online years and one course type), and use a permutation test (Higgins & Thompson, 2004).",
       ja = "調整変数はコホート単位の観察的な変数です。前もって決め、調整変数1つあたりおよそ10コホートを目安にし、交絡していないか（例：オンラインの年と特定の授業タイプ）確かめ、並べ替え検定を使いましょう（Higgins & Thompson, 2004）。"),
  list(k = "eco", en = "A cohort-level moderator (e.g., the share of science majors) says nothing about individual students: that would be the ecological fallacy. Because you have the raw data, a one-stage model (students within cohorts, a multilevel model) can test student-level moderators directly (Riley et al., 2010).",
       ja = "コホート単位の調整変数（例：理系学生の割合）は、個々の学生については何も語りません。それは生態学的誤謬です。生データがあるので、1段階モデル（コホートの中の学生、つまり多層モデル）を使えば、学生レベルの調整変数を直接検定できます（Riley et al., 2010）。"),
  list(k = "meas", en = "Check that every cohort used the same items, response scale and translation. If the instrument changed, the effect sizes may not be comparable (measurement invariance). Report α for each cohort: unreliability shrinks r (observed r ≈ true r × √(rxx·ryy)).",
       ja = "すべてのコホートが同じ項目・回答尺度・翻訳を使ったか確かめましょう。尺度が変わっていれば、効果量を比べられないかもしれません（測定の不変性）。コホートごとに α を報告しましょう。信頼性が低いと r は小さくなります（観測された r ≈ 真の r × √(rxx·ryy)）。"),
  list(k = "internal", en = "In an internal meta-analysis of your own cohorts, include every cohort you ran, using rules decided in advance (Goh, Hall & Rosenthal, 2016). Funnel asymmetry here is not publication bias: it is a small-cohort effect worth explaining.",
       ja = "自分のコホートの内部メタ分析では、前もって決めた基準で、実施したすべてのコホートを含めましょう（Goh, Hall & Rosenthal, 2016）。ここでのファネルの非対称は出版バイアスではなく、説明すべき「小さいコホートの効果」です。"),
  list(k = "bench", en = "Compare with the field, using L2 benchmarks for r of about .25 (small), .40 (medium) and .60 (large) (Plonsky & Oswald, 2014). Published meta-analyses give r = −.36 for L2 anxiety and achievement (Teimouri, Goetze & Plonsky, 2019), r = −.39 for FLCAS and achievement (Botes, Dewaele & Greiff, 2020), and r = −.70 for FL anxiety and FL self-efficacy (Zhou, Chiu, Dong & Zhou, 2023).",
       ja = "分野の基準と比べましょう。第二言語研究の r の目安は .25（小）、.40（中）、.60（大）です（Plonsky & Oswald, 2014）。既存のメタ分析では、L2 不安と学業成績は r = −.36（Teimouri, Goetze & Plonsky, 2019）、FLCAS と学業成績は r = −.39（Botes, Dewaele & Greiff, 2020）、外国語不安と外国語の自己効力感は r = −.70（Zhou, Chiu, Dong & Zhou, 2023）です。"),
  list(k = "sign", en = "Fix the sign convention before you start. Higher FLCA means more anxiety and higher S-SE means more confidence, so r should be negative. Never flip signs cohort by cohort.",
       ja = "符号の向きを最初に決めましょう。FLCA が高いほど不安が強く、S-SE が高いほど自信があるので、r は負になるはずです。コホートごとに符号を反転させてはいけません。"),
  list(k = "report", en = "Follow the Meta-Analysis Reporting Standards (MARS) in APA's JARS (Appelbaum et al., 2018). Show a cohort flow (cohorts run, then with data, then after exclusions) the way the PRISMA tab shows studies, and share the effect-size table and script.",
       ja = "APA の JARS にあるメタ分析の報告基準（MARS）に従いましょう（Appelbaum et al., 2018）。PRISMA タブが研究の流れを示すように、コホートの流れ（実施したコホート → データのあるもの → 除外後）を示し、効果量の表とスクリプトを共有しましょう。"))

# ---- UI -------------------------------------------------------------------------
ma_tab <- nav_panel(L("Meta-analysis", "メタ分析"), value = "Meta-analysis",
  div(class = "wrap corr-wrap",
    div(class = "corr-intro",
      kicker(L("Combining many small studies", "小さな研究をまとめる")),
      h2(L("Meta-analysis of your own cohorts", "自分のコホートのメタ分析")),
      P("Each class you teach is a small study. Meta-analysis turns one effect per cohort into a single estimate, says how much the cohorts really differ, and asks why. Here the example is the link between foreign language classroom anxiety (FLCA) and speaking self-efficacy (S-SE) across years of 8-week courses.",
        "担当する1つ1つのクラスは小さな研究です。メタ分析は、コホートごとの効果を1つの推定値にまとめ、コホートが本当にどれくらい違うのかを示し、その理由を問います。ここでは、何年にもわたる8週間の授業での、外国語教室不安（FLCA）とスピーキングの自己効力感（S-SE）の関係を例にします。", cls = "lede-sm")),
    navset_underline(id = "ma_sub",
      # ---- 1. Cohorts -----------------------------------------------------------
      nav_panel(tagList("1 · ", L("Cohorts & effect sizes", "コホートと効果量")), value = "es",
        div(class = "tool",
          div(class = "ctrl-col",
            kicker(L("Stage 1 of 2", "2段階のうち第1段階")),
            h3(L("From students to one effect per cohort", "学生から、コホートごとに1つの効果量へ")),
            P("A two-stage meta-analysis first summarizes each cohort with one number and its sampling variance, then combines those numbers. Load the consolidated student file (one row per student per wave) and tell the tab which columns are which.",
              "2段階のメタ分析では、まず各コホートを1つの数値とその標本誤差の分散にまとめ、次にそれらを統合します。統合された学生ファイル（1行 = 1人の学生の1時点）を読み込み、どの列が何かを指定しましょう。"),
            radioButtons("ma_src", L("Data", "データ"),
                         choiceNames = list(L("Demo: 12 simulated cohorts", "デモ：シミュレーションした12コホート"), L("My student-level CSV", "自分の学生単位の CSV"), L("A ready-made effect-size table", "作成済みの効果量の表")),
                         choiceValues = c("demo", "raw", "es"), selected = "demo"),
            conditionalPanel("input.ma_src != 'demo'",
              div(class = "upload-box",
                P("Save from Excel as “CSV UTF-8”. The file stays in your browser: nothing is uploaded.",
                  "Excel から「CSV UTF-8」で保存してください。ファイルはブラウザの中だけで使われ、どこにも送られません。", cls = "small"),
                fileInput("ma_upload", NULL, accept = c(".csv", "text/csv"), buttonLabel = L("Choose CSV…", "CSV を選ぶ…"), placeholder = "No file / ファイルなし"))),
            uiOutput("ma_map"),
            uiOutput("ma_checks")),
          div(class = "fig-col",
            div(class = "sticky-inner",
              uiOutput("ma_es_head"),
              fig("ma-multiples"),
              uiOutput("ma_es_table"),
              div(class = "btn-row", downloadButton("ma_es_csv", L("Effect sizes (CSV)", "効果量（CSV）"), class = "btn-ghost btn-sm")))))),
      # ---- 2. Pooling -------------------------------------------------------------
      nav_panel(tagList("2 · ", L("Pooling & heterogeneity", "統合と異質性")), value = "pool",
        div(class = "tool",
          div(class = "ctrl-col",
            kicker(L("Stage 2", "第2段階")),
            h3(L("One estimate, and how much the cohorts differ", "1つの推定値と、コホート間の違いの大きさ")),
            radioButtons("ma_method", L("Model", "モデル"),
                         choiceNames = list(L("Random effects (REML)", "変量効果（REML）"), L("Random effects (DerSimonian–Laird)", "変量効果（DerSimonian–Laird）"), L("Common effect (“fixed”)", "共通効果（「固定」）")),
                         choiceValues = c("REML", "DL", "FE"), selected = "REML"),
            div(class = "switches",
              input_switch("ma_knha", L("Knapp–Hartung adjustment (t-based CIs)", "Knapp–Hartung 調整（t 分布による CI）"), TRUE),
              input_switch("ma_showpi", L("Show the prediction interval", "予測区間を表示"), TRUE)),
            sel("ma_sort", L("Order cohorts by", "コホートの並べ方"),
                c(setNames("data", Lc("as in the file", "ファイルの順")), setNames("effect", Lc("effect size", "効果量")), setNames("n", Lc("sample size", "サンプルサイズ")))),
            P("Click a cohort in the forest plot to leave it out; click again to bring it back.",
              "フォレストプロットのコホートをクリックすると除外され、もう一度クリックすると戻ります。", cls = "small muted"),
            btn("ma_reset_excl", L("Bring back all cohorts", "すべてのコホートを戻す"), "btn-ghost btn-sm"),
            tags$hr(),
            kicker(L("Heterogeneity lab", "異質性の実験室")),
            P("Pretend every cohort had more (or fewer) students. The cohort results stay where they are; only their precision changes. Watch I² climb while τ barely moves.",
              "すべてのコホートの学生がもっと多かった（または少なかった）と仮定してみましょう。各コホートの結果は動かず、精度だけが変わります。τ はほとんど動かないのに、I² が上がっていくのを見ましょう。"),
            sliderInput("ma_nmult", L("Students per cohort ×", "コホートあたりの学生数 ×"), min = .25, max = 8, value = 1, step = .25, ticks = FALSE),
            uiOutput("ma_het_text")),
          div(class = "fig-col",
            div(class = "sticky-inner",
              uiOutput("ma_pool_head"),
              uiOutput("ma_tiles"),
              fig("ma-forest"),
              fig_head(L("What the random-effects model believes", "変量効果モデルが想定していること"), L("the distribution of true cohort effects · dots = observed cohorts", "コホートの真の効果の分布 · 点 = 観測されたコホート")),
              fig("ma-truedist"),
              uiOutput("ma_hetbar"))))),
      # ---- 3. Moderators ----------------------------------------------------------
      nav_panel(tagList("3 · ", L("Moderators", "調整変数")), value = "mod",
        div(class = "tool",
          div(class = "ctrl-col",
            kicker(L("Why do cohorts differ?", "なぜコホートは違うのか")),
            h3(L("Subgroups and meta-regression", "サブグループとメタ回帰")),
            P("A moderator is a cohort characteristic (course type, year, online or in person) that might explain why some cohorts show a stronger link. With few cohorts, treat every moderator result as exploratory.",
              "調整変数とは、あるコホートで関係が強い理由を説明するかもしれないコホートの特徴（授業のタイプ、年、オンラインか対面か）です。コホートが少ないときは、どの結果も探索的なものとして扱いましょう。"),
            uiOutput("ma_mod_pickers"),
            div(class = "btn-row", btn("ma_perm", L("Permutation test (1,000 shuffles)", "並べ替え検定（1,000回）"), "btn-primary btn-sm")),
            uiOutput("ma_perm_txt"),
            uiOutput("ma_confound")),
          div(class = "fig-col",
            div(class = "sticky-inner",
              uiOutput("ma_mod_head"),
              fig("ma-mod"),
              uiOutput("ma_mod_table"))))),
      # ---- 4. Robustness ----------------------------------------------------------
      nav_panel(tagList("4 · ", L("Robustness & bias", "頑健性とバイアス")), value = "rob",
        div(class = "tool",
          div(class = "ctrl-col",
            kicker(L("Would the answer survive?", "結論は揺らがないか")),
            h3(L("Small cohorts, single cohorts, and the order of evidence", "小さなコホート、1つのコホート、証拠の順序")),
            P("Three checks: does the effect depend on cohort size (funnel plot and Egger's test), on any single cohort (leave-one-out), and how did the estimate settle as cohorts were added year by year (cumulative meta-analysis)?",
              "3つの確認：効果はコホートの大きさに左右されるか（ファネルプロットと Egger 検定）、特定の1コホートに左右されるか（1つ抜き）、年ごとにコホートが加わるにつれて推定値はどう落ち着いたか（累積メタ分析）。"),
            uiOutput("ma_order_picker"),
            uiOutput("ma_egger_txt"),
            div(class = "note", mini(L("Read with care", "読むときの注意")),
              tags$ul(
                LI("In an internal meta-analysis no cohort was left in a file drawer, so asymmetry is not publication bias. It means small cohorts differ, perhaps because they were different kinds of classes.",
                   "内部メタ分析では、引き出しにしまわれたコホートはないので、非対称は出版バイアスではありません。小さいコホートが違う、つまり違う種類のクラスだったのかもしれない、ということです。"),
                LI("Egger's test has little power with fewer than about 10 cohorts.", "Egger 検定は、コホートがおよそ10未満では検出力がほとんどありません。"))),
            uiOutput("ma_sens")),
          div(class = "fig-col",
            div(class = "sticky-inner",
              fig_head(L("Funnel plot", "ファネルプロット"), L("big cohorts at the top · shaded where p < .05 (light) / .01 (dark) · orange dashes = Egger line", "大きなコホートほど上 · p < .05（薄い）/ .01（濃い）の領域を色付け · オレンジの破線 = Egger の直線")),
              fig("ma-funnel"),
              fig_head(L("Leave one cohort out", "1つのコホートを抜く"), L("pooled estimate without each cohort", "各コホートを除いた統合推定値")),
              fig("ma-loo"),
              fig_head(L("Cumulative meta-analysis", "累積メタ分析"), L("pooled estimate as cohorts are added", "コホートを加えていったときの統合推定値")),
              fig("ma-cum"))))),
      # ---- 5. Write-up ------------------------------------------------------------
      nav_panel(tagList("5 · ", L("Tips, write-up & code", "ヒント・執筆・コード")), value = "write",
        div(class = "tool",
          div(class = "ctrl-col",
            kicker(L("Before you write", "書く前に")),
            h3(L("Twelve things to get right", "押さえておきたい12のこと")),
            P("Tick each one when your analysis handles it. Unticked items are listed at the end of the draft as things still to do.",
              "分析で対応できたものにチェックを入れましょう。チェックのない項目は、下書きの最後に「まだやること」として表示されます。"),
            checkboxGroupInput("ma_tips", NULL, width = "100%",
              choiceNames = unname(lapply(seq_along(MA_TIPS), function(i) span(span(class = "tip-num", i), L(MA_TIPS[[i]]$en, MA_TIPS[[i]]$ja)))),
              choiceValues = vapply(MA_TIPS, `[[`, "", "k"))),
          div(class = "fig-col",
            div(class = "sticky-inner",
              fig_head(L("Draft Method and Results", "方法と結果の下書き"), L("updates with every choice you make in tabs 1–4", "タブ1〜4での選択に合わせて更新")),
              uiOutput("ma_report"),
              div(class = "btn-row",
                downloadButton("ma_dl_md", L("Draft (Markdown)", "下書き（Markdown）"), class = "btn-primary btn-sm"),
                downloadButton("ma_dl_r", L("metafor script (R)", "metafor スクリプト（R）"), class = "btn-ghost btn-sm"),
                downloadButton("ma_es_csv2", L("Effect sizes (CSV)", "効果量（CSV）"), class = "btn-ghost btn-sm")),
              div(class = "note", mini(L("Key references", "主な文献")),
                tags$ul(class = "small",
                  tags$li("Borenstein, M., Higgins, J. P. T., Hedges, L. V., & Rothstein, H. R. (2017). Basics of meta-analysis: I² is not an absolute measure of heterogeneity. ", tags$em("Research Synthesis Methods, 8"), "(1), 5–18."),
                  tags$li("Goh, J. X., Hall, J. A., & Rosenthal, R. (2016). Mini meta-analysis of your own studies. ", tags$em("Social and Personality Psychology Compass, 10"), "(10), 535–549."),
                  tags$li("IntHout, J., Ioannidis, J. P. A., & Borm, G. F. (2014). The Hartung-Knapp-Sidik-Jonkman method for random effects meta-analysis is straightforward and considerably outperforms the standard DerSimonian-Laird method. ", tags$em("BMC Medical Research Methodology, 14"), ", 25."),
                  tags$li("Higgins, J. P. T., & Thompson, S. G. (2004). Controlling the risk of spurious findings from meta-regression. ", tags$em("Statistics in Medicine, 23"), "(11), 1663–1682."),
                  tags$li("Plonsky, L., & Oswald, F. L. (2014). How big is “big”? Interpreting effect sizes in L2 research. ", tags$em("Language Learning, 64"), "(4), 878–912."),
                  tags$li("Teimouri, Y., Goetze, J., & Plonsky, L. (2019). Second language anxiety and achievement: A meta-analysis. ", tags$em("Studies in Second Language Acquisition, 41"), "(2), 363–387."),
                  tags$li("Botes, E., Dewaele, J.-M., & Greiff, S. (2020). The Foreign Language Classroom Anxiety Scale and academic achievement: An overview of the prevailing literature and a meta-analysis. ", tags$em("Journal for the Psychology of Language Learning, 2"), "(1), 26–56."),
                  tags$li("Zhou, S., Chiu, M. M., Dong, Z., & Zhou, W. (2023). Foreign language anxiety and foreign language self-efficacy: A meta-analysis. ", tags$em("Current Psychology, 42"), "(35)."),
                  tags$li("Riley, R. D., Lambert, P. C., & Abo-Zaid, G. (2010). Meta-analysis of individual participant data: Rationale, conduct, and reporting. ", tags$em("BMJ, 340"), ", c221."),
                  tags$li("Appelbaum, M., et al. (2018). Journal article reporting standards for quantitative research in psychology. ", tags$em("American Psychologist, 73"), "(1), 3–25."),
                  tags$li("Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor package. ", tags$em("Journal of Statistical Software, 36"), "(3), 1–48."))))))))
  ))

# ---- Server -------------------------------------------------------------------------
ma_server <- function(input, output, session) {
  lang <- reactive(input$lang %||% "both")
  tl <- function(en, ja) { l <- lang(); if (l == "en") en else if (l == "ja") ja else paste0(en, " · ", ja) }

  up <- reactiveVal(NULL)
  observeEvent(input$ma_upload, {
    f <- input$ma_upload
    tryCatch({
      rd <- read_text_csv(f$datapath); df <- ma_num(rd$df)
      up(list(df = df, name = f$name))
      showNotification(L(sprintf("Loaded %s (%d rows).", f$name, nrow(df)), sprintf("%s を読み込みました（%d 行）。", f$name, nrow(df))), type = "message")
      if (!is.null(rd$note)) showNotification(rd$note, type = "warning")
    }, error = function(e) showNotification(tagList(L("Could not use that CSV:", "その CSV は使えません："), " ", conditionMessage(e)), type = "error"))
  })
  src <- reactive(input$ma_src %||% "demo")
  raw <- reactive(if (src() == "demo") MA_DEMO else if (is.null(up())) NULL else ma_derive(up()$df))

  # ---- column mapping ----
  output$ma_map <- renderUI({
    df <- raw(); if (is.null(df)) return(P("Choose a CSV to continue.", "続けるには CSV を選んでください。", cls = "small muted"))
    cols <- names(df); numc <- cols[vapply(df, is.numeric, TRUE)]
    none <- setNames("", Lc("(none)", "（なし）"))
    g <- function(c, cand, fb = NULL) guess_col(c, cand, fb)
    if (src() == "es") {
      return(tagList(
        sel("ma_es_lab", L("Cohort / study label", "コホート・研究のラベル"), cols, g(cols, c("cohort", "study", "label", "class", "id"), cols[1])),
        radioButtons("ma_es_kind", L("The table has…", "表にあるのは…"), choiceNames = list(L("r and n (correlations)", "r と n（相関）"), L("yi and vi (any effect size)", "yi と vi（任意の効果量）")),
                     choiceValues = c("rn", "yv"), selected = if (all(c("yi", "vi") %in% tolower(cols))) "yv" else "rn"),
        conditionalPanel("input.ma_es_kind == 'rn'",
          sel("ma_es_r", "r", numc, g(numc, c("r", "ri", "cor", "correlation"), numc[1])), sel("ma_es_n", "n", numc, g(numc, c("n", "ni", "size"), numc[min(2, length(numc))]))),
        conditionalPanel("input.ma_es_kind == 'yv'",
          sel("ma_es_yi", "yi", numc, g(numc, c("yi", "es", "effect"), numc[1])), sel("ma_es_vi", "vi", numc, g(numc, c("vi", "var", "variance"), numc[min(2, length(numc))]))),
        checkboxGroupInput("ma_mods", L("Moderator columns", "調整変数の列"), choices = setdiff(cols, c(g(cols, c("cohort", "study", "label")))), inline = TRUE)))
    }
    wavec <- g(cols, c("wave", "role", "time", "timepoint", "phase", "occasion"), "")
    g_prefix <- function(cols, cands) { for (p in cands) if (length(ma_items(cols, p)) >= 2) return(p); "" }
    waves <- if (nzchar(wavec)) sort(unique(stats::na.omit(df[[wavec]]))) else character(0)
    tagList(
      div(class = "map-grid",
        sel("ma_c_cohort", L("Cohort (one class run)", "コホート（1回の授業）"), cols, g(cols, c("cohort", "class", "section", "group", "course_id"), cols[1])),
        sel("ma_c_id", L("Student ID (optional)", "学生 ID（任意）"), c(none, cols), g(cols, c("studentid", "id", "student", "participant", "pid"), "")),
        sel("ma_c_wave", L("Wave / time column (optional)", "時点の列（任意）"), c(none, cols), wavec)),
      div(class = "map-grid",
        textInput("ma_xitems", L("X item prefix (for α)", "X の項目の接頭辞（α 用）"), g_prefix(cols, c("FLCA_item", "FLCAS_", "FLCA_", "flca"))),
        textInput("ma_yitems", L("Y item prefix (for α)", "Y の項目の接頭辞（α 用）"), g_prefix(cols, c("SSE_", "SSE", "sse_", "SE_")))),
      radioButtons("ma_type", L("Effect size", "効果量"),
                   choiceNames = list(L("Correlation between two variables in each cohort (r → Fisher's z)", "各コホートでの2変数の相関（r → フィッシャーの z）"),
                                      L("Change from one wave to another in each cohort (standardized mean change)", "各コホートでの時点間の変化（標準化平均変化）")),
                   choiceValues = c("cor", "change"), selected = isolate(input$ma_type) %||% "cor"),
      conditionalPanel("input.ma_type == 'cor'",
        div(class = "map-grid",
          sel("ma_c_x", L("Variable X", "変数 X"), numc, g(numc, c("flcaoverall15", "flcaoverall", "flca", "flcas", "flcamean", "anxiety", "x"), numc[1])),
          sel("ma_c_y", L("Variable Y", "変数 Y"), numc, g(numc, c("ssemean", "sse", "ssetotal", "speakingselfefficacy", "selfefficacy", "se", "y"), numc[min(2, length(numc))])),
          uiOutput("ma_wave_one"))),
      conditionalPanel("input.ma_type == 'change'",
        div(class = "map-grid",
          sel("ma_c_v", L("Variable that changes", "変化を見る変数"), numc, g(numc, c("ssemean", "sse", "flcaoverall15", "flca"), numc[1])),
          uiOutput("ma_wave_two"))),
      checkboxGroupInput("ma_mods", L("Cohort-level moderators", "コホート単位の調整変数"), inline = TRUE,
                         choices = setdiff(cols[!grepl("[0-9]+$", cols) | cols %in% c("cohort_year", "cohort_time")], c(g(cols, c("studentid", "id", "student")), wavec, g(cols, c("cohort")))),
                         selected = intersect(c("year", "course", "mode", "cohort_term", "cohort_year", "cohort_time", "Major", "major"), cols)))
  })
  waves <- reactive({ df <- raw(); w <- input$ma_c_wave %||% ""; if (is.null(df) || !nzchar(w) || !w %in% names(df)) character(0) else as.character(sort(unique(stats::na.omit(df[[w]])))) })
  output$ma_wave_one <- renderUI({ w <- waves(); if (!length(w)) return(NULL)
    sel("ma_w1", L("Use the wave", "使う時点"), w, if ("pre" %in% w) "pre" else w[1]) })
  output$ma_wave_two <- renderUI({ w <- waves(); if (length(w) < 2) return(P("Needs a wave column with two time points and a student ID.", "2時点のある時点の列と学生 ID が必要です。", cls = "small muted"))
    tagList(sel("ma_wa", L("From", "前"), w, if ("pre" %in% w) "pre" else w[1]), sel("ma_wb", L("To", "後"), w, if ("post" %in% w) "post" else w[2])) })

  # ---- Stage 1: effect sizes ----
  stage1 <- reactive({
    df <- raw(); req(df)
    mods <- input$ma_mods %||% character(0)
    if (src() == "es") {
      lab <- input$ma_es_lab; req(lab %in% names(df))
      if ((input$ma_es_kind %||% "rn") == "rn") {
        req(input$ma_es_r %in% names(df), input$ma_es_n %in% names(df))
        r <- as.numeric(df[[input$ma_es_r]]); n <- as.numeric(df[[input$ma_es_n]])
        es <- data.frame(cohort = as.character(df[[lab]]), n = n, r = r, yi = atanh(r), vi = 1 / (n - 3), stringsAsFactors = FALSE); scale <- "r"
      } else {
        req(input$ma_es_yi %in% names(df), input$ma_es_vi %in% names(df))
        es <- data.frame(cohort = as.character(df[[lab]]), n = NA, r = NA, yi = as.numeric(df[[input$ma_es_yi]]), vi = as.numeric(df[[input$ma_es_vi]]), stringsAsFactors = FALSE); scale <- "d"
      }
      for (m in intersect(mods, names(df))) es[[m]] <- df[[m]]
      es <- es[is.finite(es$yi) & is.finite(es$vi) & es$vi > 0, ]
      return(list(es = es, scale = scale, mods = intersect(mods, names(df)), pts = NULL, checks = list(), type = "table", N = sum(es$n, na.rm = TRUE)))
    }
    cc <- input$ma_c_cohort; req(cc %in% names(df))
    type <- input$ma_type %||% "cor"
    idc <- input$ma_c_id %||% ""; wc <- input$ma_c_wave %||% ""
    has_id <- nzchar(idc) && idc %in% names(df); has_w <- nzchar(wc) && wc %in% names(df)
    checks <- list()
    d <- df[!is.na(df[[cc]]), , drop = FALSE]
    cohorts <- unique(as.character(d[[cc]]))
    if (type == "cor") {
      req(input$ma_c_x %in% names(d), input$ma_c_y %in% names(d))
      if (has_w && !is.null(input$ma_w1) && input$ma_w1 %in% as.character(d[[wc]])) d <- d[as.character(d[[wc]]) == input$ma_w1, , drop = FALSE]
      else if (has_w) checks$waves <- TRUE
      d <- d[is.finite(as.numeric(d[[input$ma_c_x]])) & is.finite(as.numeric(d[[input$ma_c_y]])), , drop = FALSE]   # rows with no scale data
      if (has_id) {
        idv <- trimws(as.character(d[[idc]])); idv[idv %in% c("", "NA")] <- NA
        checks$blank <- sum(is.na(idv))
        # the same student twice in one cohort and wave (e.g. two data files with one label): keep the first record
        key <- paste(idv, d[[cc]]); dupin <- !is.na(idv) & duplicated(key)
        checks$within <- unique(as.character(d[[cc]])[dupin]); checks$within_n <- sum(dupin)
        d <- d[!dupin, , drop = FALSE]; idv <- idv[!dupin]
        # double users: IDs in more than one cohort (blank IDs ignored)
        tabc <- tapply(as.character(d[[cc]])[!is.na(idv)], idv[!is.na(idv)], function(z) length(unique(z)))
        dbl <- names(tabc)[tabc > 1]; checks$double <- dbl
        if (isTRUE(input$ma_drop_dbl) && length(dbl)) {
          o <- order(if ("cohort_time" %in% names(d)) d$cohort_time else seq_len(nrow(d)))
          firstco <- tapply(as.character(d[[cc]])[o], idv[o], function(z) z[1])
          drop <- !is.na(idv) & idv %in% dbl & as.character(d[[cc]]) != firstco[idv]
          d <- d[!drop, , drop = FALSE]
        }
      }
      xi <- ma_items(names(d), input$ma_xitems); yi_ <- ma_items(names(d), input$ma_yitems)
      rel <- lapply(cohorts, function(co) { s <- d[as.character(d[[cc]]) == co, , drop = FALSE]
        list(ax = if (length(xi) >= 2) ma_alpha(s[, xi]) else list(a = NA, neg = character(0)), ay = if (length(yi_) >= 2) ma_alpha(s[, yi_]) else list(a = NA, neg = character(0))) })
      checks$neg_items <- unique(unlist(lapply(rel, function(r) c(r$ax$neg, r$ay$neg))))
      checks$items <- c(length(xi), length(yi_))
      res <- lapply(cohorts, function(co) { s <- d[as.character(d[[cc]]) == co, , drop = FALSE]; es_zcor(as.numeric(s[[input$ma_c_x]]), as.numeric(s[[input$ma_c_y]])) })
      ax <- vapply(rel, function(r) r$ax$a, 0); ay <- vapply(rel, function(r) r$ay$a, 0)
      if (isTRUE(input$ma_disatt) && all(is.finite(ax[is.finite(vapply(res, function(z) z[["r"]], 0))])) && all(is.finite(ay[is.finite(vapply(res, function(z) z[["r"]], 0))]))) {
        res <- lapply(seq_along(res), function(i) { z <- res[[i]]; A <- sqrt(ax[i] * ay[i]); rc <- max(-.999, min(.999, z[["r"]] / A))
          c(r = rc, n = z[["n"]], yi = atanh(rc), vi = z[["vi"]] / A^2) })
        checks$disatt <- TRUE
      }
      pts <- lapply(cohorts, function(co) { s <- d[as.character(d[[cc]]) == co, , drop = FALSE]; ok <- is.finite(s[[input$ma_c_x]]) & is.finite(s[[input$ma_c_y]])
        list(x = arr(s[[input$ma_c_x]][ok], 2), y = arr(s[[input$ma_c_y]][ok], 2)) })
      scale <- "r"
    } else {
      req(has_id, has_w, input$ma_c_v %in% names(d), !is.null(input$ma_wa), !is.null(input$ma_wb), input$ma_wa != input$ma_wb)
      d <- d[is.finite(as.numeric(d[[input$ma_c_v]])) & !(trimws(as.character(d[[idc]])) %in% c("", "NA")), , drop = FALSE]
      tabc <- tapply(as.character(d[[cc]]), as.character(d[[idc]]), function(z) length(unique(z))); checks$double <- names(tabc)[tabc > 1]
      res <- list(); pts <- list()
      for (co in cohorts) {
        s <- d[as.character(d[[cc]]) == co, , drop = FALSE]
        a <- s[as.character(s[[wc]]) == input$ma_wa, c(idc, input$ma_c_v)]; b <- s[as.character(s[[wc]]) == input$ma_wb, c(idc, input$ma_c_v)]
        m <- merge(a[!duplicated(a[[1]]), ], b[!duplicated(b[[1]]), ], by = idc, suffixes = c(".a", ".b"))
        res[[co]] <- es_smcr(as.numeric(m[[2]]), as.numeric(m[[3]]))
        pts[[co]] <- list(x = arr(m[[2]], 2), y = arr(m[[3]], 2))
      }
      res <- unname(res); pts <- unname(pts); scale <- "d"
    }
    es <- data.frame(cohort = cohorts, n = vapply(res, function(z) z[["n"]], 0), r = vapply(res, function(z) z[["r"]], 0),
                     yi = vapply(res, function(z) z[["yi"]], 0), vi = vapply(res, function(z) z[["vi"]], 0), stringsAsFactors = FALSE)
    if (type == "change") { es$m_from <- vapply(res, function(z) z[["m2"]], 0); es$m_to <- vapply(res, function(z) z[["m1"]], 0) }
    if (type == "cor" && any(is.finite(c(ax, ay)))) { es$alpha_x <- round(ax, 3); es$alpha_y <- round(ay, 3) }
    # moderators: one value per cohort (mean for numbers, most common for text); flag those that vary inside a cohort
    mods <- intersect(mods, names(d)); varies <- character(0)
    for (m in mods) {
      vals <- lapply(cohorts, function(co) stats::na.omit(d[[m]][as.character(d[[cc]]) == co]))
      if (any(vapply(vals, function(v) length(unique(v)) > 1, TRUE))) varies <- c(varies, m)
      es[[m]] <- if (is.numeric(d[[m]])) vapply(vals, function(v) if (length(v)) mean(v) else NA_real_, 0) else
        vapply(vals, function(v) if (length(v)) names(sort(table(v), decreasing = TRUE))[1] else NA_character_, "")
    }
    checks$varies <- varies
    checks$small <- es$cohort[es$n < 20]
    keep <- is.finite(es$yi) & is.finite(es$vi)
    checks$dropped <- es$cohort[!keep]
    list(es = es[keep, ], scale = scale, mods = mods, pts = pts[keep], checks = checks, type = type, N = sum(es$n[keep]),
         xl = if (type == "cor") c(input$ma_c_x, input$ma_c_y) else c(paste(input$ma_c_v, input$ma_wa), paste(input$ma_c_v, input$ma_wb)))
  })

  output$ma_checks <- renderUI({
    s <- stage1(); ck <- s$checks; if (s$type == "table") return(NULL)
    chip <- function(cls, b, txt) span(class = paste("chip", cls), tags$b(b), txt)
    tagList(
      div(class = "chips", style = "margin-top:10px",
        chip("chip-ok", nrow(s$es), L(" cohorts", " コホート")), chip("chip-ok", fint(s$N), L(" students", " 人")),
        if (length(ck$small)) chip("chip-partly", length(ck$small), L(" cohorts with n < 20", " コホートが n < 20")),
        if (length(ck$double)) chip("chip-no", length(ck$double), L(" students in 2+ cohorts", " 人が複数のコホートに")) else if (nzchar(input$ma_c_id %||% "")) chip("chip-ok", "0", L(" repeat students", " 人の再履修")),
        if (isTRUE(ck$blank > 0)) chip("chip-partly", ck$blank, L(" rows with a blank ID (kept, not matched)", " 行の ID が空欄（使用するが照合しない）")),
        if (isTRUE(ck$within_n > 0)) chip("chip-no", ck$within_n, L(" duplicate records removed", " 件の重複記録を除去")),
        if (length(ck$dropped)) chip("chip-partly", length(ck$dropped), L(" cohort(s) with no usable data", " コホートは使えるデータなし")),
        if (length(ck$neg_items)) chip("chip-no", length(ck$neg_items), L(" item(s) correlate negatively with their scale", " 項目が尺度と負の相関")),
        if (isTRUE(ck$waves)) chip("chip-no", "!", L(" several waves pooled", " 複数の時点が混在")),
        if (length(ck$varies)) chip("chip-partly", length(ck$varies), L(" moderator(s) vary within cohorts", " 個の調整変数がコホート内で変動"))),
      if (length(ck$double) && s$type == "cor") div(class = "note",
        P(sprintf("%d student(s) appear in more than one cohort (%s). Their two records are not independent.", length(ck$double), paste(head(ck$double, 6), collapse = ", ")),
          sprintf("%d 人の学生が複数のコホートに含まれています（%s）。2つの記録は独立ではありません。", length(ck$double), paste(head(ck$double, 6), collapse = ", "))),
        input_switch("ma_drop_dbl", L("Keep only each student's first cohort", "各学生の最初のコホートだけを残す"), isolate(input$ma_drop_dbl) %||% FALSE)),
      if (isTRUE(ck$within_n > 0)) div(class = "note", P(sprintf("The same student appears more than once in one cohort and wave (%s). Only the first record was kept. If a cohort holds two data collections under one label (for example a pre and a post file), recode the wave column so each collection has its own value.", paste(ck$within, collapse = ", ")),
        sprintf("同じ学生が1つのコホート・時点に複数回現れます（%s）。最初の記録だけを残しました。1つのラベルの下に2回分のデータ（例：事前と事後のファイル）がある場合は、時点の列を付け直して、それぞれ別の値にしてください。", paste(ck$within, collapse = ", ")))),
      if (length(ck$dropped)) P(sprintf("Not in this analysis (no data for the chosen wave or too few students): %s.", paste(ck$dropped, collapse = ", ")),
                                sprintf("この分析に含まれないコホート（選んだ時点のデータがない、または学生が少なすぎる）：%s。", paste(ck$dropped, collapse = "、")), cls = "small muted"),
      if (length(ck$neg_items)) div(class = "note", P(sprintf("Negative item–rest correlation in at least one cohort: %s. Check that reverse-keyed items were recoded before averaging.", paste(ck$neg_items, collapse = ", ")),
        sprintf("少なくとも1つのコホートで項目と残りの合計の相関が負：%s。逆転項目を平均する前に反転したか確かめましょう。", paste(ck$neg_items, collapse = ", ")))),
      if (s$type == "cor" && isTRUE(all(ck$items >= 2))) input_switch("ma_disatt", L("Correct each r for unreliability (r ÷ √(αX·αY))", "信頼性による希薄化を修正（r ÷ √(αX·αY)）"), isolate(input$ma_disatt) %||% FALSE),
      if (isTRUE(ck$disatt)) P("Disattenuated: each cohort's r was divided by √(αX·αY) and its sampling variance by αX·αY (Hunter & Schmidt). Use it as a sensitivity analysis next to the observed correlations.",
                               "希薄化を修正：各コホートの r を √(αX·αY) で割り、標本誤差の分散を αX·αY で割りました（Hunter & Schmidt）。観測された相関と並べて、感度分析として使いましょう。", cls = "small muted"),
      if (length(ck$varies)) P(sprintf("Varies within cohorts, so summarized per cohort (mean or most common): %s. Cohort-level summaries cannot speak for individual students (ecological fallacy).", paste(ck$varies, collapse = ", ")),
                               sprintf("コホート内で変動するため、コホートごとに要約しました（平均または最頻値）：%s。コホート単位の要約は個々の学生については語れません（生態学的誤謬）。", paste(ck$varies, collapse = ", ")), cls = "small muted"),
      if (src() == "demo") P("Demo data are simulated (12 cohorts, 2016–2025, pre and post waves, a few students who retook the course). They are not real class data.",
                             "デモデータはシミュレーションです（2016〜2025年の12コホート、授業前と授業後、再履修した学生が数名）。実際のクラスのデータではありません。", cls = "small muted"))
  })

  output$ma_es_head <- renderUI({
    s <- stage1()
    fig_head(if (s$type == "change") L("Each cohort's change", "コホートごとの変化") else L("Each cohort's correlation", "コホートごとの相関"),
             if (s$type == "change") L("grey = each student's from → to · orange = cohort means", "灰色 = 各学生の変化 · オレンジ = コホート平均") else L("one panel per cohort · r and n under each", "1パネル = 1コホート · 下に r と n"))
  })
  observe({
    s <- stage1(); es <- s$es; if (is.null(s$pts)) { session$sendCustomMessage("erl_ma_multi", list(kind = "none")); return() }
    session$sendCustomMessage("erl_ma_multi", list(kind = s$type, labs = es$cohort, n = es$n, r = arr(es$r, 2), yi = arr(es$yi, 2),
      pts = s$pts, xl = s$xl[1], yl = s$xl[2]))
  })
  output$ma_es_table <- renderUI({
    s <- stage1(); es <- s$es
    has_a <- "alpha_x" %in% names(es)
    hd <- c(Lh("Cohort", "コホート"), "n", if (s$scale == "r") "r", if (s$scale == "r") "z" else "g", "v", Lh("weight (RE)", "重み（RE）"), if (has_a) c("α X", "α Y"), s$mods)
    f <- fit(); wt <- if (!is.null(f)) f$w_all else rep(NA, nrow(es))
    rows <- vapply(seq_len(nrow(es)), function(i) paste0("<tr><td>", esc(es$cohort[i]), "</td><td class='num'>", ifelse(is.na(es$n[i]), "—", es$n[i]), "</td>",
      if (s$scale == "r") paste0("<td class='num'>", ma_fmt_signed(es$r[i]), "</td>") else "",
      "<td class='num'>", ma_fmt_signed(es$yi[i], 3), "</td><td class='num'>", formatC(es$vi[i], format = "f", digits = 4), "</td><td class='num'>",
      if (is.finite(wt[i])) sprintf("%.1f%%", wt[i]) else "—", "</td>",
      if (has_a) sprintf("<td class='num'>%s</td><td class='num'>%s</td>", ma_fmt(es$alpha_x[i]), ma_fmt(es$alpha_y[i])) else "",
      paste0(vapply(s$mods, function(m) paste0("<td>", esc(as.character(if (is.numeric(es[[m]])) round(es[[m]][i], 2) else es[[m]][i])), "</td>"), ""), collapse = ""), "</tr>"), "")
    HTML(paste0("<div class='ma-scroll'><table class='mini-table'><thead><tr>", paste0("<th>", hd, "</th>", collapse = ""), "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table></div>"))
  })
  es_csv <- function(file) { s <- stage1(); utils::write.csv(s$es, file, row.names = FALSE, fileEncoding = "UTF-8") }
  output$ma_es_csv <- downloadHandler(filename = function() "cohort_effect_sizes.csv", content = es_csv)
  output$ma_es_csv2 <- downloadHandler(filename = function() "cohort_effect_sizes.csv", content = es_csv)

  # ---- exclusions (click in forest plot) ----
  excl <- reactiveVal(character(0))
  observeEvent(input$ma_toggle, { e <- excl(); k <- input$ma_toggle$lab; excl(if (k %in% e) setdiff(e, k) else c(e, k)) })
  observeEvent(list(input$ma_reset_excl, input$ma_src, input$ma_upload, input$ma_type), excl(character(0)), ignoreInit = TRUE)

  # ---- Stage 2 ----
  meth <- reactive(input$ma_method %||% "REML")
  kh <- reactive(isTRUE(input$ma_knha) && meth() != "FE")
  use <- reactive({ es <- stage1()$es; es[!es$cohort %in% excl(), , drop = FALSE] })
  fit <- reactive({
    es <- use(); if (nrow(es) < 2) return(NULL)
    f <- ma_fit(es$yi, es$vi, method = meth(), knha = kh())
    if (is.null(f)) return(NULL)
    all <- stage1()$es; f$w_all <- ifelse(all$cohort %in% es$cohort, NA, NA)
    f$w_all[match(es$cohort, all$cohort)] <- f$w
    f$qp <- if (meth() != "FE" && nrow(es) >= 3) ma_qprofile(f) else NULL
    f$fe <- ma_fit(es$yi, es$vi, method = "FE")
    f
  })
  fit_lab <- reactive(c(switch(meth(), REML = "random effects (REML)", DL = "random effects (DerSimonian–Laird)", FE = "common effect"),
                        switch(meth(), REML = "変量効果（REML）", DL = "変量効果（DerSimonian–Laird）", FE = "共通効果")))

  output$ma_pool_head <- renderUI({
    f <- fit(); s <- stage1(); validate(need(!is.null(f), "Need at least two cohorts / 2つ以上のコホートが必要です"))
    sc <- s$scale; b <- ma_bt(f$b[1], sc)
    words <- if (sc == "r") r_words(b) else c("", "")
    div(class = "design-head",
      fig_head(L(sprintf("Pooled %s = %s across %d cohorts", if (sc == "r") "r" else "g", ma_fmt_signed(b), f$k), sprintf("%d コホートを統合した %s = %s", f$k, if (sc == "r") "r" else "g", ma_fmt_signed(b))),
               L(fit_lab()[1], fit_lab()[2])),
      if (sc == "r") P(sprintf("On average, %s between %s and %s.", words[1], s$xl[1], s$xl[2]), sprintf("平均して、%s と %s の間には%sがあります。", s$xl[1], s$xl[2], words[2]), cls = "small muted"))
  })
  output$ma_tiles <- renderUI({
    f <- fit(); req(f); sc <- stage1()$scale; bt <- function(x) ma_fmt_signed(ma_bt(x, sc))
    q <- f$qp
    tiles_html(list(
      c(Lh("Pooled estimate", "統合推定値"), bt(f$b[1]), sprintf("95%% CI [%s, %s]", bt(f$ci.lb[1]), bt(f$ci.ub[1])), "1"),
      c(Lh("Prediction interval", "予測区間"), if (meth() == "FE") "—" else sprintf("%s to %s", bt(f$pi.lb), bt(f$pi.ub)), Lh("where a new cohort's true effect will probably fall", "新しいコホートの真の効果がおそらく入る範囲")),
      c("τ", if (meth() == "FE") "0" else ma_fmt(f$tau, 3), if (!is.null(q)) sprintf("95%% CI [%s, %s] (z)", ma_fmt(q$tau[1], 3), ma_fmt(q$tau[2], 3)) else Lh("SD of true effects (z scale)", "真の効果の SD（z 尺度）")),
      c("I²", sprintf("%.0f%%", f$I2), if (!is.null(q)) sprintf("95%% CI [%.0f%%, %.0f%%]", q$I2[1], q$I2[2]) else ""),
      c("Q", sprintf("%.1f", f$QE), sprintf("df = %d, %s", f$QEdf, p_txt(f$QEp))),
      c("H²", sprintf("%.2f", f$H2), Lh("1 = no more spread than sampling error", "1 = 標本誤差以上のばらつきなし"))))
  })
  observe({
    f <- fit(); s <- stage1(); req(f)
    es <- s$es; ord <- switch(input$ma_sort %||% "data", data = seq_len(nrow(es)), effect = order(es$yi), n = order(-es$n))
    es <- es[ord, ]; crit <- f$crit; sc <- s$scale
    inc <- !es$cohort %in% excl()
    se <- sqrt(es$vi); lo <- es$yi - stats::qnorm(.975) * se; hi <- es$yi + stats::qnorm(.975) * se
    w <- f$w_all[ord]
    session$sendCustomMessage("erl_ma_forest", list(
      labs = es$cohort, n = es$n, yi = arr(ma_bt(es$yi, sc), 3), lo = arr(ma_bt(lo, sc), 3), hi = arr(ma_bt(hi, sc), 3), w = arr(w, 2), inc = I(inc),
      b = scal(ma_bt(f$b[1], sc), 3), blo = scal(ma_bt(f$ci.lb[1], sc), 3), bhi = scal(ma_bt(f$ci.ub[1], sc), 3),
      pilo = if (isTRUE(input$ma_showpi) && meth() != "FE") scal(ma_bt(f$pi.lb, sc), 3) else NA, pihi = if (isTRUE(input$ma_showpi) && meth() != "FE") scal(ma_bt(f$pi.ub, sc), 3) else NA,
      fe = scal(ma_bt(f$fe$b[1], sc), 3), felo = scal(ma_bt(f$fe$ci.lb[1], sc), 3), fehi = scal(ma_bt(f$fe$ci.ub[1], sc), 3),
      model = Lc(fit_lab()[1], fit_lab()[2]), scaleModel = meth(),
      mshort = switch(meth(), REML = Lc("Random effects", "変量効果"), DL = Lc("Random effects (DL)", "変量効果（DL）"), FE = Lc("Common effect", "共通効果")), xlab = Lc(ma_lab(sc)[1], ma_lab(sc)[2]), scale = sc,
      tau2 = scal(f$tau2, 4), I2 = scal(f$I2, 1)))
    # distribution of true effects
    xs <- seq(min(c(es$yi, f$b[1] - 3.5 * max(f$tau, .02))), max(c(es$yi, f$b[1] + 3.5 * max(f$tau, .02))), length.out = 120)
    session$sendCustomMessage("erl_ma_true", list(x = arr(ma_bt(xs, sc), 3), dens = arr(if (f$tau > 1e-6) stats::dnorm(xs, f$b[1], f$tau) else rep(0, length(xs)), 4),
      mu = scal(ma_bt(f$b[1], sc), 3), tau0 = f$tau < 1e-6, yi = arr(ma_bt(f$y, sc), 3), w = arr(f$w, 2),
      pilo = scal(ma_bt(f$pi.lb, sc), 3), pihi = scal(ma_bt(f$pi.ub, sc), 3), xlab = Lc(ma_lab(sc)[1], ma_lab(sc)[2]), fe = meth() == "FE"))
  })
  # heterogeneity lab: same effects, n multiplied
  lab_fit <- reactive({
    es <- use(); m <- input$ma_nmult %||% 1; if (nrow(es) < 3) return(NULL)
    list(base = ma_fit(es$yi, es$vi, method = if (meth() == "FE") "REML" else meth()), mult = ma_fit(es$yi, es$vi / m, method = if (meth() == "FE") "REML" else meth()), m = m)
  })
  output$ma_hetbar <- renderUI({
    f <- fit(); req(f); I2 <- max(0, min(100, f$I2))
    HTML(sprintf('<div class="ma-hetbar"><div class="ma-hb-lbl">%s</div><div class="ma-hb"><span class="ma-hb-true" style="width:%.1f%%">%s</span><span class="ma-hb-samp" style="width:%.1f%%">%s</span></div></div>',
      Lh("Of the spread you see in the forest plot…", "フォレストプロットに見えるばらつきのうち…"), I2, if (I2 >= 12) sprintf("%.0f%% %s", I2, Lh("real differences (I²)", "本当の違い（I²）")) else "",
      100 - I2, if (100 - I2 >= 12) sprintf("%.0f%% %s", 100 - I2, Lh("sampling error", "標本誤差")) else ""))
  })
  output$ma_het_text <- renderUI({
    l <- lab_fit(); req(l, l$base, l$mult)
    tiles_html(list(c(Lh("τ (true spread)", "τ（真のばらつき）"), sprintf("%s → %s", ma_fmt(l$base$tau, 3), ma_fmt(l$mult$tau, 3)), Lh("barely changes", "ほとんど変わらない")),
                    c("I²", sprintf("%.0f%% → %.0f%%", l$base$I2, l$mult$I2), Lh("depends on cohort size", "コホートの大きさで変わる"), "1")))
  })

  # ---- Moderators ----
  output$ma_mod_pickers <- renderUI({
    s <- stage1(); m <- s$mods
    if (!length(m)) return(P("Choose cohort-level moderator columns on tab 1.", "タブ1でコホート単位の調整変数を選んでください。", cls = "small muted"))
    tagList(
      sel("ma_mod1", L("Moderator", "調整変数"), m, isolate(if (!is.null(input$ma_mod1) && input$ma_mod1 %in% m) input$ma_mod1 else if ("mode" %in% m) "mode" else if ("cohort_term" %in% m) "cohort_term" else m[1])),
      uiOutput("ma_mod_numtype"),
      checkboxGroupInput("ma_mod_more", L("Add to the same meta-regression", "同じメタ回帰に加える"), choices = m, inline = TRUE))
  })
  output$ma_mod_numtype <- renderUI({ es <- stage1()$es; m <- input$ma_mod1; req(m %in% names(es))
    if (is.numeric(es[[m]]) && length(unique(es[[m]])) > 2) radioButtons("ma_mod_as", NULL, choiceNames = list(L("continuous (slope)", "連続（傾き）"), L("categories (subgroups)", "カテゴリー（サブグループ）")), choiceValues = c("cont", "cat"), inline = TRUE) else NULL })
  mod_data <- reactive({
    es <- use(); m <- input$ma_mod1; req(m %in% names(es))
    more <- setdiff(input$ma_mod_more %||% character(0), m)
    cont <- is.numeric(es[[m]]) && length(unique(es[[m]])) > 2 && (input$ma_mod_as %||% "cont") == "cont"
    df <- es; df[[m]] <- if (cont) as.numeric(df[[m]]) else factor(df[[m]])
    for (mm in more) if (!is.numeric(df[[mm]])) df[[mm]] <- factor(df[[mm]])
    ok <- stats::complete.cases(df[, c(m, more), drop = FALSE]); df <- df[ok, , drop = FALSE]
    fml <- stats::as.formula(paste("~", paste(sprintf("`%s`", c(m, more)), collapse = " + ")))
    X <- tryCatch(stats::model.matrix(fml, df), error = function(e) NULL)
    list(df = df, m = m, more = more, cont = cont, X = X)
  })
  mod_fit <- reactive({ md <- mod_data(); req(md$X); ma_fit(md$df$yi, md$df$vi, md$X, method = if (meth() == "FE") "FE" else meth(), knha = kh()) })
  output$ma_mod_head <- renderUI({
    md <- mod_data(); f <- mod_fit()
    validate(need(!is.null(f), "Not enough cohorts for this model (need more cohorts than coefficients) / このモデルにはコホートが足りません"))
    base <- fit(); r2 <- if (!is.null(base) && base$tau2 > 0) max(0, (base$tau2 - f$tau2) / base$tau2) else NA
    fig_head(L(sprintf("%s: %s = %.2f, %s", md$m, if (kh()) "F" else "QM", f$QM, p_txt(f$QMp)), sprintf("%s：%s = %.2f, %s", md$m, if (kh()) "F" else "QM", f$QM, p_txt(f$QMp))),
             L(sprintf("k = %d · residual τ² = %.4f · R² = %s", f$k, f$tau2, if (is.na(r2)) "—" else sprintf("%.0f%%", 100 * r2)),
               sprintf("k = %d · 残差 τ² = %.4f · R² = %s", f$k, f$tau2, if (is.na(r2)) "—" else sprintf("%.0f%%", 100 * r2))))
  })
  observe({
    md <- mod_data(); f <- mod_fit(); req(f); sc <- stage1()$scale; df <- md$df; m <- md$m
    if (md$cont && !length(md$more)) {
      xs <- seq(min(df[[m]]), max(df[[m]]), length.out = 40)
      X <- cbind(1, xs); pr <- as.numeric(X %*% f$b)
      Vb <- solve(crossprod(f$X, (1 / (f$v + f$tau2)) * f$X)) * (if (kh()) sum((1 / (f$v + f$tau2)) * (f$y - f$X %*% f$b)^2) / f$QEdf else 1)
      se <- sqrt(rowSums((X %*% Vb) * X))
      session$sendCustomMessage("erl_ma_mod", list(kind = "cont", x = arr(df[[m]], 3), y = arr(ma_bt(df$yi, sc), 3), w = arr(f$w, 2), labs = df$cohort,
        lx = arr(xs, 3), ly = arr(ma_bt(pr, sc), 3), llo = arr(ma_bt(pr - f$crit * se, sc), 3), lhi = arr(ma_bt(pr + f$crit * se, sc), 3),
        xlab = m, ylab = Lc(ma_lab(sc)[1], ma_lab(sc)[2])))
    } else {
      g <- if (md$cont) factor(df[[m]]) else df[[m]]
      grp <- lapply(levels(droplevels(g)), function(lv) { s <- df[g == lv, , drop = FALSE]
        ff <- if (nrow(s) >= 2) ma_fit(s$yi, s$vi, method = meth(), knha = kh() && nrow(s) >= 3) else NULL
        list(g = lv, k = nrow(s), b = if (is.null(ff)) s$yi[1] else ff$b[1], lo = if (is.null(ff)) s$yi[1] - 1.96 * sqrt(s$vi[1]) else ff$ci.lb[1],
             hi = if (is.null(ff)) s$yi[1] + 1.96 * sqrt(s$vi[1]) else ff$ci.ub[1], I2 = if (is.null(ff)) NA else ff$I2) })
      session$sendCustomMessage("erl_ma_mod", list(kind = "cat", groups = vapply(grp, `[[`, "", "g"), k = vapply(grp, `[[`, 0, "k"),
        b = arr(ma_bt(vapply(grp, `[[`, 0, "b"), sc), 3), lo = arr(ma_bt(vapply(grp, `[[`, 0, "lo"), sc), 3), hi = arr(ma_bt(vapply(grp, `[[`, 0, "hi"), sc), 3),
        y = arr(ma_bt(df$yi, sc), 3), w = arr(f$w, 2), labs = df$cohort, gi = as.integer(g) - 1L,
        xlab = Lc(ma_lab(sc)[1], ma_lab(sc)[2]), overall = scal(ma_bt(fit()$b[1], sc), 3)))
    }
  })
  output$ma_mod_table <- renderUI({
    f <- mod_fit(); req(f)
    rows <- vapply(seq_along(f$b), function(i) sprintf("<tr><td>%s</td><td class='num'>%s</td><td class='num'>%s</td><td class='num'>%s</td><td class='num'>%s</td><td class='num'>[%s, %s]</td></tr>",
      esc(gsub("`", "", f$names[i])), ma_fmt_signed(f$b[i], 3), ma_fmt(f$se[i], 3), sprintf("%.2f", f$stat[i]), fmt_p(f$pval[i]), ma_fmt_signed(f$ci.lb[i], 3), ma_fmt_signed(f$ci.ub[i], 3)), "")
    tagList(HTML(paste0("<table class='mini-table'><thead><tr><th>", Lh("term (z scale)", "項（z 尺度）"), "</th><th>b</th><th>SE</th><th>", if (kh()) "t" else "z", "</th><th>p</th><th>95% CI</th></tr></thead><tbody>",
                        paste(rows, collapse = ""), "</tbody></table>")),
      P(sprintf("Residual heterogeneity: QE(%d) = %.1f, %s; residual I² = %.0f%%. Coefficients are on the %s scale; the intercept is the reference group (or the value at 0 for a continuous moderator).",
                f$QEdf, f$QE, p_txt(f$QEp), f$I2, if (stage1()$scale == "r") "Fisher's z" else "effect-size"),
        sprintf("残差の異質性：QE(%d) = %.1f, %s；残差の I² = %.0f%%。係数は %s の尺度です。切片は基準グループ（連続の調整変数では値 0 のとき）を表します。",
                f$QEdf, f$QE, p_txt(f$QEp), f$I2, if (stage1()$scale == "r") "フィッシャーの z" else "効果量"), cls = "small muted"),
      if (f$k / max(1, f$p - 1) < 10) div(class = "note", P(sprintf("Only %d cohorts for %d moderator coefficient(s): about %.0f per coefficient. The usual guide is about 10. Treat this as exploratory.", f$k, f$p - 1, f$k / max(1, f$p - 1)),
                                                                sprintf("調整変数の係数 %d 個に対してコホートは %d：係数1つあたり約 %.0f です。目安はおよそ10なので、探索的な結果として扱いましょう。", f$p - 1, f$k, f$k / max(1, f$p - 1)))))
  })
  perm <- reactiveVal(NULL)
  observeEvent(list(input$ma_mod1, input$ma_mod_more, input$ma_mod_as, input$ma_method, input$ma_knha, excl(), stage1()), perm(NULL), ignoreInit = TRUE)
  observeEvent(input$ma_perm, { md <- mod_data(); req(md$X)
    withProgress(message = "Shuffling / 並べ替え中…", value = .5, perm(ma_permtest(md$df$yi, md$df$vi, md$X, method = if (meth() == "FE") "FE" else meth(), knha = kh(), iter = 1000))) })
  output$ma_perm_txt <- renderUI({ p <- perm(); if (is.null(p)) return(NULL)
    div(class = "note", P(sprintf("Permutation test: p = %s (%s %s shuffles of the moderator across cohorts). Compare it with the p above: with few cohorts the permutation p is the more trustworthy one.",
                                  fmt_p(p$p), if (p$exact) "all" else "", fint(p$n)),
                          sprintf("並べ替え検定：p = %s（調整変数をコホート間で %s%s 回並べ替え）。上の p と比べましょう。コホートが少ないときは並べ替えの p のほうが信頼できます。",
                                  fmt_p(p$p), if (p$exact) "全" else "", fint(p$n)))) })
  output$ma_confound <- renderUI({
    es <- use(); m <- stage1()$mods; if (length(m) < 2) return(NULL)
    pairs <- utils::combn(m, 2, simplify = FALSE)
    assoc <- vapply(pairs, function(pr) { a <- es[[pr[1]]]; b <- es[[pr[2]]]
      if (is.numeric(a) && is.numeric(b)) abs(suppressWarnings(stats::cor(a, b, use = "complete.obs")))
      else { tb <- table(as.character(a), as.character(b)); if (min(dim(tb)) < 2) NA else sqrt(suppressWarnings(stats::chisq.test(tb, correct = FALSE)$statistic) / (sum(tb) * (min(dim(tb)) - 1))) } }, 0)
    rows <- vapply(seq_along(pairs), function(i) sprintf("<tr><td>%s × %s</td><td class='num'>%s</td><td>%s</td></tr>", pairs[[i]][1], pairs[[i]][2], ma_fmt(assoc[i]),
      if (is.finite(assoc[i]) && assoc[i] >= .5) Lh("strongly confounded", "強く交絡") else if (is.finite(assoc[i]) && assoc[i] >= .3) Lh("partly confounded", "一部交絡") else "")
      , "")
    div(class = "note", mini(L("Are the moderators confounded? (across cohorts)", "調整変数は交絡していないか（コホート間）")),
      HTML(paste0("<table class='mini-table'><thead><tr><th></th><th>|r| / V</th><th></th></tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")),
      P("If two moderators move together, a subgroup difference cannot be credited to either one.", "2つの調整変数が一緒に動いていると、サブグループの差をどちらの手柄にもできません。", cls = "small muted"))
  })

  # ---- Robustness ----
  output$ma_order_picker <- renderUI({
    m <- stage1()$mods; nums <- m[vapply(m, function(x) is.numeric(stage1()$es[[x]]), TRUE)]
    sel("ma_order", L("Cumulative order", "累積の順序"), c(setNames("data", Lc("as in the file", "ファイルの順")), setNames(nums, nums)), if ("cohort_time" %in% nums) "cohort_time" else if ("year" %in% nums) "year" else "data")
  })
  observe({
    es <- use(); f <- fit(); req(f, nrow(es) >= 3); sc <- stage1()$scale
    eg <- if (meth() != "FE") ma_egger(es$yi, es$vi, meth(), kh()) else ma_egger(es$yi, es$vi, "FE", FALSE)
    session$sendCustomMessage("erl_ma_funnel", list(yi = arr(es$yi, 3), se = arr(sqrt(es$vi), 4), labs = es$cohort, b = scal(f$b[1], 4),
      eb0 = if (is.null(eg)) NA else scal(eg$limit, 4), eb1 = if (is.null(eg)) NA else scal(eg$b, 4),
      xlab = Lc(if (sc == "r") "Fisher's z" else ma_lab(sc)[1], if (sc == "r") "フィッシャーの z" else ma_lab(sc)[2])))
    loo <- ma_loo(es$yi, es$vi, meth(), kh())
    session$sendCustomMessage("erl_ma_loo", list(labs = es$cohort, b = arr(ma_bt(vapply(loo, function(x) x$b[1], 0), sc), 3),
      lo = arr(ma_bt(vapply(loo, function(x) x$ci.lb[1], 0), sc), 3), hi = arr(ma_bt(vapply(loo, function(x) x$ci.ub[1], 0), sc), 3),
      I2 = arr(vapply(loo, `[[`, 0, "I2"), 0), all = scal(ma_bt(f$b[1], sc), 3), alo = scal(ma_bt(f$ci.lb[1], sc), 3), ahi = scal(ma_bt(f$ci.ub[1], sc), 3),
      xlab = Lc(ma_lab(sc)[1], ma_lab(sc)[2])))
    o <- input$ma_order %||% "data"; ordv <- if (o != "data" && o %in% names(es)) es[[o]] else seq_len(nrow(es))
    oo <- order(ordv); cu <- ma_cumul(es$yi, es$vi, ordv, meth(), kh())
    ok <- !vapply(cu, is.null, TRUE)
    session$sendCustomMessage("erl_ma_cum", list(labs = es$cohort[oo][ok], b = arr(ma_bt(vapply(cu[ok], function(x) x$b[1], 0), sc), 3),
      lo = arr(ma_bt(vapply(cu[ok], function(x) x$ci.lb[1], 0), sc), 3), hi = arr(ma_bt(vapply(cu[ok], function(x) x$ci.ub[1], 0), sc), 3),
      k = vapply(cu[ok], `[[`, 0, "k"), xlab = Lc(ma_lab(sc)[1], ma_lab(sc)[2])))
  })
  output$ma_egger_txt <- renderUI({
    es <- use(); req(nrow(es) >= 3)
    eg <- ma_egger(es$yi, es$vi, if (meth() == "FE") "FE" else meth(), kh()); if (is.null(eg)) return(NULL)
    loo <- ma_loo(es$yi, es$vi, meth(), kh()); bs <- vapply(loo, function(x) x$b[1], 0); sc <- stage1()$scale
    rng <- ma_bt(range(bs), sc)
    tiles_html(list(c(Lh("Egger's test", "Egger 検定"), sprintf("%s = %.2f", if (kh()) "t" else "z", eg$stat), p_txt(eg$p)),
                    c(Lh("Leave-one-out range", "1つ抜きの範囲"), sprintf("%s to %s", ma_fmt_signed(rng[1]), ma_fmt_signed(rng[2])),
                      Lh(sprintf("most influential: %s", es$cohort[which.max(abs(bs - fit()$b[1]))]), sprintf("最も影響が大きい：%s", es$cohort[which.max(abs(bs - fit()$b[1]))])))))
  })
  output$ma_sens <- renderUI({
    es <- use(); req(nrow(es) >= 3); sc <- stage1()$scale
    combos <- list(c("FE", FALSE), c("DL", FALSE), c("DL", TRUE), c("REML", FALSE), c("REML", TRUE))
    nm <- c(Lh("Common effect", "共通効果"), "DL", "DL + KH", "REML", "REML + KH")
    rows <- vapply(seq_along(combos), function(i) { f <- ma_fit(es$yi, es$vi, method = combos[[i]][1], knha = as.logical(combos[[i]][2]))
      sprintf("<tr%s><td>%s</td><td class='num'>%s</td><td class='num'>[%s, %s]</td><td class='num'>%s</td></tr>",
              if (combos[[i]][1] == meth() && as.logical(combos[[i]][2]) == kh()) " class='hl'" else "", nm[i], ma_fmt_signed(ma_bt(f$b[1], sc)),
              ma_fmt_signed(ma_bt(f$ci.lb[1], sc)), ma_fmt_signed(ma_bt(f$ci.ub[1], sc)), ma_fmt(f$tau2, 4)) }, "")
    div(class = "note", mini(L("Do the modelling choices matter?", "モデルの選び方で結果は変わるか")),
      HTML(paste0("<table class='mini-table'><thead><tr><th></th><th>", Lh("estimate", "推定値"), "</th><th>95% CI</th><th>τ²</th></tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")),
      P("The point estimate rarely moves; the width of the CI does. Knapp–Hartung widens it honestly when there are few cohorts.",
        "点推定値はほとんど動きませんが、CI の幅は変わります。コホートが少ないとき、Knapp–Hartung は CI を正直に広げます。", cls = "small muted"))
  })

  # ---- Write-up ----
  report <- reactive({
    s <- stage1(); f <- fit(); es <- use(); req(f); sc <- s$scale; l <- lang()
    bt <- function(x) ma_fmt_signed(ma_bt(x, sc)); q <- f$qp; tk <- input$ma_tips %||% character(0)
    ex <- excl(); eg <- ma_egger(es$yi, es$vi, if (meth() == "FE") "FE" else meth(), kh())
    mf <- tryCatch(mod_fit(), error = function(e) NULL); md <- tryCatch(mod_data(), error = function(e) NULL)
    est <- if (sc == "r") "r" else "g"
    en <- c("## Method",
      sprintf("We meta-analysed %d cohorts (N = %s) of %s. %s",
              f$k, fint(sum(es$n, na.rm = TRUE)), if (s$type == "change") sprintf("the change in %s from %s to %s", input$ma_c_v, input$ma_wa, input$ma_wb) else sprintf("the correlation between %s and %s", s$xl[1], s$xl[2]),
              if (s$type == "cor") "Each cohort's r was converted to Fisher's z (sampling variance 1/(n − 3)), pooled, and back-transformed to r." else if (s$type == "change") "Each cohort's effect was the standardized mean change (raw-score standardization, small-sample corrected)." else ""),
      if (length(ex)) sprintf("Excluded cohorts: %s.", paste(ex, collapse = ", ")) else "All cohorts were included.",
      if (isTRUE(s$checks$within_n > 0)) sprintf("%d duplicate record(s) (same student, cohort and wave: %s) were removed, keeping the first.", s$checks$within_n, paste(s$checks$within, collapse = ", ")) else NULL,
      if (length(s$checks$dropped)) sprintf("Cohort(s) without usable data for this analysis: %s.", paste(s$checks$dropped, collapse = ", ")) else NULL,
      if (isTRUE(s$checks$disatt)) "Correlations were corrected for unreliability (r / √(αX·αY), Hunter & Schmidt) as a sensitivity analysis; Cronbach's α was computed per cohort." else if ("alpha_x" %in% names(s$es)) sprintf("Cronbach's α ranged from %.2f to %.2f for X and %.2f to %.2f for Y across cohorts.", min(s$es$alpha_x, na.rm = TRUE), max(s$es$alpha_x, na.rm = TRUE), min(s$es$alpha_y, na.rm = TRUE), max(s$es$alpha_y, na.rm = TRUE)) else NULL,
      if (length(s$checks$double)) sprintf("%d students appeared in more than one cohort; %s.", length(s$checks$double), if (isTRUE(input$ma_drop_dbl)) "only their first cohort was kept" else "[decide: keep first record only, or report a sensitivity analysis]") else NULL,
      sprintf("We fitted a %s model%s and estimated τ² with %s, with a Q-profile confidence interval. We report Q, I², τ and the 95%% prediction interval.",
              if (meth() == "FE") "common-effect" else "random-effects", if (kh()) " with the Knapp–Hartung adjustment" else "", switch(meth(), REML = "restricted maximum likelihood", DL = "the DerSimonian–Laird estimator", FE = "none (τ² = 0)")),
      if (!is.null(md) && !is.null(mf)) sprintf("Moderators (%s) were tested by %s meta-regression; a permutation test (1,000 iterations) guarded against spurious findings with few cohorts.",
                                                paste(c(md$m, md$more), collapse = ", "), if (meth() == "FE") "fixed-effects" else "mixed-effects") else NULL,
      "Robustness was checked with a funnel plot and Egger's regression test, leave-one-out analysis and a cumulative meta-analysis. Analyses used the Seeing Research Design meta-analysis tab and were reproduced in R with metafor (Viechtbauer, 2010).",
      "", "## Results",
      sprintf("The pooled estimate was %s = %s, 95%% CI [%s, %s]%s.", est, bt(f$b[1]), bt(f$ci.lb[1]), bt(f$ci.ub[1]),
              if (meth() != "FE") sprintf(", with a 95%% prediction interval of %s to %s", bt(f$pi.lb), bt(f$pi.ub)) else ""),
      sprintf("Heterogeneity: Q(%d) = %.2f, %s; τ² = %.4f%s; τ = %.3f; I² = %.1f%%%s.", f$QEdf, f$QE, p_txt(f$QEp), f$tau2,
              if (!is.null(q)) sprintf(" (95%% CI [%.4f, %.4f])", q$tau2[1], q$tau2[2]) else "", f$tau, f$I2, if (!is.null(q)) sprintf(" (95%% CI [%.1f%%, %.1f%%])", q$I2[1], q$I2[2]) else ""),
      if (!is.null(mf)) sprintf("For %s, %s = %.2f, %s; residual τ² = %.4f.", md$m, if (kh()) sprintf("F(%d, %d)", mf$QMdf[1], mf$QEdf) else sprintf("QM(%d)", mf$QMdf[1]), mf$QM, p_txt(mf$QMp), mf$tau2) else NULL,
      if (!is.null(perm())) sprintf("Permutation test: p = %s.", fmt_p(perm()$p)) else NULL,
      if (!is.null(eg)) sprintf("Egger's test: %s = %.2f, %s.", if (kh()) "t" else "z", eg$stat, p_txt(eg$p)) else NULL)
    ja <- c("## 方法",
      sprintf("%d コホート（N = %s）の%sをメタ分析した。%s", f$k, fint(sum(es$n, na.rm = TRUE)),
              if (s$type == "change") sprintf("%s の %s から %s への変化", input$ma_c_v, input$ma_wa, input$ma_wb) else sprintf("%s と %s の相関", s$xl[1], s$xl[2]),
              if (s$type == "cor") "各コホートの r をフィッシャーの z に変換し（標本誤差の分散 1/(n − 3)）、統合したのち r に戻した。" else if (s$type == "change") "各コホートの効果量は標準化平均変化（素点による標準化、小標本補正あり）とした。" else ""),
      if (length(ex)) sprintf("除外したコホート：%s。", paste(ex, collapse = "、")) else "すべてのコホートを含めた。",
      if (isTRUE(s$checks$within_n > 0)) sprintf("重複記録 %d 件（同じ学生・コホート・時点：%s）を除き、最初の記録を残した。", s$checks$within_n, paste(s$checks$within, collapse = "、")) else NULL,
      if (length(s$checks$dropped)) sprintf("この分析で使えるデータがなかったコホート：%s。", paste(s$checks$dropped, collapse = "、")) else NULL,
      if (isTRUE(s$checks$disatt)) "感度分析として、相関を信頼性で修正した（r / √(αX·αY)、Hunter & Schmidt）。Cronbach の α はコホートごとに算出した。" else if ("alpha_x" %in% names(s$es)) sprintf("コホート間の Cronbach の α は、X で %.2f〜%.2f、Y で %.2f〜%.2f であった。", min(s$es$alpha_x, na.rm = TRUE), max(s$es$alpha_x, na.rm = TRUE), min(s$es$alpha_y, na.rm = TRUE), max(s$es$alpha_y, na.rm = TRUE)) else NULL,
      if (length(s$checks$double)) sprintf("%d 名の学生が複数のコホートに含まれていた。%s。", length(s$checks$double), if (isTRUE(input$ma_drop_dbl)) "各学生の最初のコホートのみを残した" else "［要決定：最初の記録のみを残すか、感度分析を報告する］") else NULL,
      sprintf("%sモデル%sを当てはめ、τ² は%sで推定し、Q プロファイル法の信頼区間を求めた。Q、I²、τ、95%% 予測区間を報告する。",
              if (meth() == "FE") "共通効果" else "変量効果", if (kh()) "（Knapp–Hartung 調整）" else "", switch(meth(), REML = "制限付き最尤法（REML）", DL = "DerSimonian–Laird 法", FE = "推定せず（τ² = 0）")),
      if (!is.null(md) && !is.null(mf)) sprintf("調整変数（%s）はメタ回帰で検定し、コホートが少ないことによる偶然の発見を避けるため並べ替え検定（1,000 回）も行った。", paste(c(md$m, md$more), collapse = "、")) else NULL,
      "頑健性は、ファネルプロットと Egger の回帰検定、1つ抜き分析、累積メタ分析で確認した。分析には Seeing Research Design のメタ分析タブを用い、R の metafor（Viechtbauer, 2010）で再現した。",
      "", "## 結果",
      sprintf("統合推定値は %s = %s、95%% CI [%s, %s] であった%s。", est, bt(f$b[1]), bt(f$ci.lb[1]), bt(f$ci.ub[1]),
              if (meth() != "FE") sprintf("（95%% 予測区間 %s〜%s）", bt(f$pi.lb), bt(f$pi.ub)) else ""),
      sprintf("異質性：Q(%d) = %.2f、%s；τ² = %.4f%s；τ = %.3f；I² = %.1f%%%s。", f$QEdf, f$QE, p_txt(f$QEp), f$tau2,
              if (!is.null(q)) sprintf("（95%% CI [%.4f, %.4f]）", q$tau2[1], q$tau2[2]) else "", f$tau, f$I2, if (!is.null(q)) sprintf("（95%% CI [%.1f%%, %.1f%%]）", q$I2[1], q$I2[2]) else ""),
      if (!is.null(mf)) sprintf("%s について、%s = %.2f、%s；残差 τ² = %.4f。", md$m, if (kh()) sprintf("F(%d, %d)", mf$QMdf[1], mf$QEdf) else sprintf("QM(%d)", mf$QMdf[1]), mf$QM, p_txt(mf$QMp), mf$tau2) else NULL,
      if (!is.null(perm())) sprintf("並べ替え検定：p = %s。", fmt_p(perm()$p)) else NULL,
      if (!is.null(eg)) sprintf("Egger 検定：%s = %.2f、%s。", if (kh()) "t" else "z", eg$stat, p_txt(eg$p)) else NULL)
    todo <- MA_TIPS[!vapply(MA_TIPS, `[[`, "", "k") %in% tk]
    td_en <- if (length(todo)) c("", "## Still to do", paste0("- ", vapply(todo, `[[`, "", "en"))) else character(0)
    td_ja <- if (length(todo)) c("", "## まだやること", paste0("- ", vapply(todo, `[[`, "", "ja"))) else character(0)
    paste(if (l == "en") c(en, td_en) else if (l == "ja") c(ja, td_ja) else c(en, "", ja, td_en, td_ja), collapse = "\n")
  })
  output$ma_report <- renderUI(tags$pre(class = "ma-draft", report()))
  output$ma_dl_md <- downloadHandler(filename = function() "meta_analysis_draft.md", content = function(file) writeLines(report(), file, useBytes = TRUE))
  output$ma_dl_r <- downloadHandler(filename = function() "meta_analysis.R", content = function(file) {
    s <- stage1(); md <- tryCatch(mod_data(), error = function(e) NULL)
    tst <- if (kh()) "\"knha\"" else "\"z\""; mth <- sprintf("\"%s\"", meth())
    tf <- if (s$scale == "r") ", transf = transf.ztor" else ""
    rawpart <- if (s$type == "cor") c(
      "# ---- Stage 1 from the student-level file --------------------------------",
      "# raw <- read.csv(\"your_consolidated_file.csv\")",
      sprintf("# raw <- subset(raw, %s == \"%s\")          # one wave only", input$ma_c_wave %||% "wave", input$ma_w1 %||% "pre"),
      sprintf("# d <- do.call(rbind, lapply(split(raw, raw$%s), function(s) data.frame(cohort = s$%s[1], ri = cor(s$%s, s$%s, use = \"complete.obs\"), ni = sum(complete.cases(s$%s, s$%s)))))",
              input$ma_c_cohort, input$ma_c_cohort, input$ma_c_x, input$ma_c_y, input$ma_c_x, input$ma_c_y),
      "# d <- escalc(\"ZCOR\", ri = ri, ni = ni, data = d)") else character(0)
    writeLines(c("# Meta-analysis script generated by Seeing Research Design (matches the tab's settings)",
      "library(metafor)", "", rawpart, "",
      "d <- read.csv(\"cohort_effect_sizes.csv\")   # downloaded from tab 1 (yi, vi, moderators)",
      if (length(excl())) sprintf("d <- subset(d, !cohort %%in%% c(%s))", paste(sprintf("\"%s\"", excl()), collapse = ", ")) else NULL,
      sprintf("res <- rma(yi, vi, data = d, method = %s, test = %s, slab = cohort)", mth, tst),
      "res; confint(res)                              # Q, I², H², tau² with Q-profile CIs",
      sprintf("predict(res%s)                         # pooled estimate and prediction interval", tf),
      sprintf("forest(res%s, header = TRUE)", tf),
      if (!is.null(md)) c(sprintf("mod <- rma(yi, vi, mods = ~ %s, data = d, method = %s, test = %s)", paste(c(md$m, md$more), collapse = " + "), mth, tst),
                          "mod; permutest(mod, iter = 1000, seed = 1)") else NULL,
      "funnel(res); regtest(res)                      # funnel plot and Egger's test",
      sprintf("leave1out(res%s)", tf),
      if (!is.null(input$ma_order) && input$ma_order != "data") sprintf("forest(cumul(res, order = d$%s)%s)", input$ma_order, tf) else "forest(cumul(res))",
      "",
      "# ---- One-stage alternative with all students (students within cohorts) ----",
      "# library(lme4); raw$zx <- scale(raw$X); raw$zy <- scale(raw$Y)",
      "# summary(lmer(zy ~ zx + (1 + zx | cohort), data = raw))   # random slope = between-cohort spread of the link"), file)
  })
}
