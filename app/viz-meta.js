/* Seeing Research Design — Meta-analysis tab.
   R (meta.R + meta_engine.R) computes; this file draws. Uses ERL.u from viz.js. */
(function () {
  "use strict";
  const ERL = (window.ERL = window.ERL || {});
  function whenReady(cb) {
    if (window.Shiny && Shiny.addCustomMessageHandler && ERL.u) cb();
    else setTimeout(() => whenReady(cb), 40);
  }

  whenReady(() => {
    const { svgIn, layer, tr, xAxis, T } = ERL.u;
    const last = {};
    const reg = (name, fn) => {
      Shiny.addCustomMessageHandler(name, (m) => { last[name] = m; fn(m); });
      ERL.onLang(name, () => { if (last[name]) fn(last[name]); });
    };
    const f2 = (v) => (v == null || !isFinite(v) ? "—" : d3.format(".2f")(v).replace(/^(-?)0\./, "$1.").replace("-", "−"));
    const fresh = (svg, name) => { svg.select("g." + name).remove(); return svg.append("g").attr("class", name); };
    const axTitle = (g, x, y, txt, anchor) => T(g.append("text").attr("class", "ax-title").attr("x", x).attr("y", y).attr("text-anchor", anchor || "middle"), txt);
    const domainFrom = (vals, scale, pad) => {
      let lo = d3.min(vals.filter(isFinite)), hi = d3.max(vals.filter(isFinite));
      if (lo === undefined) { lo = -1; hi = 1; }
      lo = Math.min(lo, 0); hi = Math.max(hi, 0);
      const p = (hi - lo) * (pad == null ? 0.06 : pad); lo -= p; hi += p;
      if (scale === "r") { lo = Math.max(-1, lo); hi = Math.min(1, hi); }
      return [lo, hi];
    };

    // =================================================================
    // 1. Small multiples: one panel per cohort
    // =================================================================
    reg("erl_ma_multi", (m) => {
      const host = d3.select("#ma-multiples");
      if (m.kind === "none") { host.selectAll("*").remove(); return; }
      const k = m.labs.length, cols = k > 12 ? 5 : 4, rows = Math.ceil(k / cols);
      const pw = 680 / cols, ph = 128, W = 680, H = rows * ph + 6;
      const svg = svgIn("ma-multiples", W, H);
      const g = fresh(svg, "inner");
      const allx = m.pts.flatMap((p) => p.x), ally = m.pts.flatMap((p) => p.y);
      const ex = d3.extent(allx.concat(m.kind === "change" ? ally : [])), ey = d3.extent(m.kind === "change" ? allx.concat(ally) : ally);
      m.labs.forEach((lab, i) => {
        const c = i % cols, r = Math.floor(i / cols);
        const P = g.append("g").attr("transform", `translate(${c * pw + 8},${r * ph + 4})`);
        const iw = pw - 16, ih = ph - 34;
        P.append("rect").attr("width", iw).attr("height", ih).attr("rx", 6).style("fill", "var(--paper)").style("stroke", "var(--rule)");
        const pts = m.pts[i];
        if (m.kind === "cor") {
          const x = d3.scaleLinear().domain(ex).nice().range([6, iw - 6]), y = d3.scaleLinear().domain(ey).nice().range([ih - 6, 6]);
          P.selectAll("circle").data(pts.x.map((v, j) => [v, pts.y[j]])).enter().append("circle")
            .attr("cx", (d) => x(d[0])).attr("cy", (d) => y(d[1])).attr("r", 2.1).style("fill", "var(--treat)").style("opacity", 0.55);
          // least-squares line
          const n = pts.x.length;
          if (n > 3) {
            const mx = d3.mean(pts.x), my = d3.mean(pts.y);
            const sxy = d3.sum(pts.x.map((v, j) => (v - mx) * (pts.y[j] - my))), sxx = d3.sum(pts.x.map((v) => (v - mx) ** 2));
            const b = sxx > 0 ? sxy / sxx : 0, x0 = ex[0], x1 = ex[1];
            P.append("line").attr("x1", x(x0)).attr("x2", x(x1)).attr("y1", y(my + b * (x0 - mx))).attr("y2", y(my + b * (x1 - mx)))
              .style("stroke", "var(--accent)").attr("stroke-width", 1.8);
          }
        } else {
          const y = d3.scaleLinear().domain(ey).nice().range([ih - 6, 6]);
          const xa = 18, xb = iw - 18;
          P.selectAll("line.st").data(pts.x.map((v, j) => [v, pts.y[j]])).enter().append("line").attr("class", "st")
            .attr("x1", xa).attr("x2", xb).attr("y1", (d) => y(d[0])).attr("y2", (d) => y(d[1])).style("stroke", "var(--ctrl)").style("opacity", 0.28);
          const ma = d3.mean(pts.x), mb = d3.mean(pts.y);
          P.append("line").attr("x1", xa).attr("x2", xb).attr("y1", y(ma)).attr("y2", y(mb)).style("stroke", "var(--accent)").attr("stroke-width", 3);
          P.selectAll("circle").data([[xa, ma], [xb, mb]]).enter().append("circle").attr("cx", (d) => d[0]).attr("cy", (d) => y(d[1])).attr("r", 3.5).style("fill", "var(--accent)");
        }
        P.append("text").attr("class", "lbl-mono").attr("x", 2).attr("y", ih + 14).text(lab);
        P.append("text").attr("class", "lbl").attr("x", iw - 2).attr("y", ih + 14).attr("text-anchor", "end")
          .text(m.kind === "cor" ? `r = ${f2(m.r[i])}` : `g = ${f2(m.yi[i])}`);
        P.append("text").attr("class", "muted-lbl").attr("x", iw - 2).attr("y", ih + 26).attr("text-anchor", "end").text(`n = ${m.n[i]}`);
      });
      const cap = g.append("text").attr("class", "muted-lbl").attr("x", W - 4).attr("y", H - 1).attr("text-anchor", "end");
      if (m.kind === "cor") T(cap, `x = ${m.xl} · y = ${m.yl}`, `x = ${m.xl} · y = ${m.yl}`);
      else T(cap, `left = ${m.xl} · right = ${m.yl}`, `左 = ${m.xl} · 右 = ${m.yl}`);
    });

    // =================================================================
    // 2. Forest plot (click a row to leave a cohort out)
    // =================================================================
    reg("erl_ma_forest", (m) => {
      const k = m.labs.length, rh = 22, top = 30, W = 680;
      const bottomRows = 2 + (m.pilo != null && isFinite(m.pilo) ? 0 : 0);
      const H = top + k * rh + bottomRows * 26 + 50;
      const L = 150, R = 150, iw = W - L - R;
      const svg = svgIn("ma-forest", W, H);
      const vals = m.lo.concat(m.hi, [m.blo, m.bhi, m.felo, m.fehi, m.pilo, m.pihi]).filter((v) => v != null && isFinite(v));
      const x = d3.scaleLinear().domain(domainFrom(vals, m.scale)).nice().range([L, L + iw]);
      const g = fresh(svg, "inner");
      // headers
      T(g.append("text").attr("class", "ax-title").attr("x", 4).attr("y", 16), "Cohort", "コホート");
      g.append("text").attr("class", "ax-title").attr("x", L - 10).attr("y", 16).attr("text-anchor", "end").text("n");
      T(g.append("text").attr("class", "ax-title").attr("x", W - 4).attr("y", 16).attr("text-anchor", "end"), "estimate [95% CI]   weight", "推定値 [95% CI]   重み");
      const yb = top + k * rh + 8;
      g.append("line").attr("x1", x(0)).attr("x2", x(0)).attr("y1", top - 6).attr("y2", yb + 2 * 26).style("stroke", "var(--ink-2)").style("opacity", 0.5);
      if (isFinite(m.b)) g.append("line").attr("x1", x(m.b)).attr("x2", x(m.b)).attr("y1", top - 6).attr("y2", yb + 2 * 26)
        .style("stroke", "var(--treat)").attr("stroke-dasharray", "3 3").style("opacity", 0.8);
      const maxw = d3.max(m.w.filter(isFinite)) || 1;
      const rowsG = g.append("g");
      m.labs.forEach((lab, i) => {
        const y0 = top + i * rh + rh / 2, inc = m.inc[i];
        const row = rowsG.append("g").attr("class", "ma-row" + (inc ? "" : " excl")).style("cursor", "pointer")
          .on("click", () => Shiny.setInputValue("ma_toggle", { lab: lab, t: Date.now() }, { priority: "event" }));
        row.append("rect").attr("x", 0).attr("y", y0 - rh / 2).attr("width", W).attr("height", rh).attr("class", "ma-row-bg");
        row.append("text").attr("class", "lbl").attr("x", 4).attr("y", y0 + 4).text(lab);
        row.append("text").attr("class", "lbl-mono").attr("x", L - 10).attr("y", y0 + 4).attr("text-anchor", "end").text(m.n[i] == null ? "—" : m.n[i]);
        const lo = Math.max(m.lo[i], x.domain()[0]), hi = Math.min(m.hi[i], x.domain()[1]);
        row.append("line").attr("x1", x(lo)).attr("x2", x(hi)).attr("y1", y0).attr("y2", y0).style("stroke", "var(--ink-2)").attr("stroke-width", 1.4);
        const s = inc && isFinite(m.w[i]) ? 4 + 9 * Math.sqrt(m.w[i] / maxw) : 4;
        row.append("rect").attr("x", x(m.yi[i]) - s / 2).attr("y", y0 - s / 2).attr("width", s).attr("height", s)
          .style("fill", inc ? "var(--treat)" : "var(--paper)").style("stroke", inc ? "var(--treat)" : "var(--ctrl)");
        row.append("text").attr("class", "lbl-mono").attr("x", W - 52).attr("y", y0 + 4).attr("text-anchor", "end").text(`${f2(m.yi[i])} [${f2(m.lo[i])}, ${f2(m.hi[i])}]`);
        const wt = row.append("text").attr("class", "lbl-mono").attr("x", W - 4).attr("y", y0 + 4).attr("text-anchor", "end");
        if (inc && isFinite(m.w[i])) wt.text(d3.format(".1f")(m.w[i]) + "%"); else T(wt, "left out", "除外");
      });
      // pooled rows
      const diamond = (yc, c, lo, hi, fill, stroke) => `M${x(lo)},${yc} L${x(c)},${yc - 7} L${x(hi)},${yc} L${x(c)},${yc + 7} Z`;
      const pr = [{ y: yb + 13, c: m.b, lo: m.blo, hi: m.bhi, lab: m.mshort, fill: "var(--treat)", pi: true },
                  { y: yb + 39, c: m.fe, lo: m.felo, hi: m.fehi, lab: "Common effect ｜ 共通効果", fill: "none" }];
      pr.forEach((p, j) => {
        if (j === 1 && m.scaleModel === "FE") return;
        if (p.pi && m.pilo != null && isFinite(m.pilo)) {
          g.append("line").attr("x1", x(Math.max(m.pilo, x.domain()[0]))).attr("x2", x(Math.min(m.pihi, x.domain()[1]))).attr("y1", p.y).attr("y2", p.y)
            .style("stroke", "var(--accent)").attr("stroke-width", 3).style("opacity", 0.55);
          T(g.append("text").attr("class", "muted-lbl").attr("x", x(Math.min(m.pihi, x.domain()[1])) + 5).attr("y", p.y + 3).attr("text-anchor", "start"), "PI", "予測区間");
        }
        g.append("path").attr("d", diamond(p.y, p.c, p.lo, p.hi)).style("fill", p.fill).style("stroke", j ? "var(--ink-2)" : "var(--treat)").attr("stroke-width", 1.4);
        T(g.append("text").attr("class", j ? "lbl" : "lbl lbl-b").attr("x", 4).attr("y", p.y + 4), p.lab);
        g.append("text").attr("class", "lbl-mono").attr("x", W - 52).attr("y", p.y + 4).attr("text-anchor", "end").style("font-weight", j ? 400 : 600).text(`${f2(p.c)} [${f2(p.lo)}, ${f2(p.hi)}]`);
      });
      const xg = g.append("g").attr("transform", `translate(0,${yb + 56})`);
      xAxis(xg, x, { ticks: 6, fmt: (v) => f2(v) });
      axTitle(g, L + iw / 2, H - 4, m.xlab);
    });

    // =================================================================
    // 2b. Distribution of true effects
    // =================================================================
    reg("erl_ma_true", (m) => {
      const W = 680, H = 190, mg = { t: 16, r: 20, b: 40, l: 20 };
      const svg = svgIn("ma-truedist", W, H), g = fresh(svg, "inner");
      const xs = m.x.concat(m.yi);
      const x = d3.scaleLinear().domain(d3.extent(xs)).nice().range([mg.l, W - mg.r]);
      const ymax = d3.max(m.dens) || 1, base = H - mg.b - 18;
      const y = d3.scaleLinear().domain([0, ymax]).range([base, mg.t]);
      if (!m.fe && isFinite(m.pilo)) g.append("rect").attr("x", x(m.pilo)).attr("width", Math.max(0, x(m.pihi) - x(m.pilo))).attr("y", mg.t).attr("height", base - mg.t)
        .style("fill", "var(--accent-soft)").style("opacity", 0.6);
      if (m.tau0 || m.fe) {
        g.append("line").attr("x1", x(m.mu)).attr("x2", x(m.mu)).attr("y1", base).attr("y2", mg.t + 6).style("stroke", "var(--treat)").attr("stroke-width", 3);
        T(g.append("text").attr("class", "lbl").attr("x", x(m.mu) + 8).attr("y", mg.t + 18),
          m.fe ? "Common-effect model: one true effect for every cohort" : "τ = 0: every cohort is assumed to share one true effect",
          m.fe ? "共通効果モデル：すべてのコホートに1つの真の効果" : "τ = 0：すべてのコホートが1つの真の効果を共有すると推定");
      } else {
        const area = d3.area().x((d, i) => x(m.x[i])).y0(base).y1((d) => y(d)).curve(d3.curveBasis);
        g.append("path").attr("d", area(m.dens)).style("fill", "var(--treat-soft)").style("stroke", "var(--treat)").attr("stroke-width", 2);
        g.append("line").attr("x1", x(m.mu)).attr("x2", x(m.mu)).attr("y1", base).attr("y2", y(ymax)).style("stroke", "var(--treat)").attr("stroke-dasharray", "3 3");
        if (isFinite(m.pilo)) T(g.append("text").attr("class", "muted-lbl").attr("x", x(m.pihi) - 4).attr("y", mg.t + 12).attr("text-anchor", "end"),
          "95% of true cohort effects (prediction interval)", "真のコホート効果の95%（予測区間）");
      }
      const maxw = d3.max(m.w) || 1;
      g.selectAll("circle").data(m.yi).enter().append("circle").attr("cx", (d) => x(d)).attr("cy", base + 10).attr("r", (d, i) => 2.5 + 4 * Math.sqrt(m.w[i] / maxw))
        .style("fill", "var(--ink-2)").style("opacity", 0.45);
      g.append("line").attr("x1", mg.l).attr("x2", W - mg.r).attr("y1", base).attr("y2", base).style("stroke", "var(--rule)");
      xAxis(g.append("g").attr("transform", `translate(0,${H - mg.b + 4})`), x, { ticks: 7, fmt: (v) => f2(v) });
      axTitle(g, W / 2, H - 4, m.xlab);
    });

    // =================================================================
    // 3. Moderators: bubble plot or subgroup plot
    // =================================================================
    reg("erl_ma_mod", (m) => {
      const W = 680, H = 360, mg = { t: 20, r: 24, b: 46, l: 58 };
      const svg = svgIn("ma-mod", W, H), g = fresh(svg, "inner");
      const iw = W - mg.l - mg.r, ih = H - mg.t - mg.b;
      const yv = m.y.concat(m.kind === "cont" ? m.llo.concat(m.lhi) : m.lo.concat(m.hi));
      const y = d3.scaleLinear().domain(d3.extent(yv.concat([0]))).nice().range([mg.t + ih, mg.t]);
      g.append("g").attr("class", "ax").attr("transform", `translate(${mg.l},0)`).call(d3.axisLeft(y).ticks(6).tickFormat(f2).tickSize(-iw))
        .call((a) => { a.select(".domain").remove(); a.selectAll(".tick line").style("stroke", "var(--rule)").attr("stroke-dasharray", "2 3"); });
      g.append("line").attr("x1", mg.l).attr("x2", mg.l + iw).attr("y1", y(0)).attr("y2", y(0)).style("stroke", "var(--ink-2)").style("opacity", 0.5);
      const maxw = d3.max(m.w) || 1, rad = (i) => 4 + 11 * Math.sqrt(m.w[i] / maxw);
      if (m.kind === "cont") {
        const x = d3.scaleLinear().domain(d3.extent(m.x)).nice().range([mg.l, mg.l + iw]);
        g.append("path").attr("d", d3.area().x((d, i) => x(m.lx[i])).y0((d, i) => y(m.llo[i])).y1((d, i) => y(m.lhi[i]))(m.lx)).style("fill", "var(--treat-soft)");
        g.append("path").attr("d", d3.line().x((d, i) => x(m.lx[i])).y((d, i) => y(m.ly[i]))(m.lx)).style("fill", "none").style("stroke", "var(--treat)").attr("stroke-width", 2.5);
        const pts = g.selectAll("g.pt").data(m.x).enter().append("g");
        pts.append("circle").attr("cx", (d) => x(d)).attr("cy", (d, i) => y(m.y[i])).attr("r", (d, i) => rad(i))
          .style("fill", "var(--accent)").style("opacity", 0.45).style("stroke", "var(--accent)");
        pts.append("text").attr("class", "muted-lbl").attr("x", (d, i) => x(d) + rad(i) + 2).attr("y", (d, i) => y(m.y[i]) + 3).text((d, i) => m.labs[i]);
        xAxis(g.append("g").attr("transform", `translate(0,${mg.t + ih})`), x, { ticks: 7, fmt: d3.format("~g") });
        axTitle(g, mg.l + iw / 2, H - 6, m.xlab);
      } else {
        const x = d3.scaleBand().domain(m.groups).range([mg.l, mg.l + iw]).padding(0.35);
        if (isFinite(m.overall)) {
          g.append("line").attr("x1", mg.l).attr("x2", mg.l + iw).attr("y1", y(m.overall)).attr("y2", y(m.overall)).style("stroke", "var(--treat)").attr("stroke-dasharray", "4 3");
          T(g.append("text").attr("class", "muted-lbl").attr("x", mg.l + iw - 2).attr("y", y(m.overall) - 4).attr("text-anchor", "end"), "overall", "全体");
        }
        m.y.forEach((v, i) => {
          const cx = x(m.groups[m.gi[i]]) + x.bandwidth() * (0.18 + 0.64 * ((i * 0.618) % 1));
          g.append("circle").attr("cx", cx).attr("cy", y(v)).attr("r", rad(i)).style("fill", "var(--ctrl)").style("opacity", 0.35);
        });
        m.groups.forEach((gr, j) => {
          const cx = x(gr) + x.bandwidth() / 2;
          g.append("line").attr("x1", cx).attr("x2", cx).attr("y1", y(m.lo[j])).attr("y2", y(m.hi[j])).style("stroke", "var(--accent)").attr("stroke-width", 3);
          g.append("path").attr("d", `M${cx - 9},${y(m.b[j])} L${cx},${y(m.b[j]) - 9} L${cx + 9},${y(m.b[j])} L${cx},${y(m.b[j]) + 9} Z`).style("fill", "var(--accent)");
          g.append("text").attr("class", "lbl-mono").attr("x", cx + 14).attr("y", y(m.b[j]) + 4).text(f2(m.b[j]));
          g.append("text").attr("class", "lbl").attr("x", cx).attr("y", mg.t + ih + 18).attr("text-anchor", "middle").text(gr);
          g.append("text").attr("class", "muted-lbl").attr("x", cx).attr("y", mg.t + ih + 32).attr("text-anchor", "middle").text(`k = ${m.k[j]}`);
        });
      }
      const yt = g.append("text").attr("class", "ax-title").attr("transform", `translate(14,${mg.t + ih / 2}) rotate(-90)`).attr("text-anchor", "middle");
      T(yt, m.ylab || m.xlab);
    });

    // =================================================================
    // 4. Funnel, leave-one-out, cumulative
    // =================================================================
    reg("erl_ma_funnel", (m) => {
      const W = 680, H = 300, mg = { t: 14, r: 24, b: 42, l: 58 };
      const svg = svgIn("ma-funnel", W, H), g = fresh(svg, "inner");
      const iw = W - mg.l - mg.r, ih = H - mg.t - mg.b;
      const smax = (d3.max(m.se) || 0.3) * 1.1;
      const y = d3.scaleLinear().domain([0, smax]).range([mg.t, mg.t + ih]);
      const xr = d3.max(m.yi.map(Math.abs).concat([Math.abs(m.b) + 2.6 * smax]));
      const x = d3.scaleLinear().domain([Math.min(-xr * 0.2, d3.min(m.yi) - .1, m.b - 2.6 * smax), Math.max(xr * 0.2, d3.max(m.yi) + .1, m.b + 2.6 * smax)]).range([mg.l, mg.l + iw]);
      // contours around zero: outside 2.58·SE → p < .01 (darker); 1.96–2.58 → p < .05 (lighter); inside → white
      const cid = "ma-funnel-clip";
      svg.select("defs").remove();
      svg.append("defs").append("clipPath").attr("id", cid).append("rect").attr("x", mg.l).attr("y", mg.t).attr("width", iw).attr("height", ih);
      const cg = g.append("g").attr("clip-path", `url(#${cid})`);
      const tri = (zc) => `M${x(0)},${y(0)} L${x(zc * smax)},${y(smax)} L${x(-zc * smax)},${y(smax)} Z`;
      cg.append("rect").attr("x", mg.l).attr("y", mg.t).attr("width", iw).attr("height", ih).style("fill", "var(--treat)").style("opacity", 0.32);
      cg.append("path").attr("d", tri(2.576)).style("fill", "var(--card)");
      cg.append("path").attr("d", tri(2.576)).style("fill", "var(--treat)").style("opacity", 0.13);
      cg.append("path").attr("d", tri(1.96)).style("fill", "var(--card)");
      // pseudo 95% CI funnel around the pooled estimate
      cg.append("path").attr("d", `M${x(m.b - 1.96 * smax)},${y(smax)} L${x(m.b)},${y(0)} L${x(m.b + 1.96 * smax)},${y(smax)}`)
        .style("fill", "none").style("stroke", "var(--ink-2)").attr("stroke-dasharray", "2 3");
      g.append("line").attr("x1", x(m.b)).attr("x2", x(m.b)).attr("y1", y(0)).attr("y2", y(smax)).style("stroke", "var(--treat)").attr("stroke-width", 1.5);
      if (isFinite(m.eb0)) cg.append("line").attr("x1", x(m.eb0)).attr("y1", y(0)).attr("x2", x(m.eb0 + m.eb1 * smax)).attr("y2", y(smax))
        .style("stroke", "var(--accent)").attr("stroke-dasharray", "6 4").attr("stroke-width", 1.8);
      g.selectAll("circle").data(m.yi).enter().append("circle").attr("cx", (d) => x(d)).attr("cy", (d, i) => y(m.se[i])).attr("r", 5)
        .style("fill", "var(--accent)").style("stroke", "var(--card)").attr("stroke-width", 1.2).append("title").text((d, i) => m.labs[i]);
      g.append("g").attr("class", "ax").attr("transform", `translate(${mg.l},0)`).call(d3.axisLeft(y).ticks(5).tickFormat(d3.format(".2f")));
      xAxis(g.append("g").attr("transform", `translate(0,${mg.t + ih})`), x, { ticks: 7, fmt: (v) => f2(v) });
      axTitle(g, mg.l + iw / 2, H - 4, m.xlab);
      T(g.append("text").attr("class", "ax-title").attr("transform", `translate(14,${mg.t + ih / 2}) rotate(-90)`).attr("text-anchor", "middle"), "standard error", "標準誤差");
    });

    const intervalChart = (id, m, isCum) => {
      const k = m.labs.length, rh = 18, W = 680, top = 10, L = 120, R = 70;
      const H = top + k * rh + 40;
      const svg = svgIn(id, W, H), g = fresh(svg, "inner");
      const vals = m.lo.concat(m.hi, isCum ? [] : [m.alo, m.ahi]);
      const x = d3.scaleLinear().domain(domainFrom(vals, null, 0.08)).nice().range([L, W - R]);
      if (!isCum && isFinite(m.alo)) g.append("rect").attr("x", x(m.alo)).attr("width", x(m.ahi) - x(m.alo)).attr("y", top - 4).attr("height", k * rh + 8).style("fill", "var(--treat-soft)");
      if (!isCum) g.append("line").attr("x1", x(m.all)).attr("x2", x(m.all)).attr("y1", top - 4).attr("y2", top + k * rh + 4).style("stroke", "var(--treat)").attr("stroke-dasharray", "3 3");
      g.append("line").attr("x1", x(0)).attr("x2", x(0)).attr("y1", top - 4).attr("y2", top + k * rh + 4).style("stroke", "var(--ink-2)").style("opacity", 0.4);
      m.labs.forEach((lab, i) => {
        const y0 = top + i * rh + rh / 2;
        const t = g.append("text").attr("class", "lbl").attr("x", 4).attr("y", y0 + 4);
        t.text(isCum ? (i === 0 ? "" : "+ ") + lab : "− " + lab);
        g.append("line").attr("x1", x(m.lo[i])).attr("x2", x(m.hi[i])).attr("y1", y0).attr("y2", y0).style("stroke", "var(--ink-2)");
        g.append("circle").attr("cx", x(m.b[i])).attr("cy", y0).attr("r", 4).style("fill", isCum ? "var(--violet)" : "var(--accent)");
        g.append("text").attr("class", "lbl-mono").attr("x", W - 4).attr("y", y0 + 4).attr("text-anchor", "end").text(isCum ? `k = ${m.k[i]}` : `I² ${Math.round(m.I2[i])}%`);
      });
      xAxis(g.append("g").attr("transform", `translate(0,${top + k * rh + 8})`), x, { ticks: 6, fmt: (v) => f2(v) });
      axTitle(g, (L + W - R) / 2, H - 2, m.xlab);
    };
    reg("erl_ma_loo", (m) => intervalChart("ma-loo", m, false));
    reg("erl_ma_cum", (m) => {
      // cumulative: first entry is the 2-cohort estimate; label rows with the cohort just added
      intervalChart("ma-cum", m, true);
    });
  });
})();
