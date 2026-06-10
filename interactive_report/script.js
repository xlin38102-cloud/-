(function () {
  const data = window.REPORT_DATA || {};
  const colors = {
    teal: "#16736f",
    blue: "#2f6f9f",
    gold: "#c78a2c",
    coral: "#d56b4d",
    green: "#3f8f72",
    pale: "#eef6f6",
    ink: "#102326",
    muted: "#5f6f73",
    line: "#d8e3e4"
  };
  const classColors = {
    "主动健康管理型": colors.green,
    "预约服务主导型": colors.blue,
    "医疗服务利用型": colors.gold,
    "风险评估偏好型": colors.coral,
    "注册未使用者": colors.teal
  };
  const featureLabels = ["风险评估", "健康记录", "预约服务", "医疗服务", "科普服务"];
  const featureCols = {
    "风险评估": "风险评估使用率",
    "健康记录": "健康记录使用率",
    "预约服务": "预约服务使用率",
    "医疗服务": "医疗服务使用率",
    "科普服务": "科普服务使用率"
  };
  const downloadFiles = [
    ["论文版_表1_LCA模型拟合指标.xlsx", "LCA 模型拟合指标"],
    ["论文版_表2_LCA四类潜在画像特征.xlsx", "四类潜在画像特征"],
    ["论文版_表3_最终人群画像概览.xlsx", "最终人群画像概览"],
    ["论文版_表4_LCA四类潜在类别行为特征比较.docx", "类别行为特征比较"],
    ["LCA版_结果3_LCA类别条件概率_命名依据.xlsx", "类别条件概率与命名依据"],
    ["论文版_图1_LCA四类画像功能板块使用热力图.png", "论文版功能热力图"],
    ["LCA版_图2_LCA类别功能板块使用概率热力图.png", "LCA 条件概率热力图"],
    ["健康云_APP用户画像分析_LCA正式精简版_完整可跑代码.R", "主分析 R 脚本"],
    ["LCA结果后处理_主动健康管理型改名_论文版输出.R", "论文版后处理 R 脚本"]
  ];

  const $ = (selector) => document.querySelector(selector);
  const svgNS = "http://www.w3.org/2000/svg";
  const tooltip = $("#tooltip");

  function fmtNumber(value) {
    if (value === null || value === undefined || value === "") return "-";
    return Number(value).toLocaleString("zh-CN");
  }

  function fmtPct(value) {
    if (value === null || value === undefined || value === "") return "-";
    return `${Number(value).toFixed(2)}%`;
  }

  function makeSvg(width, height) {
    const svg = document.createElementNS(svgNS, "svg");
    svg.setAttribute("viewBox", `0 0 ${width} ${height}`);
    svg.setAttribute("aria-hidden", "true");
    return svg;
  }

  function addEl(parent, tag, attrs = {}, text = "") {
    const el = document.createElementNS(svgNS, tag);
    Object.entries(attrs).forEach(([key, value]) => el.setAttribute(key, value));
    if (text !== "") el.textContent = text;
    parent.appendChild(el);
    return el;
  }

  function showTip(event, html) {
    tooltip.innerHTML = html;
    tooltip.style.display = "block";
    tooltip.style.left = `${event.clientX + 12}px`;
    tooltip.style.top = `${event.clientY + 12}px`;
  }

  function hideTip() {
    tooltip.style.display = "none";
  }

  function attachTip(el, getHtml) {
    el.addEventListener("mousemove", (event) => showTip(event, getHtml()));
    el.addEventListener("mouseleave", hideTip);
  }

  function renderHome() {
    const summary = data.sample_flow.summary;
    $("#metric-total").textContent = fmtNumber(summary.totalUsers);
    $("#metric-core").textContent = fmtNumber(summary.coreUsers);
    $("#metric-core-pct").textContent = `${fmtPct(summary.coreUserPercent)}，进入 LCA`;
    $("#metric-unused").textContent = fmtNumber(summary.registeredUnused);
    $("#metric-unused-pct").textContent = `${fmtPct(summary.registeredUnusedPercent)}，五大核心功能未使用`;
  }

  function renderFlow() {
    const flow = $("#sample-flow");
    flow.textContent = "";
    data.sample_flow.records.forEach((item) => {
      const node = document.createElement("article");
      node.className = "flow-node";
      const label = document.createElement("span");
      label.textContent = item.step;
      const n = document.createElement("strong");
      n.textContent = fmtNumber(item.n);
      const percent = document.createElement("em");
      percent.textContent = fmtPct(item.percent);
      const note = document.createElement("span");
      note.textContent = item.note;
      node.append(label, n, percent, note);
      flow.appendChild(node);
    });
    $("#sample-note").textContent = data.sample_flow.rawDataNote;
  }

  function drawGroupedBar(container, records, labels, series, options = {}) {
    const width = 860;
    const height = options.height || 360;
    const margin = { top: 34, right: 24, bottom: 72, left: 58 };
    const plotW = width - margin.left - margin.right;
    const plotH = height - margin.top - margin.bottom;
    const maxValue = options.maxValue || Math.max(...records.flatMap((d) => series.map((s) => Number(d[s.key]) || 0)), 100);
    const yMax = Math.ceil(maxValue / 10) * 10;
    const svg = makeSvg(width, height);

    for (let i = 0; i <= 5; i += 1) {
      const y = margin.top + plotH - (i / 5) * plotH;
      const val = (yMax / 5) * i;
      addEl(svg, "line", { x1: margin.left, y1: y, x2: width - margin.right, y2: y, stroke: colors.line, "stroke-width": 1 });
      addEl(svg, "text", { x: margin.left - 10, y: y + 4, "text-anchor": "end", class: "axis-label" }, String(Math.round(val)));
    }

    const groupW = plotW / records.length;
    const barW = Math.min(28, (groupW - 24) / series.length);
    records.forEach((d, i) => {
      const center = margin.left + groupW * i + groupW / 2;
      addEl(svg, "text", { x: center, y: height - 34, "text-anchor": "middle", class: "axis-label" }, labels(d));
      series.forEach((s, j) => {
        const value = Number(d[s.key]) || 0;
        const barH = (value / yMax) * plotH;
        const x = center - (barW * series.length) / 2 + j * barW + j * 4;
        const y = margin.top + plotH - barH;
        const rect = addEl(svg, "rect", { x, y, width: barW, height: barH, fill: s.color, rx: 3 });
        attachTip(rect, () => `<strong>${labels(d)}</strong><br>${s.name}: ${fmtPct(value)}`);
        addEl(svg, "text", { x: x + barW / 2, y: y - 6, "text-anchor": "middle", class: "muted-label" }, value.toFixed(1));
      });
    });

    series.forEach((s, i) => {
      const x = margin.left + i * 148;
      addEl(svg, "rect", { x, y: 10, width: 12, height: 12, fill: s.color, rx: 2 });
      addEl(svg, "text", { x: x + 18, y: 20, class: "axis-label" }, s.name);
    });

    container.textContent = "";
    container.appendChild(svg);
  }

  function renderOverallUsage() {
    drawGroupedBar(
      $("#overall-usage-chart"),
      data.overall_usage.records,
      (d) => d.feature,
      [
        { key: "fullSamplePercent", name: "分析总体", color: colors.teal },
        { key: "coreUsersPercent", name: "核心功能使用者", color: colors.blue }
      ],
      { maxValue: 100 }
    );
  }

  function drawFitChart() {
    const records = data.model_fit.records;
    const width = 820;
    const height = 360;
    const margin = { top: 30, right: 24, bottom: 62, left: 76 };
    const plotW = width - margin.left - margin.right;
    const plotH = height - margin.top - margin.bottom;
    const keys = [
      { key: "AIC", color: colors.teal },
      { key: "BIC", color: colors.blue },
      { key: "aBIC", color: colors.coral }
    ];
    const values = records.flatMap((d) => keys.map((k) => Number(d[k.key])));
    const min = Math.floor(Math.min(...values) / 1000) * 1000;
    const max = Math.ceil(Math.max(...values) / 1000) * 1000;
    const svg = makeSvg(width, height);

    for (let i = 0; i <= 4; i += 1) {
      const y = margin.top + plotH - (i / 4) * plotH;
      const val = min + ((max - min) / 4) * i;
      addEl(svg, "line", { x1: margin.left, y1: y, x2: width - margin.right, y2: y, stroke: colors.line });
      addEl(svg, "text", { x: margin.left - 10, y: y + 4, "text-anchor": "end", class: "axis-label" }, Math.round(val).toLocaleString("zh-CN"));
    }

    const xFor = (index) => margin.left + (records.length === 1 ? plotW / 2 : (plotW / (records.length - 1)) * index);
    const yFor = (value) => margin.top + plotH - ((value - min) / (max - min)) * plotH;

    records.forEach((d, i) => {
      const x = xFor(i);
      addEl(svg, "text", { x, y: height - 30, "text-anchor": "middle", class: "axis-label" }, `${d["类别数"]} 类`);
    });

    keys.forEach((series, idx) => {
      const points = records.map((d, i) => `${xFor(i)},${yFor(Number(d[series.key]))}`).join(" ");
      addEl(svg, "polyline", { points, fill: "none", stroke: series.color, "stroke-width": 3, "stroke-linejoin": "round" });
      records.forEach((d, i) => {
        const x = xFor(i);
        const y = yFor(Number(d[series.key]));
        const circle = addEl(svg, "circle", { cx: x, cy: y, r: 5, fill: "#fff", stroke: series.color, "stroke-width": 3 });
        attachTip(circle, () => `<strong>${d["类别数"]} 类模型</strong><br>${series.key}: ${Number(d[series.key]).toLocaleString("zh-CN")}<br>Entropy: ${d.Entropy}`);
      });
      const lx = margin.left + idx * 120;
      addEl(svg, "rect", { x: lx, y: 10, width: 12, height: 12, fill: series.color, rx: 2 });
      addEl(svg, "text", { x: lx + 18, y: 20, class: "axis-label" }, series.key);
    });

    $("#fit-chart").textContent = "";
    $("#fit-chart").appendChild(svg);
    $("#model-note").textContent = data.model_fit.note;
  }

  function renderTable(selector, columns, records) {
    const table = $(selector);
    table.textContent = "";
    const thead = document.createElement("thead");
    const tr = document.createElement("tr");
    columns.forEach((col) => {
      const th = document.createElement("th");
      th.textContent = col.label;
      tr.appendChild(th);
    });
    thead.appendChild(tr);
    const tbody = document.createElement("tbody");
    records.forEach((row) => {
      const bodyRow = document.createElement("tr");
      columns.forEach((col) => {
        const td = document.createElement("td");
        const raw = typeof col.value === "function" ? col.value(row) : row[col.key];
        td.textContent = raw === null || raw === undefined || raw === "" ? "-" : raw;
        bodyRow.appendChild(td);
      });
      tbody.appendChild(bodyRow);
    });
    table.append(thead, tbody);
  }

  function renderFitTable() {
    renderTable("#fit-table", [
      { label: "类别数", key: "类别数" },
      { label: "AIC", value: (d) => Math.round(d.AIC).toLocaleString("zh-CN") },
      { label: "BIC", value: (d) => Math.round(d.BIC).toLocaleString("zh-CN") },
      { label: "aBIC", value: (d) => Math.round(d.aBIC).toLocaleString("zh-CN") },
      { label: "Entropy", key: "Entropy" },
      { label: "最小类别比例", value: (d) => fmtPct(d["最小类别比例"]) },
      { label: "最大类别比例", value: (d) => fmtPct(d["最大类别比例"]) },
      { label: "推荐", key: "是否推荐" }
    ], data.model_fit.records);
  }

  function strongestFeature(row) {
    const pairs = Object.entries(featureCols).map(([label, key]) => [label, Number(row[key]) || 0]);
    pairs.sort((a, b) => b[1] - a[1]);
    if (pairs[0][1] === 0) return "未使用五大核心功能";
    return `${pairs[0][0]} ${fmtPct(pairs[0][1])}`;
  }

  function renderProfiles() {
    const grid = $("#profile-cards");
    grid.textContent = "";
    data.profile_overview.records.forEach((row) => {
      const card = document.createElement("article");
      card.className = "profile-card";
      const h3 = document.createElement("h3");
      h3.textContent = row.final_group;
      const n = document.createElement("div");
      n.className = "profile-n";
      n.textContent = fmtNumber(row.N);
      const dl = document.createElement("dl");
      [
        ["总体占比", fmtPct(row["占全部人口学完整用户比例"])],
        ["核心特征", strongestFeature(row)],
        ["功能广度中位数", row["5大功能板块多样性_中位数"]],
        ["登录记录率", fmtPct(row["登录记录率"])],
        ["评价反馈参与率", fmtPct(row["评价反馈参与率"])]
      ].forEach(([label, value]) => {
        const wrap = document.createElement("div");
        const dt = document.createElement("dt");
        const dd = document.createElement("dd");
        dt.textContent = label;
        dd.textContent = value;
        wrap.append(dt, dd);
        dl.appendChild(wrap);
      });
      card.append(h3, n, dl);
      grid.appendChild(card);
    });
  }

  function heatColor(value) {
    const v = Math.max(0, Math.min(100, Number(value) || 0)) / 100;
    const r = Math.round(236 - v * 88);
    const g = Math.round(246 - v * 112);
    const b = Math.round(246 - v * 120);
    return `rgb(${r}, ${g}, ${b})`;
  }

  function drawHeatmap() {
    const records = data.conditional_probabilities.records;
    const width = 780;
    const height = 350;
    const margin = { top: 46, right: 24, bottom: 22, left: 128 };
    const cellW = (width - margin.left - margin.right) / featureLabels.length;
    const cellH = (height - margin.top - margin.bottom) / records.length;
    const svg = makeSvg(width, height);

    featureLabels.forEach((feature, i) => {
      addEl(svg, "text", {
        x: margin.left + i * cellW + cellW / 2,
        y: 24,
        "text-anchor": "middle",
        class: "axis-label"
      }, feature);
    });

    records.forEach((row, r) => {
      addEl(svg, "text", {
        x: margin.left - 12,
        y: margin.top + r * cellH + cellH / 2 + 5,
        "text-anchor": "end",
        class: "axis-label"
      }, row.lca_class);
      featureLabels.forEach((feature, c) => {
        const value = Number(row[feature]) || 0;
        const rect = addEl(svg, "rect", {
          x: margin.left + c * cellW,
          y: margin.top + r * cellH,
          width: cellW - 4,
          height: cellH - 4,
          fill: heatColor(value),
          rx: 4
        });
        attachTip(rect, () => `<strong>${row.lca_class}</strong><br>${feature}: ${fmtPct(value)}<br>原始类别: ${row.lca_class_raw}`);
        addEl(svg, "text", {
          x: margin.left + c * cellW + cellW / 2,
          y: margin.top + r * cellH + cellH / 2 + 5,
          "text-anchor": "middle",
          class: value > 65 ? "chart-label" : "axis-label"
        }, value.toFixed(1));
      });
    });

    $("#heatmap-chart").textContent = "";
    $("#heatmap-chart").appendChild(svg);
  }

  function drawRadar(className) {
    const row = data.conditional_probabilities.records.find((item) => item.lca_class === className);
    const width = 440;
    const height = 360;
    const cx = width / 2;
    const cy = 178;
    const maxR = 118;
    const svg = makeSvg(width, height);
    const angleFor = (i) => -Math.PI / 2 + (Math.PI * 2 * i) / featureLabels.length;
    const point = (radius, i) => {
      const angle = angleFor(i);
      return [cx + Math.cos(angle) * radius, cy + Math.sin(angle) * radius];
    };

    [0.25, 0.5, 0.75, 1].forEach((scale) => {
      const points = featureLabels.map((_, i) => point(maxR * scale, i).join(",")).join(" ");
      addEl(svg, "polygon", { points, fill: "none", stroke: colors.line, "stroke-width": 1 });
    });

    featureLabels.forEach((feature, i) => {
      const [x, y] = point(maxR, i);
      const [tx, ty] = point(maxR + 28, i);
      addEl(svg, "line", { x1: cx, y1: cy, x2: x, y2: y, stroke: colors.line });
      addEl(svg, "text", {
        x: tx,
        y: ty + 4,
        "text-anchor": tx < cx - 10 ? "end" : tx > cx + 10 ? "start" : "middle",
        class: "axis-label"
      }, feature);
    });

    const values = featureLabels.map((feature) => Number(row[feature]) || 0);
    const points = values.map((value, i) => point((value / 100) * maxR, i).join(",")).join(" ");
    addEl(svg, "polygon", {
      points,
      fill: `${classColors[className]}33`,
      stroke: classColors[className] || colors.teal,
      "stroke-width": 3
    });
    values.forEach((value, i) => {
      const [x, y] = point((value / 100) * maxR, i);
      const dot = addEl(svg, "circle", { cx: x, cy: y, r: 5, fill: classColors[className] || colors.teal });
      attachTip(dot, () => `<strong>${className}</strong><br>${featureLabels[i]}: ${fmtPct(value)}`);
    });
    addEl(svg, "text", { x: cx, y: 340, "text-anchor": "middle", class: "chart-label" }, className);

    $("#radar-chart").textContent = "";
    $("#radar-chart").appendChild(svg);
  }

  function renderPatterns() {
    const select = $("#radar-select");
    select.textContent = "";
    data.conditional_probabilities.records.forEach((row) => {
      const option = document.createElement("option");
      option.value = row.lca_class;
      option.textContent = row.lca_class;
      select.appendChild(option);
    });
    select.addEventListener("change", () => drawRadar(select.value));
    drawHeatmap();
    drawRadar(select.value);
  }

  function renderBehavior() {
    const records = data.behavior_comparison.records;
    drawGroupedBar(
      $("#behavior-rate-chart"),
      records,
      (d) => d.lca_class.replace("型", ""),
      [
        { key: "loginRate", name: "有登录记录", color: colors.teal },
        { key: "scienceReadingRate", name: "有科普阅读", color: colors.blue },
        { key: "feedbackRate", name: "参与评价", color: colors.coral }
      ],
      { maxValue: 100, height: 380 }
    );

    renderTable("#behavior-table", [
      { label: "类别", key: "lca_class" },
      { label: "功能广度中位数", key: "diversityMedian" },
      { label: "总使用次数中位数", key: "totalUseMedianIQR" },
      { label: "登录次数", key: "loginCountMedianIQR" },
      { label: "登录粘性", key: "stickinessMedianIQR" },
      { label: "科普阅读率", value: (d) => fmtPct(d.scienceReadingRate) },
      { label: "评价反馈率", value: (d) => fmtPct(d.feedbackRate) }
    ], records);
  }

  function renderStrategies() {
    const grid = $("#strategy-list");
    grid.textContent = "";
    data.strategies.records.forEach((row) => {
      const card = document.createElement("article");
      card.className = "strategy-card";
      const title = document.createElement("h3");
      title.textContent = row.group;
      const focus = document.createElement("p");
      focus.textContent = row.focus;
      const list = document.createElement("ul");
      row.actions.forEach((item) => {
        const li = document.createElement("li");
        li.textContent = item;
        list.appendChild(li);
      });
      card.append(title, focus, list);
      grid.appendChild(card);
    });
  }

  function renderDownloads() {
    const grid = $("#download-list");
    grid.textContent = "";
    downloadFiles.forEach(([file, label]) => {
      const card = document.createElement("article");
      card.className = "download-card";
      const strong = document.createElement("strong");
      strong.textContent = label;
      const span = document.createElement("span");
      span.textContent = file;
      const link = document.createElement("a");
      link.href = `data/downloads/${encodeURIComponent(file)}`;
      link.download = file;
      link.textContent = "下载";
      card.append(strong, span, link);
      grid.appendChild(card);
    });
  }

  function renderInventory() {
    renderTable("#inventory-table", [
      { label: "文件类型", key: "type" },
      { label: "识别状态", key: "status" },
      { label: "文件", key: "file" },
      { label: "网页用途", key: "use" }
    ], data.file_inventory.records);
  }

  function init() {
    renderHome();
    renderFlow();
    renderOverallUsage();
    drawFitChart();
    renderFitTable();
    renderProfiles();
    renderPatterns();
    renderBehavior();
    renderStrategies();
    renderDownloads();
    renderInventory();
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
