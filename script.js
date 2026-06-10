const FEATURES = [
  { key: "risk_assessment", label: "风险评估" },
  { key: "health_record", label: "健康记录" },
  { key: "appointment", label: "预约服务" },
  { key: "medical_service", label: "医疗服务" },
  { key: "health_education", label: "科普服务" }
];

const CLASS_PROBABILITIES = [
  { class_id: "C3", class_name: "主动健康管理型", risk_assessment: 0.3159, health_record: 0.8755, appointment: 0.187, medical_service: 0.2198, health_education: 0.1353 },
  { class_id: "C2", class_name: "预约服务主导型", risk_assessment: 0.2457, health_record: 0, appointment: 1, medical_service: 0.1507, health_education: 0.069 },
  { class_id: "C1", class_name: "医疗服务利用型", risk_assessment: 0.3844, health_record: 0, appointment: 0.1228, medical_service: 1, health_education: 0.0417 },
  { class_id: "C4", class_name: "风险评估偏好型", risk_assessment: 1, health_record: 0, appointment: 0, medical_service: 0, health_education: 0.0245 }
];

const CLASS_PROFILES = [
  {
    class_id: "C3",
    class_name: "主动健康管理型",
    proportion: 0.1671,
    keywords: "健康记录, 多功能使用, 主动管理, 连续记录",
    description: "该类用户以健康记录功能使用为突出特征，同时存在一定风险评估、医疗服务和科普服务使用，体现出较强的主动健康管理倾向。"
  },
  {
    class_id: "C2",
    class_name: "预约服务主导型",
    proportion: 0.2806,
    keywords: "预约服务, 登录活跃, 就医流程, 服务触达",
    description: "该类用户几乎均使用预约服务，登录记录率相对较高，行为重点集中在就医预约和服务入口使用。"
  },
  {
    class_id: "C1",
    class_name: "医疗服务利用型",
    proportion: 0.2474,
    keywords: "医疗服务, 互联网医疗, 服务利用, 反馈参与",
    description: "该类用户以医疗服务功能使用为核心，在互联网医疗或医疗服务相关场景中表现更突出。"
  },
  {
    class_id: "C4",
    class_name: "风险评估偏好型",
    proportion: 0.3049,
    keywords: "风险评估, 健康筛查, 反馈参与, 低粘性",
    description: "该类用户以风险评估功能使用为主要特征，评价反馈参与率较高，但其他核心功能拓展相对有限。"
  }
];

const SERVICE_RECOMMENDATIONS = [
  { class_id: "C3", class_name: "主动健康管理型", service_strategy: "围绕连续健康记录、趋势反馈和风险评估结果解释，提供个性化健康计划、慢病管理提醒和主动随访服务。" },
  { class_id: "C2", class_name: "预约服务主导型", service_strategy: "优化预约前提醒、预约后随访和报告查询入口，引导用户从预约服务延伸到健康记录和风险评估。" },
  { class_id: "C1", class_name: "医疗服务利用型", service_strategy: "在问诊、用药、医院服务后接入健康档案沉淀，提供复诊、用药和检查结果的连续管理提醒。" },
  { class_id: "C4", class_name: "风险评估偏好型", service_strategy: "将评估结果转化为可执行的健康行动清单，对潜在高风险用户提供分级随访和核心功能引导。" }
];

const COLORS = {
  user: "#102629",
  teal: "#16736f",
  blue: "#2f6f9f",
  green: "#3f8f72",
  gold: "#c78a2c",
  coral: "#d56b4d",
  line: "#d7e3e4",
  muted: "#5d7074"
};

const CLASS_COLORS = {
  C3: COLORS.green,
  C2: COLORS.blue,
  C1: COLORS.gold,
  C4: COLORS.coral
};

const svgNS = "http://www.w3.org/2000/svg";
const tooltip = document.querySelector("#tooltip");

function fmtPercent(value) {
  return `${(Number(value) * 100).toFixed(1)}%`;
}

function getUserVector() {
  return FEATURES.map((feature) => {
    const input = document.querySelector(`input[name="${feature.key}"]`);
    return input.checked ? 1 : 0;
  });
}

function classVector(row) {
  return FEATURES.map((feature) => Number(row[feature.key]));
}

function euclideanDistance(a, b) {
  return Math.sqrt(a.reduce((sum, value, index) => sum + Math.pow(value - b[index], 2), 0));
}

function similarityFromDistance(distance) {
  const maxDistance = Math.sqrt(FEATURES.length);
  return Math.max(0, (1 - distance / maxDistance) * 100);
}

function calculateMatches(userVector) {
  return CLASS_PROBABILITIES
    .map((row) => {
      const distance = euclideanDistance(userVector, classVector(row));
      return {
        ...row,
        distance,
        similarity: similarityFromDistance(distance)
      };
    })
    .sort((a, b) => a.distance - b.distance);
}

function getProfile(classId) {
  return CLASS_PROFILES.find((item) => item.class_id === classId);
}

function getRecommendation(classId) {
  return SERVICE_RECOMMENDATIONS.find((item) => item.class_id === classId);
}

function showTip(event, text) {
  tooltip.innerHTML = text;
  tooltip.style.display = "block";
  tooltip.style.left = `${event.clientX + 12}px`;
  tooltip.style.top = `${event.clientY + 12}px`;
}

function hideTip() {
  tooltip.style.display = "none";
}

function makeSvg(width, height) {
  const svg = document.createElementNS(svgNS, "svg");
  svg.setAttribute("viewBox", `0 0 ${width} ${height}`);
  svg.setAttribute("aria-hidden", "true");
  return svg;
}

function addSvg(parent, tag, attrs = {}, text = "") {
  const el = document.createElementNS(svgNS, tag);
  Object.entries(attrs).forEach(([key, value]) => el.setAttribute(key, value));
  if (text !== "") el.textContent = text;
  parent.appendChild(el);
  return el;
}

function drawComparisonChart(userVector, matches) {
  const rows = [
    { id: "input", name: "用户输入模式", color: COLORS.user, values: userVector },
    ...CLASS_PROBABILITIES.map((row) => ({
      id: row.class_id,
      name: row.class_name,
      color: CLASS_COLORS[row.class_id],
      values: classVector(row)
    }))
  ];
  const width = 1040;
  const height = 460;
  const margin = { top: 54, right: 24, bottom: 82, left: 120 };
  const plotW = width - margin.left - margin.right;
  const plotH = height - margin.top - margin.bottom;
  const groupW = plotW / FEATURES.length;
  const barW = Math.min(24, (groupW - 22) / rows.length);
  const svg = makeSvg(width, height);

  for (let i = 0; i <= 5; i += 1) {
    const y = margin.top + plotH - (i / 5) * plotH;
    addSvg(svg, "line", { x1: margin.left, y1: y, x2: width - margin.right, y2: y, stroke: COLORS.line });
    addSvg(svg, "text", { x: margin.left - 12, y: y + 4, "text-anchor": "end", class: "axis-label" }, `${i * 20}%`);
  }

  FEATURES.forEach((feature, featureIndex) => {
    const center = margin.left + groupW * featureIndex + groupW / 2;
    addSvg(svg, "text", { x: center, y: height - 36, "text-anchor": "middle", class: "axis-label" }, feature.label);

    rows.forEach((row, rowIndex) => {
      const value = row.values[featureIndex];
      const barH = value * plotH;
      const x = center - (barW * rows.length) / 2 + rowIndex * (barW + 3);
      const y = margin.top + plotH - barH;
      const rect = addSvg(svg, "rect", {
        x,
        y,
        width: barW,
        height: Math.max(1, barH),
        rx: 3,
        fill: row.color
      });
      rect.addEventListener("mousemove", (event) => showTip(event, `<strong>${row.name}</strong><br>${feature.label}: ${fmtPercent(value)}`));
      rect.addEventListener("mouseleave", hideTip);
    });
  });

  rows.forEach((row, index) => {
    const x = margin.left + index * 158;
    addSvg(svg, "rect", { x, y: 18, width: 12, height: 12, rx: 2, fill: row.color });
    addSvg(svg, "text", { x: x + 18, y: 29, class: "axis-label" }, row.name);
  });

  const chart = document.querySelector("#comparison-chart");
  chart.textContent = "";
  chart.appendChild(svg);

  renderRanking(matches);
}

function renderRanking(matches) {
  const ranking = document.querySelector("#similarity-ranking");
  ranking.textContent = "";
  matches.forEach((match, index) => {
    const card = document.createElement("article");
    card.className = `rank-card${index === 0 ? " best" : ""}`;
    const title = document.createElement("strong");
    title.textContent = `${index + 1}. ${match.class_name}`;
    const score = document.createElement("span");
    score.textContent = `相似度 ${match.similarity.toFixed(1)}%，距离 ${match.distance.toFixed(3)}`;
    card.append(title, score);
    ranking.appendChild(card);
  });
}

function renderResult(bestMatch) {
  const profile = getProfile(bestMatch.class_id);
  const recommendation = getRecommendation(bestMatch.class_id);
  document.querySelector("#empty-state").classList.add("hidden");
  document.querySelector("#result-content").classList.remove("hidden");
  document.querySelector("#result-class").textContent = bestMatch.class_name;
  document.querySelector("#result-score").textContent = `${bestMatch.similarity.toFixed(1)}%`;
  document.querySelector("#result-proportion").textContent = fmtPercent(profile.proportion);
  document.querySelector("#result-keywords").textContent = profile.keywords;
  document.querySelector("#result-description").textContent = profile.description;
  document.querySelector("#result-strategy").textContent = recommendation.service_strategy;
}

function runMatch() {
  const userVector = getUserVector();
  const matches = calculateMatches(userVector);
  renderResult(matches[0]);
  drawComparisonChart(userVector, matches);
}

function init() {
  const defaultVector = [0, 0, 0, 0, 0];
  const defaultMatches = calculateMatches(defaultVector);
  drawComparisonChart(defaultVector, defaultMatches);
  document.querySelector("#match-button").addEventListener("click", runMatch);
  document.querySelectorAll(".feature-option input").forEach((input) => {
    input.addEventListener("change", () => {
      const previewMatches = calculateMatches(getUserVector());
      drawComparisonChart(getUserVector(), previewMatches);
    });
  });
}

document.addEventListener("DOMContentLoaded", init);
