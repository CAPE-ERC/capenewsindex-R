const D = JSON.parse(document.getElementById("dashboard-data").textContent);
let versionKey = D.versions[0].key;
const NS = "http://www.w3.org/2000/svg";
const monthNumber = value => { const [y, m] = value.split("-").map(Number); return y * 12 + m - 1; };
function svgElement(name, attrs, parent) {
  const node = document.createElementNS(NS, name);
  Object.keys(attrs).forEach(key => node.setAttribute(key, attrs[key]));
  parent.appendChild(node);
  return node;
}
function drawLine(container, points, color) {
  container.replaceChildren();
  if (!points || !points.length) {
    container.textContent = "No index values for this version.";
    container.className = "line-chart note";
    return;
  }
  container.className = "line-chart";
  const width = 520, height = 190, left = 44, right = 10, top = 10, bottom = 28;
  const x = points.map(row => monthNumber(row[0]));
  const y = points.map(row => Number(row[1]));
  let low = Math.min(...y), high = Math.max(...y);
  if (low === high) { low -= 1; high += 1; }
  const xLow = Math.min(...x), xHigh = Math.max(...x);
  const px = v => left + (xHigh === xLow ? (width-left-right)/2 : (v-xLow)/(xHigh-xLow)*(width-left-right));
  const py = v => top + (1-(v-low)/(high-low))*(height-top-bottom);
  const svg = svgElement("svg", {viewBox:`0 0 ${width} ${height}`, role:"img"}, container);
  [0,1,2,3,4].forEach(i => {
    const value = low + (high-low)*i/4;
    const yy = py(value);
    svgElement("line", {x1:left,x2:width-right,y1:yy,y2:yy,stroke:"#e4e7eb"}, svg);
    const label = svgElement("text", {x:left-5,y:yy+4,"text-anchor":"end","font-size":11,fill:"#627d98"}, svg);
    label.textContent = value.toFixed(1);
  });
  let path = "";
  points.forEach((row, i) => { path += (i ? "L" : "M") + px(x[i]).toFixed(1) + " " + py(y[i]).toFixed(1); });
  svgElement("path", {d:path,fill:"none",stroke:color,"stroke-width":2}, svg);
  const last = points[points.length-1];
  const label = svgElement("text", {x:width-right,y:height-5,"text-anchor":"end","font-size":11,fill:"#627d98"}, svg);
  label.textContent = last[0] + "  " + Number(last[1]).toFixed(1);
}
function latestTable(series) {
  const entries = Object.keys(series || {}).map(name => {
    const rows = series[name] || [];
    return rows.length ? {name, month:rows[rows.length-1][0], value:Number(rows[rows.length-1][1])} : null;
  }).filter(Boolean).sort((a,b) => b.value-a.value);
  const table = document.getElementById("rankings");
  table.replaceChildren();
  const head = document.createElement("tr");
  ["Country","Latest month","Index"].forEach(value => { const th=document.createElement("th"); th.textContent=value; head.appendChild(th); });
  table.appendChild(head);
  entries.forEach(row => {
    const tr=document.createElement("tr");
    [row.name,row.month,row.value.toFixed(2)].forEach(value => { const td=document.createElement("td"); td.textContent=value; tr.appendChild(td); });
    table.appendChild(tr);
  });
}
function render() {
  const data = D.data[versionKey] || {countries:{},groups:{}};
  document.querySelectorAll(".chart").forEach((chart, index) => {
    const kind = chart.dataset.kind, name = chart.dataset.name;
    const rows = (kind === "group" ? data.groups : data.countries)[name] || [];
    const color = `hsl(${(index*67)%360} 58% 45%)`;
    const latest = chart.querySelector(".latest");
    latest.textContent = rows.length ? `${rows[rows.length-1][0]}: ${Number(rows[rows.length-1][1]).toFixed(2)}` : "No values";
    drawLine(chart.querySelector(".line-chart"), rows, color);
  });
  const countries = data.countries || {};
  const cards = document.getElementById("latest-countries");
  cards.replaceChildren();
  Object.keys(countries).sort().forEach(name => {
    const rows = countries[name];
    if (!rows.length) return;
    const card=document.createElement("div"); card.className="card";
    const label=document.createElement("span"); label.textContent=name;
    const value=document.createElement("strong"); value.textContent=Number(rows[rows.length-1][1]).toFixed(2);
    const month=document.createElement("span"); month.textContent=rows[rows.length-1][0];
    card.append(label,value,month); cards.appendChild(card);
  });
  const groupCards = document.getElementById("latest-groups");
  if (groupCards) {
    groupCards.replaceChildren();
    Object.keys(data.groups || {}).sort().forEach(name => {
      const rows=data.groups[name]; if (!rows.length) return;
      const card=document.createElement("div"); card.className="card";
      const label=document.createElement("span"); label.textContent=name;
      const value=document.createElement("strong"); value.textContent=Number(rows[rows.length-1][1]).toFixed(2);
      card.append(label,value); groupCards.appendChild(card);
    });
  }
  latestTable(countries);
  const selected = D.versions.find(item => item.key === versionKey);
  document.getElementById("version-label").textContent = selected ? selected.label : "";
}
document.querySelectorAll(".nav-button").forEach(button => button.addEventListener("click", () => {
  document.querySelectorAll(".nav-button").forEach(item => item.classList.toggle("active", item === button));
  document.querySelectorAll(".page").forEach(page => page.classList.toggle("active", page.id === "page-" + button.dataset.page));
}));
document.querySelectorAll(".versions button").forEach(button => button.addEventListener("click", () => {
  versionKey = button.dataset.version;
  document.querySelectorAll(".versions button").forEach(item => item.classList.toggle("active", item === button));
  render();
}));
const filter = document.getElementById("country-filter");
if (filter) filter.addEventListener("input", () => {
  const query = filter.value.trim().toLowerCase();
  document.querySelectorAll("#country-charts .chart").forEach(chart => {
    chart.hidden = !chart.dataset.name.toLowerCase().includes(query);
  });
});
if (document.querySelector(".nav-button")) document.querySelector(".nav-button").classList.add("active");
if (document.querySelector(".versions button")) document.querySelector(".versions button").classList.add("active");
render();
