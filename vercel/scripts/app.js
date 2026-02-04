// Simple frontend script to fetch JSON data and render a table and chart

async function fetchJson(path) {
  try {
    const res = await fetch(path);
    if (!res.ok) throw new Error('Network response was not ok ' + res.status);
    return await res.json();
  } catch (err) {
    console.error('Failed to fetch', path, err);
    return null;
  }
}

async function renderSummary() {
  const data = await fetchJson('data/summary_by_province.json');
  const container = document.getElementById('summary-table');
  if (!data) { container.innerText = 'Summary not available.'; return; }
  const table = document.createElement('table');
  table.innerHTML = '<tr><th>Province</th><th>Patients</th><th>Operated</th></tr>' + data.map(r => `<tr><td>${r.province}</td><td>${r.patients}</td><td>${r.operated}</td></tr>`).join('');
  container.appendChild(table);
}

async function renderConditionChart() {
  const data = await fetchJson('data/condition_counts.json');
  const el = document.getElementById('condition-chart');
  if (!data) { el.innerText = 'Condition data unavailable.'; return; }
  const trace = {
    x: data.map(d=>d.condition),
    y: data.map(d=>d.n),
    type: 'bar'
  };
  Plotly.newPlot(el, [trace], {margin:{t:20}});
}

// Initialize when page loads
window.addEventListener('DOMContentLoaded', () => {
  renderSummary();
  renderConditionChart();
});
