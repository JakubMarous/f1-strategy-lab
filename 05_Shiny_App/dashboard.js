(() => {
  "use strict";
  const el = id => document.getElementById(id);
  const esc = value => String(value ?? "").replace(/[&<>"']/g, c =>
    ({"&":"&amp;", "<":"&lt;", ">":"&gt;", '"':"&quot;", "'":"&#39;"}[c]));
  const number = (v, digits = 0) => v === "" || v == null ? "—" : Number(v).toFixed(digits);
  const parse = tsv => {
    const [header, ...lines] = tsv.split("\n");
    const fields = header.split("\t");
    return lines.map(line => Object.fromEntries(line.split("\t").map((v,i) => [fields[i],v])));
  };
  const data = Object.fromEntries(Array.from(document.querySelectorAll('script[type="text/plain"][id^="data-"]'),
    node => [node.id.slice(5),parse(node.textContent)]));
  const local = Boolean(data.drivers);
  const seasons = [...new Set(data.races.map(r => r.year))];
  const byRace = (rows, key) => rows.filter(r => r.session_key === key);
  const option = (v, label) => '<option value="' + esc(v) + '">' + esc(label) + '</option>';
  const heading = (context,title) => '<p class="overline">' + esc(context) + '</p><h1>' + esc(title) + '</h1>';
  const metrics = items => '<div class="metrics">' + items.map(([name,value]) =>
    '<div class="metric"><b>' + esc(value) + '</b><small>' + esc(name) + '</small></div>').join("") + '</div>';
  const table = (heads, rows, highlight = -1) => '<div class="scroll"><table><thead><tr>' +
    heads.map(s => '<th scope="col">' + esc(s) + '</th>').join("") + '</tr></thead><tbody>' +
    rows.map((row,i) => '<tr' + (i === highlight ? ' class="selected"' : '') + '>' +
      row.map(s => '<td>' + esc(s === "" || s == null ? "—" : s) + '</td>').join("") + '</tr>').join("") +
    '</tbody></table></div>';
  const tyres = {SOFT:"Soft", MEDIUM:"Medium", HARD:"Hard", SLICK:"Slick (unspecified)",
    INTERMEDIATE:"Intermediate", WET:"Full wet", UNKNOWN:"Unknown"};
  const raceName = r => r.year + " · " + r.grand_prix;
  const raceRow = key => data.races.find(r => r.session_key === key);
  let detail, selectedCar, connected = false;
  el("season").innerHTML = seasons.map(v => option(v,v)).join("");
  el("season").value = "2024";

  function showRace() {
    const key = el("race").value, r = raceRow(key);
    selectedCar = null;
    detail = null;
    el("race-head").innerHTML = heading(r.year + " season / Round " + r.round + " / " + r.circuit_short_name,r.grand_prix) +
      metrics([["Driver-lap records",Number(r.lap_records).toLocaleString("en-US")],["Pit records",r.pit_records],
        ["Driver-laps on intermediates",r.intermediate_laps],["Driver-laps on full wets",r.wet_laps]]);
    if (local) {
      detail = Object.fromEntries(["drivers","runs","stops","intervals"].map(k => [k,byRace(data[k],key)]));
      drawField();
    } else {
      el("field").textContent = "Loading race data…";
      for (const id of ["legend","driver-detail","race-control"]) el(id).replaceChildren();
      if (connected) window.Shiny.setInputValue("race_key",key,{priority:"event"});
    }
  }
  function setSeason() {
    const races = data.races.filter(r => r.year === el("season").value);
    el("race").innerHTML = races.map(r => option(r.session_key, "R" + r.round + " · " + r.grand_prix)).join("");
    showRace();
  }
  function drawField() {
    const maxLap = Math.max(1,...detail.runs.map(r => Number(r.to)));
    const seen = new Set(detail.runs.map(r => r.tyre));
    el("legend").innerHTML = Object.keys(tyres).filter(t => seen.has(t)).map(t =>
      '<span class="key"><i class="chip ' + t + '"></i>' + tyres[t] + '</span>').join("");
    if (!selectedCar && detail.drivers.length) selectedCar = detail.drivers[0].driver_number;
    const axis = '<div class="lap-axis"><b>Lap</b><span>1</span><span>' + Math.round((1 + maxLap)/2) +
      '</span><span>' + maxLap + '</span></div>';
    el("field").innerHTML = axis + detail.drivers.map(d => {
      const runs = detail.runs.filter(r => r.driver_number === d.driver_number);
      const strip = runs.map(r => '<span class="' + esc(r.tyre) + '" style="grid-column:' + Number(r.from) +
        ' / ' + (Number(r.to)+1) + '" title="' + esc(tyres[r.tyre] + " · laps " + r.from + "–" + r.to) + '"></span>').join("");
      return '<button class="driver-row" data-car="' + esc(d.driver_number) + '" aria-pressed="' +
        (d.driver_number === selectedCar) + '"><strong>' + esc(d.driver || "#" + d.driver_number) +
        '</strong><span aria-hidden="true" class="strip" style="grid-template-columns:repeat(' + maxLap + ',1fr)">' + strip + '</span></button>';
    }).join("");
    drawDriver();
    el("race-control").innerHTML = '<h2>Race control</h2>' + (detail.intervals.length ?
      table(["State","Start (UTC)","Duration"],detail.intervals.map(i =>
        [i.state,i.start_utc.slice(11,19),number(Number(i.duration_s)/60,1) + " min"])) +
        '<p class="note">Restart duration can end at an estimated field crossing.</p>' : '<p>No recorded global intervention intervals.</p>');
  }
  function drawDriver() {
    const d = detail.drivers.find(r => r.driver_number === selectedCar);
    if (!d) { el("driver-detail").textContent = "No driver records."; return; }
    const stops = detail.stops.filter(s => s.driver_number === selectedCar).map(s => Number(s.lap_number)).sort((a,b) => a-b);
    const runs = detail.runs.filter(r => r.driver_number === selectedCar);
    el("driver-detail").innerHTML = '<h2>' + esc(d.driver || "Car " + d.driver_number) + ' · Tyre history</h2>' +
      '<p>' + esc(d.detail || "Classification unavailable") + (d.laps_completed ? " · " + esc(d.laps_completed) + " laps completed" : "") + '</p>' +
      (runs.length ? table(["Recorded laps","Tyre"],runs.map(r => [r.from === r.to ? r.from : r.from + "–" + r.to,tyres[r.tyre]])) :
        '<p>Lap tyre data unavailable.</p>') + '<h3>Recorded pit entries</h3><p>' + (stops.length ? 'Lap ' + stops.join(", ") : 'None recorded') +
      '</p><p class="note">Adjacent laps on the same compound are grouped. A pit entry can also be a return during a red flag.</p>' +
      (el("race").value === "9523" ? '<p class="note">The original Monaco start has no complete timed lap for the restarters.</p>' : '');
  }
  el("field").addEventListener("click", e => {
    const button = e.target.closest("button[data-car]");
    if (!button) return;
    selectedCar = button.dataset.car;
    for (const b of el("field").querySelectorAll("button")) b.setAttribute("aria-pressed",b === button);
    drawDriver();
  });
  el("season").onchange = setSeason;
  el("race").onchange = showRace;
  if (!local) {
    window.Shiny.addCustomMessageHandler("race_detail", msg => {
      if (msg.key !== el("race").value) return;
      detail = Object.fromEntries(Object.entries(msg.tables).map(([k,v]) => [k,parse(v)]));
      drawField();
    });
    window.jQuery(document).on("shiny:connected",() => { connected = true; showRace(); });
    window.jQuery(document).on("shiny:disconnected",() => { connected = false; });
  }

  const views = ["sim","archive"];
  for (const view of views) {
    el(view + "-tab").onclick = () => {
      for (const id of views) {
        el(id + "-panel").hidden = id !== view;
        el(id + "-tab").setAttribute("aria-pressed",String(id === view));
      }
    };
  }
  mountRaceSimulator(data.simTracks,data.simDrivers);
  setSeason();
})();
