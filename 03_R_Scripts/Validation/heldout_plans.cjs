// Score the pre-race dry plan with the same engine as the interactive page.
const fs = require("node:fs");
const vm = require("node:vm");
const engine = vm.runInNewContext(fs.readFileSync("04_Strategy_Engine/race_simulator.js","utf8")+"\nRaceSimulator");
function rows(path) {
  const [header,...lines] = fs.readFileSync(path,"utf8").trim().split(/\r?\n/);
  const keys = header.split("\t");
  return lines.map(line => Object.fromEntries(line.split("\t").map((v,i)=>[keys[i],v])));
}
const tracks = new Map(rows(process.argv[2]).map(track => [track.circuit,track]));
if (process.argv[4] === "--restart") {
  console.log("session_key\tdriver_number\tmodel_restart\tneeds_another\tmodel_later_stops\tmodel_next_pit");
  for (const car of rows(process.argv[3])) {
    const model = engine.planner(tracks.get(car.circuit), "Dry");
    const lap = Number(car.restart_lap), distance = Number(car.distance);
    const prior = [car.opening_compound];
    const best = model.bestSet(distance-lap+1, prior);
    const actualChoice = engine.restartPlan(model, lap, distance, prior, car.restart_compound);
    console.log([car.session_key, car.driver_number, best.tyre, Number(actualChoice.needsAnother),
      actualChoice.furtherStops, actualChoice.nextLap ?? ""].join("\t"));
  }
} else if (process.argv[4] === "--pit-range") {
  console.log("circuit\tlaps\tstart\tmodel_stops\ttyre_gain_s");
  for (const car of rows(process.argv[3])) {
    const track = tracks.get(car.circuit);
    const model = engine.planner(track, "Dry");
    const laps = Number(car.laps);
    model.fresh(laps, car.start, true);
    const count = model.plannedStints(1, laps, car.start, true).length - 1;
    const comparison = engine.compareDryStops(model, laps, car.start, Number(track.loss_GREEN));
    console.log([car.circuit, laps, car.start, count, comparison.tyreGain].join("\t"));
  }
} else if (process.argv[4]) {
  const probes = rows(process.argv[4]);
  const cases = rows(process.argv[3]);
  const seen = new Set();
  for (const car of cases) {
    const key = [car.circuit,car.laps,car.start].join("/");
    if (seen.has(key)) continue;
    seen.add(key);
    const prior = tracks.get(car.circuit);
    const probe = probes.find(r => r.circuit===car.circuit);
    const loss = Number(prior.loss_GREEN), laps = Number(car.laps);
    function compare(track) {
      return engine.compareDryStops(engine.planner(track,"Dry"),laps,car.start,loss);
    }
    const base = compare(prior);
    const sensitivity = ["wear","life","offset"].map(group => {
      const track = {...prior};
      for (const tyre of engine.slicks) track[group+"_"+tyre] = probe[group+"_"+tyre];
      return compare(track).netGain;
    });
    const model = engine.planner(prior,"Dry");
    const optimum = model.fresh(laps,car.start,true);
    const limited = engine.compareDryStops(model,laps,car.start,loss,1);
    const count = model.plannedStints(1,laps,car.start,true).length-1;
    const exact = Math.min(base.one.running+loss,base.two.running+2*loss);
    if (count<=2 && Math.abs(exact-optimum)>1e-6) throw Error("Planner mismatch: "+key);
    const route = p => p.route.join("-")+" @ "+p.stops.join("/");
    console.log([car.circuit,laps,car.start,route(base.one),route(base.two),base.tyreGain,loss,
      base.netGain,...sensitivity,limited.netGain].join("\t"));
  }
} else {
const models = new Map();
for (const car of rows(process.argv[3])) {
  if (!models.has(car.circuit)) models.set(car.circuit,engine.planner(tracks.get(car.circuit),"Dry"));
  const model = models.get(car.circuit);
  const laps = Number(car.laps);
  model.fresh(laps,car.start,true);
  console.log(model.plannedStints(1,laps,car.start,true).length-1);
}
}
