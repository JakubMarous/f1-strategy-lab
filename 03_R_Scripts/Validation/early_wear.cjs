// Compare the unmodified track and its early-wear update from the same race state.
const fs = require("node:fs");
const vm = require("node:vm");
const source = fs.readFileSync("04_Strategy_Engine/race_simulator.js", "utf8");
const engine = vm.runInNewContext(source + "\nRaceSimulator");

function readTable(path) {
  const [header, ...lines] = fs.readFileSync(path, "utf8").trim().split(/\r?\n/);
  const keys = header.split("\t");
  return lines.map(line => Object.fromEntries(line.split("\t").map((v, i) => [keys[i], v])));
}

function bestOpening(model, loss, laps, start, checkpoint) {
  let best = null;
  for (let stop = checkpoint + 1; stop < laps; stop++) {
    const remaining = laps - stop;
    const next = model.bestSet(remaining, [start]);
    const cost = model.stint(start, checkpoint, stop - checkpoint) + loss + next.cost;
    if (!best || cost < best.cost) {
      const later = model.plannedStints(stop + 1, remaining, next.tyre, next.tyre === start);
      best = {cost, stop, stops: later.length};
    }
  }
  return best;
}

const cases = readTable(process.argv[3]);
console.log("circuit\tstart\tlaps\tcheckpoint\tprior_stops\tprior_stop_lap\tupdated_stops\tupdated_stop_lap");
for (const track of readTable(process.argv[2])) {
  const updated = {...track};
  for (const tyre of engine.slicks) updated["wear_" + tyre] = track["updated_" + tyre];
  const models = [track, updated].map(profile => engine.planner(profile, "Dry"));
  const seen = new Set();
  for (const car of cases.filter(car => car.circuit === track.circuit)) {
    const key = car.start + "/" + car.laps;
    if (seen.has(key)) continue;
    seen.add(key);
    const plans = models.map(model => bestOpening(model, Number(track.loss_GREEN), Number(car.laps),
      car.start, Number(track.checkpoint)));
    console.log([track.circuit, car.start, car.laps, track.checkpoint,
      ...plans.flatMap(plan => [plan.stops, plan.stop])].join("\t"));
  }
}
