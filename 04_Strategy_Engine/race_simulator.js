// One lap is one decision. Only committing a lap changes the race.
const RaceSimulator = (() => {
  const slicks = ["SOFT", "MEDIUM", "HARD"];
  const permitted = weather => weather === "Dry" ? slicks : [weather === "Rain" ? "INTERMEDIATE" : "WET"];
  const allTyres = [...slicks, "INTERMEDIATE", "WET"];
  const order = cars => [...cars].sort((a,b) => a.time - b.time || a.grid - b.grid);
  const needsChange = car => car.used.length === 1 && slicks.includes(car.used[0]);
  const flagCost = (track, flag) => flag === "RED" ? 0 : Number(track["loss_" + flag]);
  const defaultEvents = () => ({flag:"GREEN", forced:new Set(), requireInters:false});
  const restartMandate = race => race.events.flag === "RED" && race.events.requireInters;

  function makeRace(track, drivers, random = Math.random) {
    const weights = slicks.map(t => Number(track["starts_" + t]));
    const grid = drivers.map(d => ({...d, draw:Number(d.typical_position) + (random()+random()-1)*8}))
      .sort((a,b) => a.draw-b.draw);
    const cars = grid.map((d,i) => {
      let draw = random()*weights.reduce((a,b) => a+b,0);
      const tyre = slicks.find((_,j) => (draw -= weights[j]) < 0) || "HARD";
      return {...d, grid:i+1, time:i*.32, tyre, drawnTyre:tyre, start:tyre, used:[tyre], raced:[], age:0, stops:0,
        pace:(Number(d.typical_position)-10)*.085 + (random()-.5)*.4, lifeFactor:.84+random()*.32};
    });
    return {track, cars, lap:1, player:"VER", weather:"Dry", stage:"grid", log:[], events:defaultEvents()};
  }

  // Cumulative tyre costs allow the planner to price a complete stint in O(1).
  function planner(track, weather) {
    const choices = permitted(weather), distance = Number(track.laps);
    const life = Object.fromEntries(allTyres.map(t =>
      [t,Number(track["life_"+t]) || (t === "WET" ? 33 : 28)]));
    const offset = {INTERMEDIATE:2.4, WET:3.3};
    const mismatch = weather === "Dry" ? {INTERMEDIATE:6,WET:12} :
      weather === "Rain" ? {SOFT:8,MEDIUM:8,HARD:8,WET:3} : {SOFT:19,MEDIUM:19,HARD:19,INTERMEDIATE:7};
    const prefix = {};
    for (const t of allTyres) {
      prefix[t] = [0];
      for (let age=0; age<=distance*2; age++) {
        const wear = age/life[t];
        const dry = slicks.includes(t);
        const tyreCost = dry ? Number(track["offset_"+t]) + age*Number(track["wear_"+t]) +
          7*Math.max(0,wear-1)**2 : offset[t]+1.6*wear+7*Math.max(0,wear-.72)**2;
        const penalty = tyreCost + (mismatch[t] || 0);
        prefix[t].push(prefix[t][age]+penalty);
      }
    }
    const stint = (t,age,n) => prefix[t][age+n]-prefix[t][age];
    const memo = new Map(), changes = new Map(), greenLoss = flagCost(track,"GREEN");
    // Minimum remaining tyre time + pit loss, including any later stops.
    function fresh(n, tyre, change) {
      const key = [n,tyre,change].join("/");
      if (memo.has(key)) return memo.get(key);
      let best = change ? Infinity : stint(tyre,0,n);
      for (let k=1; k<n; k++) {
        for (const next of choices) {
          const cost = stint(tyre,0,k)+greenLoss+fresh(n-k,next,change && next === tyre);
          if (cost < best) {
            best = cost;
            changes.set(key,{k,next});
          }
        }
      }
      memo.set(key,best);
      return best;
    }
    function plannedStints(start, n, tyre, change) {
      const stints = [];
      while (n > 0) {
        const stop = changes.get([n,tyre,change].join("/"));
        const length = stop ? stop.k : n;
        stints.push({start,end:start+length-1,tyre});
        if (!stop) break;
        start += length;
        n -= length;
        change = change && stop.next === tyre;
        tyre = stop.next;
      }
      return stints;
    }
    const sets = new Map();
    function bestSet(n, used) {
      const prior = used.length === 0 ? "unused" : used.length === 1 ? used[0] : "mixed";
      const key = n+"/"+prior;
      if (!sets.has(key)) {
        const costs = choices.map(tyre => ({tyre,cost:fresh(n,tyre,
          slicks.includes(tyre) && (prior === "unused" || prior === tyre))}));
        sets.set(key,costs.reduce((best,c) => c.cost < best.cost ? c : best));
      }
      return sets.get(key);
    }
    return {choices,stint,fresh,plannedStints,bestSet};
  }

  function startingPlan(race, model) {
    return model.choices.map(tyre => ({tyre,cost:model.fresh(Number(race.track.laps),tyre,slicks.includes(tyre))}))
      .sort((a,b) => Math.round((a.cost-b.cost)*1000) ||
        Number(race.track["starts_"+b.tyre])-Number(race.track["starts_"+a.tyre]));
  }
  // Compare exact stop counts on a dry, green track with the same starting set.
  function compareDryStops(model, laps, start, pitLoss, maxSoftSets = 3) {
    let one = {running:Infinity}, two = {running:Infinity};
    for (let first=1; first<laps; first++) {
      const opening = model.stint(start,0,first);
      for (const middle of slicks) {
        const softUsed = Number(start==="SOFT")+Number(middle==="SOFT");
        if (softUsed>maxSoftSets) continue;
        const single = opening + model.stint(middle,0,laps-first);
        if (middle!==start && single<one.running)
          one = {running:single,route:[start,middle],stops:[first]};
        for (let last=first+1; last<laps; last++) {
          const subtotal = opening + model.stint(middle,0,last-first);
          for (const end of slicks) {
            if (start===middle && middle===end) continue;
            if (end==="SOFT" && softUsed===maxSoftSets) continue;
            const total = subtotal + model.stint(end,0,laps-last);
            if (total<two.running)
              two = {running:total,route:[start,middle,end],stops:[first,last]};
          }
        }
      }
    }
    const tyreGain = one.running-two.running;
    return {one,two,tyreGain,netGain:tyreGain-pitLoss};
  }
  function fitTyre(car, tyre) {
    car.tyre = tyre;
    car.used = [...new Set([...car.raced,tyre])];
    car.age = 0;
    car.stops++;
  }
  function rivalChoice(car, race, model, forced) {
    const {flag} = race.events;
    const remaining = Number(race.track.laps)-race.lap + (flag === "RED" ? 1 : 0);
    if (remaining <= 0) return null;
    if (restartMandate(race)) return "INTERMEDIATE";
    const next = model.bestSet(remaining,flag === "RED" ? car.raced : car.used);
    if (forced || flag === "RED") return next.tyre;
    // This lap is already driven on the old set. Compare the same remaining
    // distance with an immediate stop, a later green stop, or a run to the flag.
    const age = Math.round((car.age+1)/car.lifeFactor);
    const box = flagCost(race.track,flag)+next.cost;
    if (!needsChange(car) && model.stint(car.tyre,age,remaining) <= box) return null;
    const green = flagCost(race.track,"GREEN");
    for (let k=1; k<remaining; k++) {
      const wait = model.stint(car.tyre,age,k)+green+model.bestSet(remaining-k,car.used).cost;
      if (wait < box-1e-8) return null;
    }
    return next.tyre;
  }
  function step(race, model, playerTyre, compressSC = true) {
    const {flag,forced} = race.events;
    const field = order(race.cars), leader = field[0].time;
    let previous = leader;
    const stops = [];
    for (let i=0; i<field.length; i++) {
      const car = field[i];
      if (flag === "RED") car.time = leader + i*.35;
      if (flag === "SC" && compressSC) {
        const gap = i ? car.time - previous : 0;
        previous = car.time;
        car.time = i ? field[i-1].timeBeforeRunning + Math.min(gap,.7 + gap*.45) : leader;
      }
      car.timeBeforeRunning = car.time;
      let tyre = car.driver === race.player ? playerTyre : rivalChoice(car,race,model,forced.has(car.driver));
      if (restartMandate(race) && (tyre || car.tyre !== "INTERMEDIATE")) tyre = "INTERMEDIATE";
      if (tyre && flag === "RED") fitTyre(car,tyre);
      const neutral = flag === "SC" || flag === "VSC";
      const running = neutral ? (flag === "SC" ? 1.42 : 1.3)*Number(race.track.lap_seconds) :
        Number(race.track.lap_seconds) + car.pace + model.stint(car.tyre,car.age,1);
      car.time += running;
      car.age++;
      if (!car.raced.includes(car.tyre)) car.raced = [...car.raced,car.tyre];
      if (tyre && flag !== "RED") {
        car.time += flagCost(race.track,flag);
        fitTyre(car,tyre);
      }
      if (tyre) stops.push({driver:car.driver,tyre});
    }
    return stops;
  }

  // Forecast the field once. The player stays out until each candidate entry.
  function pitExits(race, model) {
    const copy = {...race, cars:race.cars.map(c => ({...c}))};
    const exits = new Map();
    for (; copy.lap<=Number(copy.track.laps); copy.lap++) {
      const flag = copy.events.flag;
      const before = order(copy.cars).findIndex(c => c.driver === race.player)+1;
      const currentStop = copy.lap === race.lap && copy.lap < Number(copy.track.laps);
      let heldGapPosition;
      if (currentStop && flag === "SC") {
        const held = {...copy, cars:copy.cars.map(c => ({...c}))};
        // Identical SC pace, pit cost and rival decisions; vary only gap compression.
        step(held, model, null, false);
        held.cars.find(c => c.driver === race.player).time += flagCost(copy.track, flag);
        heldGapPosition = order(held.cars).findIndex(c => c.driver === race.player)+1;
      }
      step(copy,model,null);
      const me = copy.cars.find(c => c.driver === race.player);
      const exit = me.time + flagCost(copy.track,flag);
      const ahead = copy.cars.filter(c => c !== me && (c.time<exit || (c.time===exit && c.grid<me.grid)));
      const gap = ahead.length ? exit-Math.max(...ahead.map(c => c.time)) : Infinity;
      const forecast = flag === "RED" ? {position:before,traffic:0} :
        {position:ahead.length+1,traffic:Math.max(0,1.5-gap)};
      if (currentStop && flag !== "RED") {
        forecast.stayPosition = order(copy.cars).findIndex(c => c.driver === race.player)+1;
        if (heldGapPosition !== undefined) forecast.heldGapPosition = heldGapPosition;
        const rivals = order(copy.cars.filter(c => c !== me));
        forecast.carAhead = rivals[ahead.length-1]?.driver;
        forecast.carBehind = rivals[ahead.length]?.driver;
        if (flag === "GREEN" && copy.weather === "Dry" && Number(copy.track.green_pits) >= 5) {
          // Change only the player's pit loss. Rival stops and lap-end times stay fixed.
          const rankAt = loss => {
            const time = me.time + Number(loss);
            return 1+rivals.filter(c => c.time < time || (c.time === time && c.grid < me.grid)).length;
          };
          forecast.range = [rankAt(copy.track.green_p25_s), rankAt(copy.track.green_p75_s)];
        }
      }
      exits.set(copy.lap,forecast);
      copy.events = defaultEvents();
    }
    return exits;
  }
  function recommendation(race, model) {
    const me = race.cars.find(c => c.driver === race.player);
    const remaining = Number(race.track.laps)-race.lap+1;
    const flag = race.events.flag, exits = pitExits(race,model);
    const neutral = flag === "SC" || flag === "VSC";
    const running = n => model.stint(me.tyre,me.age,n) - (neutral && n ? model.stint(me.tyre,me.age,1) : 0);
    const mustFit = restartMandate(race) && me.tyre !== "INTERMEDIATE";
    let best = {lap:null,tyre:me.tyre,position:null,cost:needsChange(me) || mustFit ? Infinity : running(remaining)};
    for (let k=0; k<remaining; k++) {
      const lap = race.lap+k, current = k === 0;
      const restart = current && flag === "RED";
      const before = k + (restart ? 0 : 1);
      if (before === remaining || (mustFit && !restart)) continue;
      const exit = exits.get(lap);
      for (const tyre of restart && restartMandate(race) ? ["INTERMEDIATE"] : model.choices) {
        const alreadyRun = restart ? me.raced : me.used;
        const stillNeedsChange = slicks.includes(tyre) && alreadyRun.every(t => t === tyre);
        const score = running(before) + flagCost(race.track,current ? flag : "GREEN") +
          model.fresh(remaining-before,tyre,stillNeedsChange) + exit.traffic;
        if (score < best.cost) best = {lap,tyre,position:exit.position,cost:score,stillNeedsChange};
      }
    }
    const firstNewLap = best.lap === null ? Number(race.track.laps)+1 :
      best.lap + (flag === "RED" && best.lap === race.lap ? 0 : 1);
    const stints = firstNewLap > race.lap ? [{start:race.lap,end:firstNewLap-1,tyre:me.tyre}] : [];
    if (best.lap !== null) stints.push(...model.plannedStints(firstNewLap,Number(race.track.laps)-firstNewLap+1,
      best.tyre,best.stillNeedsChange));
    const immediate = exits.get(race.lap);
    const newLaps = remaining - (flag === "RED" ? 0 : 1);
    if (newLaps > 0) immediate.tyre = restartMandate(race) ? "INTERMEDIATE" :
      model.bestSet(newLaps, flag === "RED" ? me.raced : me.used).tyre;
    return {...best, stints, mandatoryMissed:!Number.isFinite(best.cost), boxNow:immediate.position, immediate};
  }
  // The chosen set starts the restart lap. Only compounds already raced can
  // satisfy the dry requirement together with it; an unused fitted set cannot.
  function restartPlan(model, startLap, distance, raced, tyre) {
    const remaining = distance-startLap+1;
    const needsAnother = slicks.includes(tyre) && raced.every(t => t === tyre);
    const cost = model.fresh(remaining,tyre,needsAnother);
    const route = model.plannedStints(startLap,remaining,tyre,needsAnother);
    return {cost, needsAnother, furtherStops:route.length-1, nextLap:route.length>1 ? route[0].end : null};
  }
  // Both paths finish the current lap on the old set. Compare the next green laps.
  function weatherPayback(race, model, tyre) {
    const car = race.cars.find(c => c.driver === race.player);
    const laterLaps = Number(race.track.laps) - race.lap;
    if (laterLaps <= 0 || race.events.flag === "RED" || tyre === car.tyre ||
        (slicks.includes(tyre) && slicks.includes(car.tyre))) return null;
    const loss = flagCost(race.track, race.events.flag);
    const pitBack = slicks.includes(car.tyre) && !slicks.includes(tyre) && model.choices.includes(tyre);
    const returnLoss = pitBack ? flagCost(race.track, "GREEN") : null;
    let laps = null, showerLaps = null;
    for (let n=1; n<=laterLaps; n++) {
      const gain = model.stint(car.tyre, car.age+1, n) - model.stint(tyre, 0, n);
      if (laps === null && gain >= loss) laps = n;
      // Returning to slicks only makes sense if at least one dry lap follows.
      if (pitBack && n < laterLaps && gain >= loss + returnLoss) {
        showerLaps = n;
        break;
      }
      if (!pitBack && laps !== null) break;
    }
    return {loss, laps, lap:laps === null ? null : race.lap+laps, returnLoss, showerLaps};
  }
  function commit(race, model, tyre) {
    const lap = race.lap, flag = race.events.flag;
    const stops = step(race,model,tyre);
    const field = order(race.cars).map(({driver,colour,time,tyre}) => ({driver,colour,time,tyre}));
    race.log.push({lap,flag,weather:race.weather,requireInters:Boolean(restartMandate(race)),stops,field,
      position:field.findIndex(c => c.driver === race.player)+1});
    race.lap++;
    race.events = defaultEvents();
    if (race.lap > Number(race.track.laps)) race.stage = "finished";
  }
  return {slicks,allTyres,permitted,order,needsChange,makeRace,planner,startingPlan,compareDryStops,recommendation,restartPlan,weatherPayback,commit};
})();
