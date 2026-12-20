// This script runs inside a temporary copy of the exported dashboard.
function checkSimulator() {
  const engine = RaceSimulator;
  const element = id => document.getElementById(id);
  const click = selector => document.querySelector(selector).click();
  function check(condition, message) {
    if (!condition) throw new Error(message);
  }
  function records(name) {
    const [header,...lines] = element("data-"+name).textContent.split("\n");
    const keys = header.split("\t");
    return lines.map(line => Object.fromEntries(line.split("\t").map((v,i) => [keys[i],v])));
  }
  check(!element("sim-panel").hidden && element("archive-panel").hidden,"Simulator should open first");
  check(element("sim-circuit").value==="Sakhir" && element("sim-title").textContent==="Bahrain Grand Prix" &&
        element("sim-engineer").textContent.includes("Max Verstappen"), "Default to Verstappen at Bahrain");
  check(element("sim-command").textContent.includes("One stop versus two"),"Dry strategy comparison available");
  check(document.querySelectorAll("nav button").length===2 && !element("strategy-panel"),"Two workspaces");
  check(document.querySelector('[data-flag="SC"]').offsetWidth>0,"Visible flags on the grid");
  click('[data-flag="VSC"]');
  click('[data-weather="Rain"]');
  check(!element("sim-command").textContent.includes("One stop versus two"),"Dry comparison hidden in rain");
  check(element("sim-call").textContent.includes("Intermediate"),"Wet starting recommendation");
  click('[data-weather="Dry"]');
  click('[data-driver="NOR"]');
  check(element("sim-engineer").textContent.includes("Norris"),"Select a driver");
  click('[data-driver="LEC"]');
  click('[data-action="start"]');
  check(document.querySelector('[data-flag="VSC"]').checked,"Opening event carried to lap one");
  check(element("sim-reason").textContent.includes("VSC holds gaps fixed"),"VSC comparison on a running lap");
  click('[data-flag="VSC"]');
  element("sim-target").value = "15";
  click('[data-action="advance"]');
  check(element("sim-phase").textContent.includes("Lap 15 of"),"Advance to a specific decision lap");
  click('[data-weather="Rain"]');
  check(element("sim-command").textContent.includes("Short shower") &&
        element("sim-command").querySelector('[data-tyre="INTERMEDIATE"]').getAttribute("aria-pressed")==="true",
        "Show both weather paybacks for the immediate inter call");
  click('[data-tyre="MEDIUM"]');
  check(!element("sim-command").textContent.includes("Short shower"),"Manual tyre choice updates the comparison");
  click('[data-weather="Dry"]');
  click('[data-flag="SC"]');
  check(!element("sim-reason").textContent.includes("local middle 50%"),"Green pit range hidden under SC");
  check(element("sim-reason").textContent.includes("If SC gaps hold"),"SC compression sensitivity visible");
  click("#sim-rival-summary");
  click('[data-rival="NOR"]');
  click("#archive-tab");
  check(element("race").value==="9472" && element("driver-detail").textContent.includes("VER") &&
        element("driver-detail").textContent.includes("Lap 17, 37"), "Bahrain 2024 archive and Verstappen stops");
  check(!element("archive-panel").hidden && element("driver-detail").textContent.includes("Recorded pit entries"),"Archive still renders");
  click("#sim-tab");
  check(document.querySelector('[data-rival="NOR"]').checked,"Preview survives tab changes");
  click('[data-action="box"]');
  check(element("sim-log").firstChild.textContent.includes("NOR →") &&
        element("sim-log").firstChild.textContent.includes("LEC →"),"Commit both pit calls");
  click('[data-weather="Heavy rain"]');
  click('[data-flag="VSC"]');
  click('[data-flag="RED"]');
  check(!document.querySelector('[data-flag="VSC"]').checked,"One flag per lap");
  click("[data-restart-inters]");
  check(!element("sim-command").querySelector('[data-tyre="WET"]') &&
        !element("sim-command").querySelector('[data-action="stay"]') &&
        element("sim-command").textContent.includes("Compound requirement met"),"Mandatory restart overrides wet conditions");
  click("[data-restart-inters]");
  click('[data-tyre="WET"]');
  click('[data-action="box"]');
  check(element("sim-log").firstChild.textContent.includes("LEC → Full wet"),"Wet restart");
  check(document.querySelector('[data-weather="Heavy rain"]').getAttribute("aria-pressed")==="true","Rain persists");
  click('[data-flag="RED"]');
  click("[data-restart-inters]");
  click('[data-action="box"]');
  check(element("sim-log").firstChild.textContent.includes("Intermediates required") &&
        element("sim-log").firstChild.textContent.match(/→ Intermediate/g)?.length===20 &&
        !document.querySelector('[data-restart-inters]') &&
        element("sim-command").querySelector('[data-tyre="WET"]'),"Restart order applies once to all twenty cars");
  while (document.querySelector('[data-action="stay"]')) click('[data-action="stay"]');
  check(element("sim-call").textContent.startsWith("Finished P"),"Finish the interactive race");
  click("#sim-rewind");
  click('[data-action="start"]');
  click("#sim-next");
  element("sim-slider").value=1;
  element("sim-slider").dispatchEvent(new Event("change",{bubbles:true}));
  check(element("sim-lap-detail").textContent.includes("Recorded lap 1"),"Review lap");
  check(element("sim-timing-title").textContent.includes("Lap 1") &&
        element("sim-field").rows.length===20,"Recorded field available");
  click("#sim-live");
  check(element("sim-lap-number").textContent.startsWith("Lap 2 /"),"Restore current lap");
  element("sim-slider").value=element("sim-slider").max;
  element("sim-slider").dispatchEvent(new Event("change",{bubbles:true}));
  check(element("sim-call").textContent.includes("BOX NOW"),"Seek stops at pit call");
  function reviewFirstLap() {
    element("sim-slider").value = "1";
    element("sim-slider").dispatchEvent(new Event("change",{bubbles:true}));
    check(element("sim-phase").textContent.includes("Recorded lap"),"Entered history");
  }
  reviewFirstLap();
  const confirm = window.confirm;
  window.confirm = () => false; // Embedded viewers may suppress browser dialogs.
  click("#sim-end");
  check(element("sim-call").textContent.includes("Race ended") &&
        !element("sim-call").closest(".pit-main").hidden,"End race directly from history");
  click("#sim-rewind");
  click('[data-action="start"]');
  click("#sim-next");
  reviewFirstLap();
  element("sim-circuit").value="Las Vegas";
  element("sim-circuit").dispatchEvent(new Event("change",{bubbles:true}));
  check(element("sim-title").textContent.includes("Las Vegas") &&
        element("sim-lap-number").textContent==="Lap 1 / 50","Switch circuit directly from history");
  click('[data-action="start"]');
  click("#sim-next");
  reviewFirstLap();
  click("#sim-rewind");
  check(!element("sim-events").hidden && element("sim-slider").disabled,"Reset directly from history");
  window.confirm=confirm;

  function gridRange(circuit, tyre) {
    element("sim-circuit").value = circuit;
    element("sim-circuit").dispatchEvent(new Event("change", {bubbles:true}));
    click('[data-tyre="'+tyre+'"]');
    return element("sim-command").textContent;
  }
  check(gridRange("Las Vegas","MEDIUM").includes("One stop stays ahead across this range"),
    "Vegas green pit cost supports the one-stop throughout its local range");
  check(gridRange("Zandvoort","MEDIUM").includes("break even within this range"),
    "A close comparison explains the change of ranking");
  check(gridRange("Melbourne","MEDIUM").includes("Too few matched green stops"),
    "Missing local measurements do not produce a numerical range");

  const tracks = records("simTracks"), drivers = records("simDrivers");
  let decisions = 0;
  const counts = {};
  for (const track of tracks) {
    let seed = 17;
    const random = () => ((seed = (1664525*seed+1013904223)>>>0)/4294967296);
    const race = engine.makeRace(track,drivers,random);
    const model = engine.planner(track,"Dry");
    const me = race.cars.find(c => c.driver === race.player);
    me.tyre = engine.startingPlan(race,model)[0].tyre;
    const plan = model.plannedStints(1,Number(track.laps),me.tyre,true);
    const stops = plan.length-1;
    counts[stops] = (counts[stops] || 0)+1;
    if (["Las Vegas","Monza","Miami"].includes(track.circuit)) check(stops===1,track.circuit+" green plan");
    if (track.circuit==="Sakhir") check(stops===2,"Bahrain should still reward a second stop");
    me.used = [me.tyre];
    race.stage = "running";
    while (race.stage !== "finished") {
      if (race.lap === 4) {
        race.events.flag = "SC";
        race.events.forced.add("NOR");
      }
      const before = JSON.stringify(race.cars);
      const call = engine.recommendation(race,model);
      check(before===JSON.stringify(race.cars),"Preview changed a car");
      check(Number.isFinite(call.cost),"Feasible plan at "+track.circuit+" lap "+race.lap);
      const timeline = call.stints.flatMap(s => Array.from({length:s.end-s.start+1},(_,i) => s.start+i));
      check(timeline.length===Number(track.laps)-race.lap+1 && timeline.every((n,i) => n===race.lap+i),"Continuous tyre plan");
      const shouldBox = race.lap===call.lap;
      if (race.events.flag === "SC") {
        // Independent, common-clock calculation of the no-compression scenario.
        const probe = structuredClone(race);
        const starts = new Map(probe.cars.map(c => [c.driver,c.time]));
        engine.commit(probe,model,model.choices[0]);
        const stopList = new Set(probe.log.at(-1).stops.map(s => s.driver));
        const hypothetical = probe.cars.map(c => ({...c,time:starts.get(c.driver)+
          (stopList.has(c.driver) ? Number(track.loss_SC) : 0)}));
        const rank = engine.order(hypothetical).findIndex(c => c.driver === race.player)+1;
        check(rank === call.immediate.heldGapPosition,"Same SC pit decisions with the opening gaps held");
      }
      const {range,carAhead,carBehind} = call.immediate;
      const showsRange = race.events.flag === "GREEN" && race.lap < Number(track.laps) && Number(track.green_pits) >= 5;
      check(Boolean(range) === showsRange,"Local pit range requires a supported green stop");
      if (range) check(range[0] <= call.boxNow && call.boxNow <= range[1],"Median rejoin inside range");
      engine.commit(race,model,shouldBox ? call.tyre : null);
      if (shouldBox) {
        const lap = race.log.at(-1);
        check(lap.position===call.position,"Pit exit differs from the preview");
        check(lap.field[lap.position-2]?.driver === carAhead && lap.field[lap.position]?.driver === carBehind,
          "Projected neighbours differ from the committed order");
      } else if (call.immediate.stayPosition !== undefined) {
        check(race.log.at(-1).position === call.immediate.stayPosition,"Stay-out forecast matches committed order");
      }
      check(race.cars.every(c => Number.isFinite(c.time) && c.age>=0),"Invalid race clock or tyre age");
      decisions++;
    }
    check(!engine.needsChange(me),"Recommended strategy missed the second compound");
  }
  const vegas = tracks.find(t => t.circuit==="Las Vegas");
  const vegasModel = engine.planner(vegas,"Dry");
  check(engine.restartPlan(vegasModel,1,50,[],"HARD").needsAnother &&
        !engine.restartPlan(vegasModel,1,50,["MEDIUM"],"HARD").needsAnother &&
        !Number.isFinite(engine.restartPlan(vegasModel,50,50,["HARD"],"HARD").cost),
        "Distinguish a fitted but unraced tyre, a raced compound and an impossible final-lap choice");
  const race = engine.makeRace(vegas,drivers,() => .5);
  const me = race.cars.find(c => c.driver===race.player);
  me.tyre = engine.startingPlan(race,vegasModel)[0].tyre;
  me.used = [me.tyre];
  race.stage = "running";
  const vegasCall = engine.recommendation(race,vegasModel);
  check(vegasCall.stints.length===2,"Displayed Vegas green plan");
  const rainRace = structuredClone(race);
  while (rainRace.lap < 17) engine.commit(rainRace,vegasModel,null);
  rainRace.weather = "Rain";
  const rainModel = engine.planner(vegas,"Rain");
  for (const [flag,single,both] of [["GREEN",4,8],["SC",2,6],["VSC",3,6]]) {
    rainRace.events.flag = flag;
    const p = engine.weatherPayback(rainRace,rainModel,"INTERMEDIATE");
    check(p.laps===single && p.lap===17+single && p.showerLaps===both,"Vegas rain payback under "+flag);
  }
  // One lap after the pit remains. A car already on its second dry compound can finish without stopping.
  rainRace.lap = Number(vegas.laps)-1;
  rainRace.events.flag = "GREEN";
  const rainCar = rainRace.cars.find(c=>c.driver===rainRace.player);
  Object.assign(rainCar,{used:["HARD","MEDIUM"],raced:["HARD","MEDIUM"],tyre:"MEDIUM",age:2});
  const late = engine.recommendation(rainRace,rainModel);
  check(late.lap===null && late.immediate.tyre==="INTERMEDIATE","Manual stop still offers a suitable wet set");
  const latePayback = engine.weatherPayback(rainRace,rainModel,late.immediate.tyre);
  check(latePayback.laps===null && latePayback.showerLaps===null,"No payback before the flag");
  rainRace.events.flag = "RED";
  check(engine.weatherPayback(rainRace,rainModel,"INTERMEDIATE")===null,"Restart has no paid pit stop");
  while (race.stage !== "finished") {
    const call = engine.recommendation(race,vegasModel);
    engine.commit(race,vegasModel,call.lap===race.lap ? call.tyre : null);
  }
  check(me.stops===1 && race.cars.every(c => c.stops===1),"Vegas medium starters finish on one stop");
  return tracks.length+" complete races, "+decisions+" decisions, green starting plan counts "+
    JSON.stringify(counts)+", Vegas "+me.start+" (selected "+vegasCall.stints[0].tyre+") / lap "+
    vegasCall.lap+" / "+vegasCall.tyre;
}
try {
  document.body.textContent = "SIMULATOR PASS "+checkSimulator();
} catch (error) {
  document.body.textContent = "SIMULATOR FAIL "+error.message;
}
