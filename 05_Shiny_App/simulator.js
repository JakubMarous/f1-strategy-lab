function mountRaceSimulator(tracks, drivers) {
  const engine = RaceSimulator;
  const el = id => document.getElementById("sim-"+id);
  const tyreNames = {SOFT:"Soft", MEDIUM:"Medium", HARD:"Hard", INTERMEDIATE:"Intermediate", WET:"Full wet"};
  const flags = {SC:"Safety Car", VSC:"Virtual Safety Car", RED:"Red flag / restart"};
  const token = t => '<span class="tyre-token"><i class="'+t+'"></i>'+tyreNames[t]+'</span>';
  const metric = (name,value) => '<div><small>'+name+'</small><strong>'+value+'</strong></div>';
  const button = (action,label,primary=false) => '<button data-action="'+action+'"'+
    (primary ? ' class="primary"' : '')+'>'+label+'</button>';
  let race, model, opening, call, boxTyre;
  let review = null, initialGrid, stopped = false;
  const player = () => race.cars.find(c => c.driver === race.player);
  const setTrack = () => tracks.find(t => t.circuit === el("circuit").value);
  function chooseStart(tyre, car = player()) {
    car.tyre = car.start = tyre;
    car.used = [tyre];
  }
  function reset(random = Math.random, driver) {
    race = engine.makeRace(setTrack(),drivers,random);
    if (driver) race.player = driver;
    model = engine.planner(race.track,race.weather);
    opening = engine.startingPlan(race,model);
    chooseStart(opening[0].tyre);
    initialGrid = structuredClone(race);
    review = null;
    stopped = false;
    boxTyre = null;
    render();
  }
  function tyreButtons(choices, selected) {
    return choices.map(t => '<button data-tyre="'+t+'" aria-pressed="'+(selected===t)+'">'+token(t)+'</button>').join("");
  }
  function pitLossRange(track, tyreGain) {
    const n = Number(track.green_pits);
    if (!(n >= 5)) return '<p>Too few matched green stops here to show a local pit-loss range.</p>';
    const low = Number(track.green_p25_s), high = Number(track.green_p75_s);
    const result = tyreGain < low ? 'One stop stays ahead across this range.' :
      tyreGain > high ? 'Two stops stay ahead across this range.' :
      'The plans break even within this range.';
    const races = Number(track.green_pit_races);
    return '<p>Middle 50% of estimated green pit losses here: '+low.toFixed(1)+'–'+high.toFixed(1)+
      ' s ('+n+' matched stops in '+races+(races===1 ? ' race' : ' races')+'). '+result+'</p>';
  }
  function immediateRejoin() {
    if (race.events.flag === "RED") return (race.events.requireInters ? "Race control requires intermediates for this restart. " : "")+
      "Tyre changes during this suspension keep restart order. ";
    if (race.lap === Number(race.track.laps)) return "";
    const {position, carAhead, carBehind, range, stayPosition, heldGapPosition} = call.immediate;
    const neighbours = [carAhead && "behind "+carAhead, carBehind && "ahead of "+carBehind].filter(Boolean);
    let text = "Stay out: P"+stayPosition+". Box this lap: P"+position+" at lap end, "+neighbours.join(" and ")+". ";
    if (heldGapPosition !== undefined) text += "If SC gaps hold for this lap: box to P"+heldGapPosition+". ";
    if (race.events.flag === "VSC") text += "VSC holds gaps fixed before pit losses. ";
    if (range) {
      const places = range[0] === range[1] ? "P"+range[0] : "P"+range[0]+"–P"+range[1];
      text += "With your pit loss in the local middle 50%: "+places+". ";
    }
    return text;
  }
  function gridCommands() {
    let comparison = "";
    if (race.weather==="Dry" && race.events.flag==="GREEN") {
      const loss = Number(race.track.loss_GREEN);
      const c = engine.compareDryStops(model,Number(race.track.laps),player().tyre,loss);
      comparison = '<details><summary>One stop versus two</summary><p>Under green, the extra set saves '+
        c.tyreGain.toFixed(1)+' s of running time and the extra stop costs '+loss.toFixed(1)+' s. '+
        (c.netGain>0 ? 'Two stops' : 'One stop')+' ahead by '+Math.abs(c.netGain).toFixed(1)+
        ' s before traffic.</p>'+[c.one,c.two].map(p=>'<p>'+p.route.map(t=>tyreNames[t]).join(' → ')+
          ' · pit on lap '+p.stops.join(' and ')+'</p>').join('')+pitLossRange(race.track,c.tyreGain)+'</details>';
    }
    el("command").innerHTML = '<h2>Start setup</h2><p>Drive as '+player().name+
      ' or select another driver on the grid.</p><div class="sim-field"><span>Your starting tyre</span><div class="sim-options">'+
      tyreButtons(model.choices,player().tyre)+'</div></div>'+comparison+'<div class="sim-actions">'+button("start","Start race",true)+'</div>';
  }
  function lapCommands() {
    const canBox = race.lap < Number(race.track.laps) || race.events.flag === "RED";
    const tyre = boxTyre || call.immediate.tyre;
    const payback = canBox && engine.weatherPayback(race,model,tyre);
    let weatherNote = "";
    if (payback) {
      const outcome = payback.lap === null ? "does not recover the pit loss before the finish" :
        "recovers the pit loss after "+payback.laps+" more "+(payback.laps===1 ? "lap" : "laps")+" (lap "+payback.lap+")";
      weatherNote = '<p class="note">'+tyreNames[tyre]+' versus keeping '+tyreNames[player().tyre]+
        ': '+payback.loss.toFixed(1)+' s to pit. The tyre gain '+outcome+
        ', assuming steady weather, green laps ahead and no further stops.</p>';
      if (payback.returnLoss !== null) {
        const both = payback.showerLaps === null ? 'Too few laps remain to recover both stops before switching back.' :
          'Both stops are recovered after '+payback.showerLaps+' complete '+(payback.showerLaps===1 ? 'lap' : 'laps')+' in the rain.';
        weatherNote += '<p class="note">Short shower with a return to slicks: another '+
          payback.returnLoss.toFixed(1)+' s under green. '+both+'</p>';
      }
    }
    const advanceTo = Math.min(Number(race.track.laps),Math.max(race.lap+2,(call.lap || Number(race.track.laps))-2));
    const mayAdvance = advanceTo > race.lap+1 && race.events.flag === "GREEN" && !race.events.forced.size;
    const swap = race.events.flag === "RED";
    const mandated = swap && race.events.requireInters;
    let restartNote = "";
    if (swap) {
      const car = player();
      const plan = engine.restartPlan(model,race.lap,Number(race.track.laps),car.raced,tyre);
      const history = car.raced.length ? car.raced.map(t=>tyreNames[t]).join(", ") : "none yet";
      const obligation = plan.needsAnother ? "A different compound is still required." : "Compound requirement met.";
      const later = !Number.isFinite(plan.cost) ? "No later pit opportunity remains." :
        plan.nextLap === null ? "The model can run this set to the finish." :
        "Next planned stop on lap "+plan.nextLap+" ("+plan.furtherStops+" after the restart).";
      restartNote = '<p class="note">Already raced: '+history+'. With fresh '+tyreNames[tyre]+
        ' at the restart: '+obligation+' '+later+'</p>';
    }
    el("command").innerHTML = '<h2>Your decision</h2><p>'+player().name+' · '+token(player().tyre)+
      ' · '+player().age+' laps on this set</p>'+(canBox ? '<div class="sim-field"><span>'+
      (swap ? 'Restart set' : 'Set for a stop this lap')+'</span><div class="sim-options">'+tyreButtons(mandated ? ["INTERMEDIATE"] : engine.allTyres,tyre)+
      '</div></div>'+weatherNote+restartNote : '')+'<div class="sim-actions">'+
      (mandated && player().tyre !== "INTERMEDIATE" ? "" : button("stay",swap ? "Keep tyres & restart" :
      race.lap === Number(race.track.laps) ? "Take chequered flag" : "Stay out · next lap",call.lap !== race.lap))+
      (canBox ? button("box",swap ? "Change tyres & restart" : "Box this lap",call.lap === race.lap) : '')+'</div>'+
      (mayAdvance ? '<div class="sim-jump"><label>Stay out until lap <input id="sim-target" type="number" min="'+
        (race.lap+1)+'" max="'+race.track.laps+'" value="'+advanceTo+'"></label>'+button("advance","Advance")+'</div>' : '')+
      (engine.needsChange(player()) && race.lap === Number(race.track.laps)-1 ?
        '<p class="note">Last normal pit opportunity to use a second compound.</p>' : '');
  }
  function controls(field) {
    el("event-title").textContent = "Race events · Lap "+race.lap;
    el("rival-summary").textContent = "Rivals pitting this lap"+(race.events.forced.size ? " · "+[...race.events.forced].join(", ") : "");
    el("flags").innerHTML = Object.entries(flags).map(([v,label]) =>
      '<label><input type="checkbox" data-flag="'+v+'" '+(race.events.flag===v ? "checked" : "")+'>'+label+'</label>').join("")+
      (race.events.flag === "RED" ? '<label><input type="checkbox" data-restart-inters '+
        (race.events.requireInters ? "checked" : "")+'>Intermediates required for restart</label>' : "");
    el("weather").innerHTML = ["Dry","Rain","Heavy rain"].map(w => '<button data-weather="'+w+
      '" aria-pressed="'+(race.weather===w)+'">'+w+'</button>').join("");
    const canPit = race.lap < Number(race.track.laps) || race.events.flag === "RED";
    el("rival-list").innerHTML = field.filter(c => c.driver!==race.player).map(c =>
      '<label title="'+c.name+'"><input type="checkbox" data-rival="'+c.driver+'" '+
      (race.events.forced.has(c.driver) ? "checked " : "")+(canPit ? "" : "disabled")+'>'+c.driver+'</label>').join("");
  }
  function timing(field,grid) {
    el("timing-title").textContent = review!==null ? "Lap "+review+" · end order" : grid ? "Starting grid" : stopped ? "Order at race end" : race.stage==="finished" ? "Finish order" : "Live timing";
    el("count").textContent = field.length+" cars";
    el("gap-label").textContent = grid ? "Team" : "To leader";
    el("field").innerHTML = field.map((c,i) => '<tr class="'+(c.driver===race.player ? 'own-car' : '')+'"><td>'+
      String(i+1).padStart(2,"0")+'</td><td><span class="team-line" style="border-color:#'+c.colour+'">'+
      (grid ? '<button data-driver="'+c.driver+'" title="Drive as '+c.name+'">'+c.driver+'</button>' : c.driver)+
      '</span>'+(c.driver===race.player ? '<small class="you"> YOU</small>' : '')+'</td><td>'+token(c.tyre)+
      '</td><td>'+(grid ? c.team : i ? '+'+(c.time-field[0].time).toFixed(1)+' s' : 'Leader')+'</td></tr>').join("");
  }
  function timeline() {
    const length = Number(race.track.laps), running = race.stage==="running";
    const live = Math.min(race.lap,length), lap = review ?? (stopped ? Math.max(1,race.log.length) : live);
    el("lap-number").textContent = "Lap "+lap+" / "+length;
    el("slider").max = length;
    el("slider").value = lap;
    el("slider").disabled = race.stage==="grid";
    el("next").disabled = !running && review===null;
    el("next").textContent = running && review===null ? "Next lap · stay out" : "Next lap";
    if (review!==null) el("phase").textContent = "Race simulator / Recorded lap";
    el("end").disabled = !running;
    el("rewind").disabled = race.stage==="grid";
    el("live").hidden = review===null;
    el("live").textContent = running ? "Return to live lap" : "Race summary";
    el("axis").innerHTML = "<span>1</span><span>"+length+"</span>";
    const intervals = [], pits = [];
    for (const entry of race.log) {
      if (entry.flag!=="GREEN") {
        const last = intervals.at(-1);
        if (last && last.label===entry.flag && last.end===entry.lap-1) last.end=entry.lap;
        else intervals.push({start:entry.lap,end:entry.lap,label:entry.flag});
      }
      if (entry.stops.length) pits.push({start:entry.lap,end:entry.lap,label:entry.stops.map(s=>s.driver).join(", ")});
    }
    if (race.stage!=="finished" && race.events.flag!=="GREEN")
      intervals.push({start:race.lap,end:race.lap,label:race.events.flag+" (selected)"});
    const plans = [];
    if (race.stage!=="finished" && call.lap!==null) {
      plans.push({start:call.lap,end:call.lap,label:"Box · "+tyreNames[call.tyre]});
      for (const stint of call.stints.slice(1)) {
        const stop = stint.start-1;
        if (stop>call.lap) plans.push({start:stop,end:stop,label:"Box · "+tyreNames[stint.tyre]});
      }
    }
    function lane(name,items) {
      const markers = items.map(m => '<button data-mark="'+m.start+'" title="Lap '+m.start+' · '+m.label+
        '" aria-label="Lap '+m.start+' · '+m.label+'" style="left:'+100*(m.start-1)/length+'%;width:'+
        100*(m.end-m.start+1)/length+'%"></button>').join("");
      return '<div class="lap-lane"><b>'+name+'</b><small>'+
        items.map(m => (m.start===m.end ? m.start : m.start+'–'+m.end)+' '+m.label).join(' · ')+'</small><div class="lap-track">'+markers+'</div></div>';
    }
    el("marks").innerHTML = lane("Flags",intervals)+lane("Pit stops",pits)+lane("Live plan",plans);
    const row = review===null ? null : race.log[review-1];
    el("lap-detail").textContent = row ? "Recorded lap "+row.lap+" · "+row.flag+" · "+row.weather+" · finished lap P"+row.position+
      " · "+(row.stops.map(s=>s.driver+" → "+tyreNames[s.tyre]).join(", ") || "No stops") :
      running ? "Move forward to stay out until the selected lap or the next box call. Move back to inspect recorded laps." : "";
    el("events").hidden = review!==null || race.stage==="finished";
    el("panel").querySelector(".pit-main").hidden = review!==null;
    if (row) timing(row.field,false);
  }
  function seek(target) {
    if (race.stage==="grid") return;
    if (target<race.lap && target<=race.log.length) review=target;
    else {
      review=null;
      while (race.stage==="running" && race.lap<target && call.lap!==race.lap) {
        engine.commit(race,model,null);
        boxTyre=null;
        if (race.stage==="running") call=engine.recommendation(race,model);
      }
    }
    render();
  }
  el("slider").oninput = () => { el("lap-number").textContent="Lap "+el("slider").value+" / "+race.track.laps; };
  el("slider").onchange = () => seek(Number(el("slider").value));
  el("marks").onclick = e => { if(e.target.dataset.mark) seek(Number(e.target.dataset.mark)); };
  el("live").onclick = () => { review=null; render(); };
  el("next").onclick = () => {
    if (review!==null) {
      review = review<race.log.length ? review+1 : null;
    } else if (race.stage==="running") {
      engine.commit(race,model,null);
      boxTyre=null;
    }
    render();
  };
  el("end").onclick = () => {
    stopped=true; review=null; race.stage="finished"; render();
  };
  el("rewind").onclick = () => {
    race=structuredClone(initialGrid); model=engine.planner(race.track,race.weather);
    opening=engine.startingPlan(race,model); stopped=false; review=null; boxTyre=null; render();
  };
  function render() {
    const grid = race.stage === "grid", ended = race.stage === "finished";
    const field = engine.order(race.cars), pos = field.indexOf(player())+1, length = Number(race.track.laps);
    el("phase").textContent = grid ? "Race simulator / Starting grid" : ended ? (stopped ? "Race simulator / Ended early" : "Race simulator / Chequered flag") :
      "Race simulator / Lap "+race.lap+" of "+length+" / "+(flags[race.events.flag] || "Green flag");
    el("title").textContent = race.track.race;
    el("engineer").textContent = player().name+" / "+player().team;
    el("progress").style.width = (100*(race.lap-1)/length)+"%";
    el("events").hidden = ended;
    el("basis").textContent = "2024 Bahrain field, randomised using median opening-lap positions in 2024. Slick pace and wear use green-lap timing at the selected circuit. Green / SC / VSC pit losses: "+
      ["GREEN","SC","VSC"].map(s => Number(race.track["loss_"+s]).toFixed(1)+" s ("+race.track["source_"+s]+")").join(" / ")+
      ". Pace, grip, safety-car compression and traffic are simplified. Fresh sets are assumed available. Rejoin is estimated at lap end after the stop. Rivals choose their own stops unless you mark them. A red flag allows a tyre change before the restart. One dry compound throughout is flagged at the finish.";
    if (ended) {
      el("stints").replaceChildren();
      el("call").textContent = stopped ? "Race ended · P"+pos : "Finished P"+pos;
      el("metrics").innerHTML = metric("Starting position","P"+player().grid)+metric("Tyre changes",player().stops)+
        metric("Compounds used",player().used.map(t => tyreNames[t]).join(" / "));
      el("reason").textContent = stopped ? "Ended after "+race.log.length+" completed laps." : engine.needsChange(player()) ? "Dry tyre requirement missed. The running order is shown before any penalty." :
        "Race complete. Review the lap-by-lap decisions in the race log.";
      el("command").innerHTML = '<h2>Run it again</h2><div class="sim-actions">'+button("reset","Generate a new grid",true)+'</div>';
    } else {
      call = engine.recommendation(race,model);
      const changes = call.stints.length-1 + Number(race.events.flag==="RED" && call.lap===race.lap);
      el("stints").innerHTML = '<div class="stint-strip" aria-hidden="true">'+call.stints.map(s =>
        '<i class="'+s.tyre+'" style="flex:'+ (s.end-s.start+1)+'"></i>').join('')+'</div><div class="stint-labels">'+
        call.stints.map(s => tyreNames[s.tyre]+' '+s.start+'–'+s.end).join(' &nbsp; / &nbsp; ')+'</div>';
      el("call").textContent = grid ? "Start on "+tyreNames[opening[0].tyre] : call.lap === null ? "Stay out to the finish" :
        race.events.flag==="RED" && call.lap===race.lap ? "BOX NOW · "+tyreNames[call.tyre]+" at the restart" :
        (call.lap === race.lap ? "BOX NOW" : "Box on lap "+call.lap)+" · "+tyreNames[call.tyre];
      el("metrics").innerHTML = metric(grid ? "Grid slot" : "Running position","P"+pos)+
        metric(changes+" planned tyre change"+(changes===1 ? "" : "s"),call.lap ? "Next · lap "+call.lap : "None")+
        metric("Next set",call.lap ? token(call.tyre) : "Keep set")+
        metric(race.events.flag==="RED" && call.lap===race.lap ? "Restart position" : "Projected rejoin",call.position ? "P"+call.position : "-");
      const rivalNames = [...race.events.forced].join(", ");
      el("reason").textContent = grid ? "Starting tyre assumes "+race.weather.toLowerCase()+" conditions. The stop plan includes your opening-lap events." :
        (call.mandatoryMissed ? "No remaining normal stop can meet the dry tyre requirement. " : "")+
        immediateRejoin()+race.weather+" conditions assumed ahead."+
        (rivalNames ? " Pit call included: "+rivalNames+"." : "");
      if (grid) gridCommands();
      else lapCommands();
      controls(field);
    }
    const t = race.track;
    el("basis").textContent += " Historical tyre changes among dry finishers in races without a red flag: "+
      t.observed_zero+" with zero, "+t.observed_one+" with one, "+t.observed_two+" with two and "+t.observed_more+" with three or more.";
    timing(field,grid);
    timeline();
    el("history").hidden = !race.log.length;
    if (race.log.length) el("log").innerHTML = race.log.slice().reverse().map(l =>
      '<p><b>Lap '+l.lap+'</b> · P'+l.position+' · '+(flags[l.flag] || 'Green')+' · '+l.weather+
      (l.requireInters ? ' · Intermediates required' : '')+
      (l.stops.length ? ' · '+l.stops.map(s => s.driver+' → '+tyreNames[s.tyre]).join(', ') : ' · No stops')+'</p>').join("");
  }
  el("circuit").innerHTML = tracks.map(t => {
    const label = t.circuit === "Sakhir" ? "Bahrain (Sakhir)" : t.circuit;
    return '<option value="'+t.circuit+'">'+label+'</option>';
  }).join("");
  el("circuit").value = "Sakhir";
  el("circuit").onchange = () => reset();
  el("reset").onclick = () => reset();
  el("panel").addEventListener("change", e => {
    const {flag,rival} = e.target.dataset;
    if (flag) {
      race.events.flag = e.target.checked ? flag : "GREEN";
      race.events.requireInters = false;
      if (race.lap === Number(race.track.laps) && race.events.flag !== "RED") race.events.forced.clear();
    }
    else if (e.target.hasAttribute("data-restart-inters") && race.events.flag === "RED") {
      race.events.requireInters = e.target.checked;
      boxTyre = null;
    } else if (rival) {
      if (e.target.checked) race.events.forced.add(rival);
      else race.events.forced.delete(rival);
    } else return;
    render();
  });
  el("panel").addEventListener("click", e => {
    const b = e.target.closest("button");
    if (!b) return;
    const {driver,tyre,weather,action} = b.dataset;
    if (driver && driver !== race.player) {
      chooseStart(race.weather==="Dry" ? player().drawnTyre : model.choices[0]);
      race.player = driver;
      race.events.forced.delete(driver);
      chooseStart(opening[0].tyre);
    } else if (tyre && race.stage==="grid") chooseStart(tyre);
    else if (tyre) boxTyre = tyre;
    else if (weather) {
      race.weather = weather;
      model = engine.planner(race.track,weather);
      if (race.stage==="grid") {
        opening = engine.startingPlan(race,model);
        for (const car of race.cars) chooseStart(weather==="Dry" ? car.drawnTyre : model.choices[0],car);
        chooseStart(opening[0].tyre);
      }
      boxTyre = null;
    } else if (action==="start") { initialGrid=structuredClone(race); race.stage = "running"; }
    else if (action==="box" || action==="stay" || action==="advance") {
      if (action === "advance" && (!el("target").value || !el("target").reportValidity())) return;
      const target = action === "advance" ? el("target").valueAsNumber : race.lap+1;
      do { engine.commit(race,model,action==="box" ? boxTyre || call.immediate.tyre : null); }
      while (race.stage !== "finished" && race.lap<target);
      boxTyre = null;
    } else if (action==="reset") { reset(); return; }
    else return;
    render();
  });
  if (new URLSearchParams(location.search).get("demo")==="vegas") {
    el("circuit").value="Las Vegas";
    let seed=17;
    reset(() => ((seed=(1664525*seed+1013904223)>>>0)/4294967296), "LEC");
  } else reset();
}
