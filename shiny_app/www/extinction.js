// Pollinia — co-extinction cascade animation (HTML5 canvas).
// The server sends the network, the pollinator removal order and, for each
// plant, the step at which its last partner disappears (plant_death_step()).
(function () {
  var D = null, step = 0, timer = null;
  var C = { live: "#257de0", plant: "#00a37a", dead: "#cfcfcf", edge: "rgba(37,125,224,0.18)", lost: "#f47230", ink: "#191919" };

  function canvas() { return document.getElementById("extCanvas"); }

  function draw() {
    var cv = canvas(); if (!cv || !D) return;
    var dpr = window.devicePixelRatio || 1, W = cv.clientWidth, H = cv.clientHeight;
    if (cv.width !== Math.round(W * dpr)) { cv.width = Math.round(W * dpr); cv.height = Math.round(H * dpr); }
    var ctx = cv.getContext("2d");
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    ctx.clearRect(0, 0, W, H);
    var pad = 18, yTop = 40, yBot = H - 40;
    var px = function (i) { return pad + (D.nPolls === 1 ? 0.5 : D.pollX[i] / (D.nPolls - 1)) * (W - 2 * pad); };
    var lx = function (i) { return pad + (D.nPlants === 1 ? 0.5 : D.plantX[i] / (D.nPlants - 1)) * (W - 2 * pad); };
    var removedAt = new Array(D.nPolls);
    for (var k = 0; k < D.order.length; k++) removedAt[D.order[k]] = k + 1;

    // edges still present
    ctx.lineWidth = 1; ctx.strokeStyle = C.edge;
    ctx.beginPath();
    for (var e = 0; e < D.edges.length; e++) {
      var pl = D.edges[e][0], po = D.edges[e][1];
      if (removedAt[po] <= step) continue;
      ctx.moveTo(px(po), yTop); ctx.lineTo(lx(pl), yBot);
    }
    ctx.stroke();

    var r1 = Math.max(1.5, Math.min(5, (W - 2 * pad) / D.nPolls / 2.2));
    var r2 = Math.max(2.5, Math.min(8, (W - 2 * pad) / D.nPlants / 2.2));
    for (var j = 0; j < D.nPolls; j++) {
      var gone = removedAt[j] <= step, justNow = removedAt[j] === step;
      ctx.fillStyle = justNow ? C.lost : (gone ? C.dead : C.live);
      ctx.beginPath(); ctx.arc(px(j), yTop, justNow ? r1 + 2 : r1, 0, 2 * Math.PI); ctx.fill();
    }
    var lost = 0;
    for (var i = 0; i < D.nPlants; i++) {
      var dead = D.death[i] <= step, now = D.death[i] === step;
      if (dead) lost++;
      ctx.beginPath(); ctx.arc(lx(i), yBot, r2, 0, 2 * Math.PI);
      if (now) { ctx.fillStyle = C.lost; ctx.fill(); }
      else if (dead) { ctx.strokeStyle = C.dead; ctx.lineWidth = 1.5; ctx.stroke(); }
      else { ctx.fillStyle = C.plant; ctx.fill(); }
    }
    ctx.fillStyle = "#666"; ctx.font = "12px system-ui, sans-serif";
    ctx.fillText("Pollinators", pad, 18); ctx.fillText("Plants", pad, H - 12);
    var st = document.getElementById("extStatus");
    if (st) {
      var last = step > 0 ? " — removed: " + D.pollNames[D.order[step - 1]] : "";
      st.textContent = step + " / " + D.nPolls + " pollinators removed, " + lost + " / " + D.nPlants + " plants extinct" + last;
    }
  }

  function stop() { if (timer) { clearInterval(timer); timer = null; } var b = document.getElementById("extPlay"); if (b) b.textContent = "Play"; }
  function play() {
    if (!D) return;
    if (timer) { stop(); return; }
    if (step >= D.nPolls) step = 0;
    var sp = +document.getElementById("extSpeed").value;
    document.getElementById("extPlay").textContent = "Pause";
    timer = setInterval(function () {
      step++; draw();
      if (step >= D.nPolls) stop();
    }, Math.max(15, 1000 / sp));
  }

  document.addEventListener("click", function (ev) {
    var id = ev.target && ev.target.id;
    if (id === "extPlay") play();
    if (id === "extStep" && D) { stop(); if (step < D.nPolls) step++; draw(); }
    if (id === "extReset") { stop(); step = 0; draw(); }
  });
  window.addEventListener("resize", draw);
  // redraw when the tab becomes visible (canvas has zero size while hidden)
  document.addEventListener("shown.bs.tab", function () { setTimeout(draw, 50); });

  function register() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) { setTimeout(register, 100); return; }
    Shiny.addCustomMessageHandler("extinction-data", function (msg) {
      stop(); D = msg; step = 0;
      ["plantX", "pollX", "order", "death", "plantNames", "pollNames"].forEach(function (k) { if (!Array.isArray(D[k])) D[k] = [D[k]]; });
      setTimeout(draw, 30);
    });
  }
  register();
})();
