// Draws the scroll graphics from data.js (built by data/build_data.R).
(() => {
  const D = window.CBEI;
  // side by side on laptops and phones held sideways, stacked otherwise
  const roomy = matchMedia("(min-width: 900px), (min-width: 640px) and (max-height: 520px)");
  const NS = "http://www.w3.org/2000/svg";
  const css = getComputedStyle(document.documentElement);
  const C = Object.fromEntries(["ink", "deep", "mid", "pale", "accent", "muted", "rule"].map(k => [k, css.getPropertyValue("--" + k).trim()]));
  const catColor = c => css.getPropertyValue("--" + c.toLowerCase()).trim();
  const cats = D.shares.map(d => d.category);
  const fmt = n => Math.round(n).toLocaleString("en-US");

  const el = (parent, tag, attrs = {}, text) => {
    const n = document.createElementNS(NS, tag);
    for (const k in attrs) n.setAttribute(k, attrs[k]);
    if (text !== undefined) n.textContent = text;
    parent.appendChild(n);
    return n;
  };
  const place = (n, x, y, s) => { n.style.transform = `translate(${x}px, ${y}px)` + (s === undefined ? "" : ` scale(${s})`); };

  function newSvg(id, label) {
    const box = document.getElementById(id);
    box.replaceChildren();
    const svg = el(box, "svg", { role: "img", "aria-label": label });
    return { svg, w: box.clientWidth, h: box.clientHeight };
  }

  // ---------- Hover ----------
  // works with a mouse, a tap, or the keyboard
  // scrolling moves shapes under a still mouse, so hover waits until the mouse itself moves
  let current = null, scrolledAt = -1e4;
  const rest = () => { if (current) { const off = current.off; current = null; off(); } };
  addEventListener("scroll", () => {
    scrolledAt = performance.now();
    document.body.classList.add("scrolling");
    rest();
  }, { passive: true });
  addEventListener("pointermove", e => {
    if (performance.now() - scrolledAt > 140 && (e.movementX || e.movementY)) document.body.classList.remove("scrolling");
  }, { passive: true, capture: true });
  function hover(node, on, off) {
    const start = () => { if (current && current.node === node) return; rest(); current = { node, off }; on(); };
    node.addEventListener("pointermove", () => { if (!document.body.classList.contains("scrolling")) start(); });
    node.addEventListener("click", start);
    node.addEventListener("pointerleave", () => { if (current && current.node === node) rest(); });
    if (node.hasAttribute("tabindex")) {
      node.addEventListener("focus", () => { if (node.matches(":focus-visible")) start(); });
      node.addEventListener("blur", () => { if (current && current.node === node) rest(); });
    }
  }
  // everything tagged with the same category stays bright while the rest fades
  function linkCategories(root, say = () => {}) {
    const all = [...root.querySelectorAll("[data-c]")];
    all.forEach(n => hover(n,
      () => { all.forEach(m => { m.style.opacity = m.dataset.c === n.dataset.c ? 1 : 0.18; }); say(n.dataset.c); },
      () => { all.forEach(m => { m.style.opacity = ""; }); say(null); }));
  }

  // white pictograms on a 24 by 24 grid
  const ICON = {
    car: "M3 16v-4l2-1 2-4h9l3 4 2 1v4h-2a2 2 0 0 1-4 0H9a2 2 0 0 1-4 0ZM8 8.5 6.9 11H11V8.500ZM12.500 8.500V11H17l-1.800-2.500Z",
    flame: "M12 3c1 3.500 5.500 5.500 5.500 10.500a5.500 5.500 0 0 1-11 0C6.500 11 8 9.500 8.700 7.700 9.500 9 10 9.700 10.700 10 11.500 8 11 5.500 12 3Z",
    factory: "M4 19V9l5 3V9l5 3V5h3l1 14ZM7 14.500v2h2v-2Zm4 0v2h2v-2Z",
    leaf: "M5 19c0-9 4-14 14-14 0 9-4 13-10 12.500L6.500 20ZM8 16c2-4 4.500-6 7.500-7.500C12 9.500 9 12 8 16Z",
    box: "M4 8l8-4 8 4-8 4ZM4 9.700l7.300 3.600V20L4 16.500ZM20 9.700l-7.300 3.600V20l7.300-3.500Z",
    drop: "M12 3.500c3 4.500 5.500 7 5.500 10.500a5.500 5.500 0 0 1-11 0C6.500 10.500 9 8 12 3.500Z",
    server: "M5 5h14v4H5ZM5 10h14v4H5ZM5 15h14v4H5ZM7 6.500v1h2v-1ZM7 11.500v1h2v-1ZM7 16.500v1h2v-1Z"
  };
  // center of the largest ring in a list of rings
  function center(rings) {
    const big = rings.reduce((a, b) => (a.length > b.length ? a : b));
    let A = 0, cx = 0, cy = 0;
    big.forEach((p, i) => {
      const q = big[(i + 1) % big.length], c = p[0] * q[1] - q[0] * p[1];
      A += c; cx += (p[0] + q[0]) * c; cy += (p[1] + q[1]) * c;
    });
    return [cx / (3 * A), cy / (3 * A)];
  }
  // label offsets (hundredths of a degree) for ZIPs whose center is too tight
  const nudge = { 94705: [.85, .35], 94709: [-.12, .1], 94703: [.12, .75], 94702: [-.08, -.35], 94704: [-.3, 0] };

  // Projects longitude/latitude into a box, keeping the aspect ratio.
  function project(points, box) {
    const kx = Math.cos(37.87 * Math.PI / 180);
    const xs = points.map(p => p[0] * kx), ys = points.map(p => -p[1]);
    const x0 = Math.min(...xs), x1 = Math.max(...xs), y0 = Math.min(...ys), y1 = Math.max(...ys);
    const k = Math.min(box.w / (x1 - x0), box.h / (y1 - y0));
    const ox = box.x + (box.w - k * (x1 - x0)) / 2, oy = box.y + (box.h - k * (y1 - y0)) / 2;
    return p => [(p[0] * kx - x0) * k + ox, (-p[1] - y0) * k + oy];
  }
  const line = pts => "M" + pts.map(p => p.map(n => n.toFixed(1)).join(",")).join("L") + "Z";

  // Fills a clipped shape with five wavy bands, each as wide as its share of emissions.
  function bands(parent, clip, x0, y0, W, H) {
    const wave = (f, y) => x0 + W * f + (f > 0 && f < 1 ? Math.sin((y - y0) / H * 5.2 + f * 2.4) * W * .055 : 0);
    const steps = Array.from({ length: 41 }, (_, i) => y0 - 4 + (H + 8) * i / 40);
    const g = el(parent, "g", { "clip-path": `url(#${clip})` });
    const mids = [];
    let a = 0;
    D.shares.forEach((d, i) => {
      const b = i === 4 ? 1 : a + d.share / 100, mid = (a + b) / 2;
      el(g, "path", { d: "M" + steps.map(y => `${wave(a, y)},${y}`).join("L") + "L" + [...steps].reverse().map(y => `${wave(b, y) + .6},${y}`).join("L") + "Z", fill: catColor(d.category), "data-c": d.category });
      mids.push(mid);
      a = b;
    });
    return { wave, mids };
  }

  // ---------- Cover: Berkeley filled with the five categories, sized by share ----------
  function drawCover() {
    const { svg, w, h } = newSvg("cover", "");
    const wide = roomy.matches;
    const box = wide ? { x: w * .55, y: h * .13, w: w * .39, h: h * .6 } : { x: w * .1, y: h * .09, w: w * .8, h: h * .42 };
    const px = project(D.outline.coordinates[0], box);
    const city = D.outline.coordinates[0].map(px), xs = city.map(p => p[0]), ys = city.map(p => p[1]);
    const x0 = Math.min(...xs), W = Math.max(...xs) - x0, y0 = Math.min(...ys), H = Math.max(...ys) - y0;
    el(el(el(svg, "defs"), "clipPath", { id: "city" }), "path", { d: line(city) });
    const lines = el(svg, "g"), { wave, mids } = bands(svg, "city", x0, y0, W, H);
    D.shares.forEach((d, i) => {
      const color = catColor(d.category), my = y0 + H * .68, mx = wave(mids[i], my), lw = Math.max(1.5, W * d.share / 100 * (wide ? .085 : .1));
      // streams in from the top of the page, and out toward the next section
      const topX = box.x + box.w / 2 + (i - 2) * box.w * (wide ? .3 : .26);
      el(lines, "path", { d: `M${topX},-10C${topX},${y0 * .9} ${mx},${y0 * .6} ${mx},${my}`, stroke: color, "stroke-width": lw, pathLength: 1, class: "draw", "data-c": d.category });
      if (wide) {
        // two drift off the left edge and three off the right, so nothing is cut by the end of the cover
        const left = i < 2, outX = left ? -40 : w + 40, outY = left ? h * (i ? .82 : .86) : h * [0, 0, .9, .865, .835][i];
        const startY = y0 + H * .8, sx = wave(mids[i], startY), turn = left ? Math.min(w * .3, 420) : (w - sx) * .75;
        el(lines, "path", { d: `M${sx},${startY}C${sx},${outY + (left ? 0 : 6)} ${left ? sx - w * .06 : sx + 20},${outY} ${left ? sx - turn : sx + turn},${outY}S${left ? w * .12 : w},${outY - h * .02} ${outX},${outY - h * (left ? .03 : .015)}`, stroke: color, "stroke-width": lw, pathLength: 1, class: "draw", "data-c": d.category });
      }
    });
    const zips = el(svg, "g", { class: "appear" });
    D.geo.features.forEach(q => q.geometry.coordinates.forEach(p => el(zips, "path", { d: line(p[0].map(px)), fill: "none", stroke: "#fff", "stroke-width": wide ? 1.5 : 1, "stroke-opacity": .9 })));
    const by = document.querySelector(".hero-text p"), name = by.dataset.name || (by.dataset.name = by.textContent);
    linkCategories(svg, c => { by.textContent = c ? `${c}: ${D.shares.find(d => d.category === c).share.toFixed(0)}% of estimated emissions` : name; });
  }

  // ---------- What counts: inside or outside the boundary ----------
  let B;
  function drawBoundary() {
    const { svg, w, h } = newSvg("boundary", "Illustration of Berkeley’s boundary with sources of emissions inside and outside it.");
    const small = w < 560, fs = small ? 11.5 : 15, r = small ? 13 : 25;
    const box = small ? { x: w * .18, y: h * .04, w: w * .62, h: h * .9 } : { x: w * .17, y: h * .03, w: w * .64, h: h * .94 };
    const px = project(D.outline.coordinates[0], box);
    const city = D.outline.coordinates[0].map(px);
    const cx0 = Math.min(...city.map(p => p[0])), cx1 = Math.max(...city.map(p => p[0]));
    const cy0 = Math.min(...city.map(p => p[1])), cy1 = Math.max(...city.map(p => p[1]));
    const at = (fx, fy) => [cx0 + fx * (cx1 - cx0), cy0 + fy * (cy1 - cy0)];
    const edge = el(svg, "path", { class: "fade", d: line(city), fill: "#eef2f9", stroke: C.mid, "stroke-width": 2, "stroke-dasharray": "7 5" });

    // nine ZIP tiles, pulled slightly apart
    const zips = el(svg, "g", { class: "late", style: `transform-origin:${(cx0 + cx1) / 2}px ${(cy0 + cy1) / 2}px` });
    const names = [];
    D.geo.features.forEach(f => {
      const rings = f.geometry.coordinates.map(p => p[0].map(px)), [cx, cy] = center(rings);
      el(zips, "path", { class: "tile", d: rings.map(r => line(r.map(p => [cx + (p[0] - cx) * .94, cy + (p[1] - cy) * .94]))).join("") });
      const n = nudge[f.properties.zip] || [0, 0], k = (cx1 - cx0) / 10;
      names.push([f.properties.zip, cx + n[0] * k, cy + n[1] * k]);
    });
    names.forEach(([t, x, y]) => el(zips, "text", { x, y: y + 5, "text-anchor": "middle", "font-size": small ? 10 : 16, "font-weight": 700, style: "fill:#fff;pointer-events:none" }, t));

    const home = at(.47, .53);
    const links = el(svg, "g", { class: "fade" });
    const dots = el(svg, "g");
    // inside sources, then outside sources; `to` is where local industry moves
    const src = [
      { i: "car", t: "Driving", tip: "Driving: gas burned on Berkeley streets.", c: "Transportation", p: at(.5, .2), inside: true },
      { i: "flame", t: "Heating", tip: "Heating: natural gas burned in Berkeley homes.", c: "Housing", p: at(.22, .6), inside: true },
      { i: "factory", t: "Industry", tip: "Industry: local production that can move away.", c: "Goods", p: at(.72, .74), inside: true, to: [w * .9, h * .82] },
      { i: "leaf", t: "Farms", tip: "Farms: food grown elsewhere and eaten in Berkeley.", c: "Food", p: [w * .09, h * .2] },
      { i: "box", t: "Factories", tip: "Factories: clothing, furniture, and other goods made elsewhere.", c: "Goods", p: [w * .88, h * .16] },
      { i: "drop", t: "Refineries", tip: "Refineries: fuel produced elsewhere for local cars.", c: "Transportation", p: [w * .1, h * .84] },
      { i: "server", t: "Data centers", tip: "Data centers: electricity behind online services.", c: "Services", p: [w * .91, h * .5] }
    ];
    const def = el(svg, "defs"), tip = k => el(def, "marker", { id: "tip-" + k, viewBox: "0 0 8 8", refX: 7, refY: 4, markerWidth: 7, markerHeight: 7, orient: "auto" });
    cats.forEach(k => el(tip(k), "path", { d: "M0,0L8,4L0,8Z", fill: catColor(k) }));
    src.filter(s => !s.inside || s.to).forEach(s => {
      const [x, y] = s.to || s.p, dx = home[0] - x, dy = home[1] - y, len = Math.hypot(dx, dy);
      const a = [x + dx / len * (r + 5), y + dy / len * (r + 5)], gap = small ? 18 : 30;
      const b = [home[0] - dx / len * gap, home[1] - dy / len * gap];
      s.link = el(links, "path", { class: "fade", d: `M${a}Q${(a[0] + b[0]) / 2 - dy * .08},${(a[1] + b[1]) / 2 + dx * .08} ${b}`, fill: "none", stroke: catColor(s.c), "stroke-width": small ? 2 : 3, "marker-end": `url(#tip-${s.c})` });
    });
    src.forEach(s => {
      s.g = el(dots, "g", { class: "move" });
      s.pop = el(s.g, "g", { class: "pop" });
      s.dot = el(s.pop, "circle", { r, class: "move" });
      el(s.pop, "path", { d: ICON[s.i], fill: "#fff", "fill-rule": "evenodd", transform: `scale(${r / 17}) translate(-12 -12)` });
      el(s.g, "text", { y: r + fs + 2, "text-anchor": "middle", "font-size": fs, "font-weight": 600 }, s.t);
    });
    const hg = el(dots, "g", { class: "move" }), u = small ? .8 : 1.3;
    el(hg, "path", { d: `M${-13 * u},0L0,${-12 * u}L${13 * u},0H${9 * u}V${11 * u}H${-9 * u}V0Z`, fill: C.deep });
    place(hg, home[0], home[1]);

    const note = document.querySelector("#what .note"), plain = "Illustration only. Locations and sizes are not data.";
    src.forEach(s => hover(s.g,
      () => { src.forEach(o => { o.pop.style.transform = o === s ? "scale(1.3)" : ""; o.g.style.opacity = o === s ? 1 : 0.35; if (o.link) o.link.style.opacity = o === s ? 1 : 0.12; }); note.textContent = s.tip; },
      () => { src.forEach(o => { o.pop.style.transform = ""; o.g.style.opacity = ""; if (o.link) o.link.style.opacity = ""; }); note.textContent = plain; }));
    B = view => {
      const cons = view === "consumption", last = view === "zips";
      links.style.opacity = cons ? 1 : 0;
      edge.style.opacity = last ? 0 : 1;
      zips.style.opacity = last ? 1 : 0;
      zips.style.transform = last ? "scale(1.25)" : "none";
      dots.style.transition = "opacity .5s"; dots.style.opacity = last ? 0 : 1; dots.style.pointerEvents = last ? "none" : "";
      src.forEach(s => {
        const gone = s.to && view !== "production", p = gone ? s.to : s.p;
        place(s.g, p[0], p[1]);
        s.dot.style.fill = cons || (s.inside && !gone) ? catColor(s.c) : "#9fb0be";
      });
      hg.style.opacity = cons ? 1 : 0;
      document.querySelectorAll("#what .key, #what .note").forEach(n => { n.style.visibility = last ? "hidden" : "visible"; });
    };
  }

  // ---------- One ZIP code's estimate, as a flow ----------
  const perHousehold = z => cats.reduce((a, c) => a + z.dollars[c] * D.intensity[c], 0);
  let flow;
  function drawFlow() {
    const z = D.zips.find(q => q.zip === "94708"), total = perHousehold(z), size = z.population / z.households;
    const { svg, w, h } = newSvg("flow", `Flow chart. Median income of $${fmt(z.income)} leads to spending in five categories, which is multiplied by emissions per dollar: `
      + cats.map(c => `${c}, $${fmt(z.dollars[c])} times ${D.intensity[c]} is ${fmt(z.dollars[c] * D.intensity[c])} kg`).join("; ")
      + `. The total is ${fmt(total)} kg per household, or ${fmt(z.kgPc)} kg per person.`);
    const small = w < 560, fs = small ? 11 : 15.5, W = Math.min(w * .74, 640), x0 = (w - W) / 2;
    const y = f => f * h, col = i => w * (i + .5) / 5;
    const spend = cats.reduce((a, c) => a + z.dollars[c], 0);
    const text = (p, x, yy, t, o = {}) => el(p, "text", { x, y: yy, "text-anchor": "middle", "font-size": fs, ...o }, t);
    const parts = [1, 2, 3, 4].map(() => el(svg, "g", { class: "late" }));
    // a ribbon from [x, y] to [x, y], and the line that runs down its middle
    const ribbon = (p, xa, wa, ya, xb, wb, yb, fill) => {
      const m = (ya + yb) / 2;
      el(p, "path", { d: `M${xa},${ya}C${xa},${m} ${xb},${m} ${xb},${yb}H${xb + wb}C${xb + wb},${m} ${xa + wa},${m} ${xa + wa},${ya}Z`, fill });
    };

    // 1. income
    el(parts[0], "rect", { x: x0, y: 0, width: W, height: y(.12), rx: 4, fill: C.deep });
    text(parts[0], w / 2, y(.06) + fs * .36, `ZIP 94708: $${fmt(z.income)} median income`, { "font-weight": 700, style: "fill:#fff", "font-size": small ? 12.5 : 18 });

    let a = x0, b = x0;
    cats.forEach((c, i) => {
      const usd = z.dollars[c], kg = usd * D.intensity[c], ws = W * usd / spend, wk = W * kg / total, cx = col(i);
      const sw = Math.min(ws, w / 5 - 8), kw = Math.min(wk, w / 5 - 8);
      // 2. spending
      const spendG = el(parts[1], "g", { "data-c": c }), carbonG = el(parts[2], "g", { "data-c": c });
      ribbon(spendG, a, ws, y(.12), cx - sw / 2, sw, y(.3), catColor(c));
      text(spendG, cx, y(.3) + fs * 1.4, small && c === "Transportation" ? "Transport" : c, { "font-weight": 650 });
      text(spendG, cx, y(.3) + fs * 2.65, "$" + fmt(usd));
      // 3. carbon
      const t0 = y(.3) + fs * 3.3, t1 = y(.55), pill = small ? 40 : 62, ph = fs * 1.7;
      ribbon(carbonG, cx - sw / 2, sw, t0, cx - kw / 2, kw, t1, catColor(c));
      el(carbonG, "rect", { x: cx - pill / 2, y: (t0 + t1) / 2 - ph / 2, width: pill, height: ph, rx: ph / 2, fill: "#fff" });
      text(carbonG, cx, (t0 + t1) / 2 + fs * .36, "× " + D.intensity[c].toFixed(2), { "font-weight": 700 });
      text(carbonG, cx, t1 + fs * 1.35, fmt(kg) + " kg", { "font-weight": 700 });
      ribbon(carbonG, cx - kw / 2, kw, t1 + fs * 2, b, wk, y(.78), catColor(c));
      a += ws; b += wk;
    });
    el(parts[2], "rect", { x: x0, y: y(.78), width: W, height: y(.1), fill: C.accent });
    const whole = text(parts[2], w / 2, y(.83) + fs * .36, `${fmt(total)} kg per household`, { "font-weight": 700, style: "fill:#fff", "font-size": small ? 12.5 : 18 });

    // 4. residents: the household total cut into one piece per resident
    const one = W / size, P = parts[3];
    el(P, "rect", { x: x0, y: y(.78), width: W, height: y(.1), fill: "#d5dde3" });
    el(P, "rect", { x: x0, y: y(.78), width: one, height: y(.1), fill: C.accent });
    for (let n = 0; n < size; n++) {
      if (n) el(P, "line", { x1: x0 + one * n, x2: x0 + one * n, y1: y(.78), y2: y(.88), stroke: "#ffffff", "stroke-width": 4 });
      const pw = Math.min(one, W - one * n), px = x0 + one * n + pw / 2, r = y(.1) * .17, py = y(.78);
      el(P, "circle", { cx: px, cy: py + y(.1) * .3, r, fill: n ? "#7b8a96" : "#fff" });
      el(P, "path", { d: `M${px - r * 1.8},${py + y(.1) * .88}Q${px - r * 1.8},${py + y(.1) * .52} ${px},${py + y(.1) * .52}T${px + r * 1.8},${py + y(.1) * .88}Z`, fill: n ? "#7b8a96" : "#fff" });
    }
    el(P, "text", { x: x0, y: y(.985), "font-size": small ? 18 : 30, style: "font-family:var(--body)" }, fmt(z.kgPc) + " kg per person");

    linkCategories(svg);

    const terms = document.querySelectorAll("#how .eq .t");
    flow = v => {
      terms.forEach(n => n.classList.toggle("on", +n.dataset.t === v));
      // upcoming parts show faintly
      parts.forEach((p, i) => { p.style.opacity = v > i ? 1 : i === 3 ? 0 : 0.1; });
      whole.style.opacity = v > 3 ? 0 : 1;
    };
  }

  // ---------- Carbon receipt ----------
  let secs, stripes;
  function drawReceipt() {
    const box = document.getElementById("receipt");
    const row = (a, b) => `<div class="row"><span>${a}</span><span>${b}</span></div>`;
    const more = c => {
      const rest = D.items.filter(t => t.category === c).slice(2);
      return `<div class="row more"><span>${rest.length} other items</span><span>${fmt(rest.reduce((s, t) => s + t.kgPc, 0))}</span></div>`;
    };
    // barcode: stripes of each category add up to its share of emissions
    const widths = [3, 1, 2, 1, 4, 1, 1, 2, 3, 1, 2, 2];
    const code = D.shares.map(d => {
      const n = Math.max(4, Math.round(d.share / 2.2) * 2), ws = Array.from({ length: n }, (_, i) => widths[i % widths.length]);
      const sum = ws.reduce((x, y) => x + y);
      return ws.map((v, i) => `<i data-c="${d.category}" style="width:${v / sum * d.share}%;background:${i % 2 ? "transparent" : catColor(d.category)}"></i>`).join("");
    }).join("");
    box.innerHTML = `<div class="slip"><p class="top"><b>CARBON RECEIPT</b>Berkeley, CA</p>`
      + D.shares.map(d => `<div class="sec${["Goods", "Services"].includes(d.category) ? " dark" : ""}" data-c="${d.category}" style="--cat:${catColor(d.category)}">${row(d.category, fmt(d.kgPc) + " kg")}<div class="items"><div>`
        + D.items.filter(t => t.category === d.category).map(t => row(t.item, fmt(t.kgPc))).join("") + more(d.category) + "</div></div></div>").join("")
      + `<div class="row total"><span>TOTAL CO₂e</span><span>${fmt(D.cityPerCapita)} kg</span></div><div class="code" aria-hidden="true">${code}</div></div>`;
    const slip = box.querySelector(".slip");
    const fit = () => slip.style.setProperty("--fit", Math.min(1, (box.clientHeight - 14) / (slip.offsetHeight + 10)));
    new ResizeObserver(fit).observe(slip); fit();
    secs = [...box.querySelectorAll(".sec")]; stripes = [...box.querySelectorAll(".code i")];
    // pointing at a category shows its share and lights up its part of the barcode
    [...secs, ...stripes].forEach(n => hover(n,
      () => {
        const c = n.dataset.c, s = secs.find(s => s.dataset.c === c);
        s.classList.add("peek"); s.querySelector(".row span + span").textContent = D.shares.find(d => d.category === c).share.toFixed(1) + "%";
        box.querySelector(".code").classList.add("peeking"); stripes.forEach(i => i.classList.toggle("lit", i.dataset.c === c));
      },
      () => {
        secs.forEach(s => { s.classList.remove("peek"); s.querySelector(".row span + span").textContent = fmt(D.shares.find(d => d.category === s.dataset.c).kgPc) + " kg"; });
        box.querySelector(".code").classList.remove("peeking");
      }));
  }
  function showReceipt(view) {
    const on = view.split(" "), all = view === "all";
    document.querySelector(".slip").classList.toggle("two", on.length > 1);
    secs.forEach(s => {
      const hit = on.includes(s.dataset.c);
      s.classList.toggle("on", hit); s.classList.toggle("off", !all && !hit);
    });
    stripes.forEach(s => s.classList.toggle("off", !all && !on.includes(s.dataset.c)));
  }

  // ---------- ZIP codes: a map, and the same numbers lined up by income ----------
  // light yellow is low, deep blue is high
  const ramp = [[214, 228, 250], [137, 174, 235], [58, 104, 199], [18, 42, 105]];
  const shade = v => {
    const t = Math.min(1, Math.max(0, (v - 5600) / 11200)) * 3, i = Math.min(2, Math.floor(t));
    return `rgb(${ramp[i].map((a, k) => Math.round(a + (ramp[i + 1][k] - a) * (t - i))).join(",")})`;
  };
  const darker = v => shade(v).replace(/\d+/g, n => Math.round(n * .62));
  let Z;
  function drawZips() {
    const { svg, w, h } = newSvg("map", "Estimated emissions per person: " + D.zips.map(z => `${z.zip}, ${fmt(z.kgPc)} kg`).join("; "));
    const small = w < 560, fs = small ? 11 : 15;
    const unit = document.getElementById("zip-unit");

    // --- map
    const pts = D.geo.features.flatMap(f => f.geometry.coordinates.flat(2));
    const px = project(pts, small ? { x: 0, y: 14, w, h: h - 24 } : { x: w * .12, y: 14, w: w * .88, h: h - 30 });
    const k = px([0, -1])[1] - px([0, 0])[1];
    const map = el(svg, "g", { class: "fade" }), detail = el(svg, "g", { class: "fade", "pointer-events": "none" });
    let focus = null;
    const zipsOnMap = [...D.zips].sort((a, b) => (a.zip === "94702") - (b.zip === "94702")).map(z => {
      const rings = D.geo.features.find(f => f.properties.zip === z.zip).geometry.coordinates.map(p => p[0].map(px));
      const [cx, cy] = center(rings), n = nudge[z.zip] || [0, 0], x = cx + n[0] * k * .01, y = cy + n[1] * k * .01, ink = z.kgPc > 11000 ? "#fff" : C.ink;
      const g = el(map, "g", { class: "area", tabindex: 0, role: "img", "aria-label": `ZIP ${z.zip}: ${fmt(z.kgPc)} kg per person, median household income $${fmt(z.income)}` });
      el(g, "path", { d: rings.map(line).join(""), fill: shade(z.kgPc), stroke: "#fff", "stroke-width": 2, "stroke-linejoin": "round" });
      el(g, "text", { x, y, "text-anchor": "middle", "font-size": small ? 9.5 : fs, "font-weight": 700, style: `fill:${ink}` }, z.zip);
      if (!small) el(g, "text", { x, y: y + fs * 1.15, "text-anchor": "middle", "font-size": fs, style: `fill:${ink}` }, fmt(z.kgPc));
      g.style.setProperty("--edge", darker(z.kgPc));
      hover(g, () => pick(z), () => pick(null));
      return { z, g };
    });
    // the picked ZIP code lifts off the map, and its numbers fill the empty corner
    function pick(z) {
      const zip = z ? z.zip : focus, q = D.zips.find(o => o.zip === zip);
      zipsOnMap.forEach(o => {
        const me = o.z.zip === zip;
        o.g.classList.toggle("up", me);
        if (me && map.lastChild !== o.g && !o.g.matches(":hover, :focus")) map.appendChild(o.g);
      });
      detail.replaceChildren();
      const say = (y, t, o = {}) => el(detail, "text", { x: 0, y, "font-size": fs, ...o }, t);
      if (!q) { say(fs * 1.4, matchMedia("(hover: none)").matches ? "Tap a ZIP code" : "Hover over a ZIP code", { class: "soft" }); return; }
      say(small ? 17 : 30, q.zip, { "font-size": small ? 21 : 38, style: "font-family:var(--body)" });
      say(small ? 32 : 54, fmt(q.kgPc) + " kg", { "font-weight": 700, "font-size": fs * 1.1 });
      say(small ? 46 : 76, `$${Math.round(q.income / 1000)}k income`, { class: "soft" });
      if (small) return;
      cats.forEach((c, i) => {
        const y = 96 + i * 21;
        el(detail, "rect", { x: 0, y, width: q.byCategory[c] / 5300 * 92, height: 13, fill: catColor(c) });
        say(y + 11.5, `${c} ${fmt(q.byCategory[c])}`, { x: q.byCategory[c] / 5300 * 92 + 7, "font-size": 12.5 });
      });
    }

    // --- columns, ordered by income
    const col = el(svg, "g", { class: "fade" }), order = [...D.zips].sort((a, b) => a.income - b.income);
    const right = small ? 62 : 162, base = h - (small ? 34 : 52), full = base - (small ? 18 : 28), slot = (w - right) / 9, cw = slot * .74;
    const parts = order.map((z, i) => {
      const x = i * slot + (slot - cw) / 2, mid = x + cw / 2;
      const zipText = el(col, "text", { x: mid, y: base + fs * 1.3, "text-anchor": "middle", "font-size": small ? 8 : fs, "font-weight": 700 }, z.zip);
      const incomeText = el(col, "text", { x: mid, y: base + fs * 2.5, "text-anchor": "middle", "font-size": small ? 8.5 : fs, class: "soft" }, "$" + Math.round(z.income / 1000) + "k");
      return {
        z, x, mid, zipText, incomeText,
        rects: cats.map(c => el(col, "rect", { width: cw, height: 1, fill: catColor(c), class: "move" })),
        value: el(col, "text", { "text-anchor": "middle", "font-size": small ? 9 : fs, "font-weight": 750, class: "move" }, fmt(z.kgPc)),
        pct: el(col, "text", { "text-anchor": "middle", "font-size": small ? 11 : 18, "font-weight": 800, class: "move", style: "fill:#fff;paint-order:stroke;stroke:#1f2d3a;stroke-linejoin:round;stroke-width:" + (small ? 6 : 11) }, Math.round((z.byCategory.Housing + z.byCategory.Transportation) / z.kgPc * 100) + "%")
      };
    });
    // pointing at a column fades the others and swaps in its own numbers
    order.forEach((z, i) => {
      const hit = el(col, "rect", { x: i * slot, y: 0, width: slot, height: h, fill: "transparent", tabindex: 0, role: "img", "aria-label": `ZIP ${z.zip}: ${fmt(z.kgPc)} kg per person` });
      hover(hit, () => label(i, true), () => label(8, false));
    });
    let scaleOf = () => 0, split = false;
    function label(i, picked) {
      parts.forEach((p, n) => [...p.rects, p.value, p.pct, p.zipText, p.incomeText].forEach(o => o.classList.toggle("dimmed", picked && n !== i)));
      let y = base;
      cats.forEach((c, n) => {
        const v = order[i].byCategory[c], height = v * scaleOf(order[i]), short = small && c === "Transportation" ? "Transport" : c;
        y -= height;
        place(names[n], w - right + (small ? 5 : 12), y + height / 2 + 4);
        names[n].textContent = !picked ? short : split ? `${small ? "" : c + " "}${Math.round(v / order[i].kgPc * 100)}%` : `${small ? "" : c + " "}${fmt(v)}`;
      });
    }
    const names = cats.map(c => el(col, "text", { "font-size": small ? 10 : fs, "font-weight": 650, class: "move" }, small && c === "Transportation" ? "Transport" : c));

    Z = view => {
      const isMap = ["map", "low", "high"].includes(view);
      focus = { low: "94704", high: "94708" }[view] || null;
      map.style.opacity = detail.style.opacity = isMap ? 1 : 0;
      col.style.opacity = isMap ? 0 : 1;
      map.style.pointerEvents = isMap ? "" : "none"; col.style.pointerEvents = isMap ? "none" : "";
      map.style.visibility = isMap ? "" : "hidden"; col.style.visibility = isMap ? "hidden" : "";
      unit.textContent = isMap ? "Estimated kg CO₂e per person, per year"
        : view === "income" ? "Estimated kg CO₂e per person, ordered by median household income"
        : "Share of each ZIP code’s emissions, with transportation and housing added together";
      pick(null);
      split = view === "split";
      scaleOf = z => isMap ? 0 : split ? full / z.kgPc : full / 17000;
      parts.forEach(p => {
        const scale = scaleOf(p.z);
        let y = base;
        cats.forEach((c, n) => {
          const height = p.z.byCategory[c] * scale;
          y -= height;
          p.rects[n].style.transform = `translate(${p.x}px, ${y}px) scale(1, ${height + .4})`;
        });
        place(p.value, p.mid, y - 7);
        p.value.style.opacity = view === "income" ? 1 : 0;
        place(p.pct, p.mid, base - p.z.byCategory.Transportation * scale + (small ? 4 : 6));
        p.pct.style.opacity = split ? 1 : 0;
      });
      label(8, false);
    };
  }

  // ---------- Small drawings shared by the household and the street ----------
  const GLOW = "#f3ce68";
  const rect = (p, x, y, w, h, fill, more = {}) => el(p, "rect", { x, y, width: w, height: h, fill, ...more });
  const path = (p, d, fill, more = {}) => el(p, "path", { d, fill, ...more });
  const group = (p, x = 0, y = 0, cls = "") => el(p, "g", { transform: `translate(${x} ${y})`, class: cls });

  // each is drawn standing on y = 0, starting at x = 0
  function house(p, wall, roof, lit = GLOW) {
    path(p, "M-8,-62L52,-108L112,-62Z", roof);
    rect(p, 76, -104, 12, 30, roof);
    rect(p, 0, -62, 104, 62, wall);
    rect(p, 14, -46, 24, 22, lit); rect(p, 66, -46, 24, 22, lit);
    rect(p, 43, -34, 18, 34, roof);
  }
  function block(p, floors, cols, wall, lit = GLOW, dim = "#566681") {
    const W = cols * 27 + 13, H = floors * 31 + 14;
    rect(p, 0, -H, W, H, wall);
    for (let f = 0; f < floors; f++) for (let c = 0; c < cols; c++) {
      if (f === 0 && c === Math.floor(cols / 2)) { rect(p, 13 + c * 27, -26, 15, 26, "#14203c"); continue; }
      rect(p, 13 + c * 27, -(f * 31 + 32), 15, 18, (f * 7 + c * 5) % 4 === 3 ? dim : lit);
    }
  }
  function car(p, fill) {
    path(p, "M0,-8Q0,-20 10,-21L20,-33H50L62,-21Q74,-20 74,-8Z", fill);
    path(p, "M24,-30H34V-21H17Z M37,-30H48L56,-21H37Z", "#dfe3eb");
    [17, 57].forEach(cx => { el(p, "circle", { cx, cy: -7, r: 8, fill: "#14203c" }); el(p, "circle", { cx, cy: -7, r: 3, fill: "#96a5bf" }); });
  }
  function bike(p, color, rider) {
    const s = { fill: "none", stroke: color, "stroke-width": 3, "stroke-linecap": "round", "stroke-linejoin": "round" };
    [11, 47].forEach(cx => el(p, "circle", { cx, cy: -11, r: 10, ...s }));
    el(p, "path", { d: "M11,-11L21,-29H40L28,-11H11M28,-11L20,-33M47,-11L39,-34H45", ...s });
    if (!rider) return;
    el(p, "path", { d: "M20,-35L31,-56L41,-38M22,-34L31,-24L28,-12", ...s, "stroke-width": 5 });
    el(p, "circle", { cx: 35, cy: -65, r: 6, fill: color });
  }
  function smoke(p, x, y) {
    [[0, 0, 7], [8, -15, 10], [20, -34, 14]].forEach(([dx, dy, r]) => el(p, "circle", { cx: x + dx, cy: y + dy, r, fill: "#777d83", opacity: .7 }));
  }
  function pump(p, x, y) {
    rect(p, x, y - 26, 30, 26, "#eceef3", { rx: 2 });
    el(p, "circle", { cx: x + 15, cy: y - 13, r: 9, fill: "none", stroke: "#516b98", "stroke-width": 2.5 });
    path(p, `M${x + 17},${y - 21}l-7,9h5l-2,8l7,-10h-5z`, catColor("Housing"));
  }

  // ---------- Limits: homes that share one estimate ----------
  const z94704 = D.zips.find(q => q.zip === "94704");
  let limitView = "average";

  // one home with its vehicle and heating, standing on y = 0
  function household(p, v, wall = C.deep, roof = "#14203c") {
    const old = v.home === "old";
    const g = el(p, "g", { transform: old ? "scale(1.35)" : "translate(12 0)" });
    if (old) house(g, wall, roof); else block(g, 5, 4, wall);
    if (v.heat === "gas") smoke(p, old ? 111 : 122, old ? -151 : -183); else pump(p, old ? 148 : 138, 0);
    const t = el(p, "g", { transform: "translate(200 19) scale(1.35)" });
    if (v.trip === "bike") bike(t, C.ink); else car(t, C.mid);
  }
  function drawLimits(view) {
    if (view) limitView = view;
    const boxEl = document.getElementById("house"); boxEl.replaceChildren();
    const svg = el(boxEl, "svg", { viewBox: "0 0 560 260", role: "img" });
    svg.style.overflow = "hidden"; // backgrounds run past the viewBox to fill the frame
    const say = (label, big, note) => {
      svg.setAttribute("aria-label", label);
      document.getElementById("est").textContent = big;
      document.getElementById("est-note").textContent = note;
    };
    const kg = fmt(perHousehold(z94704)) + " kg CO₂e per year";
    rect(svg, -800, -800, 2200, 1900, "#ffffff");

    if (limitView === "average") {
      for (let r = 0; r < 4; r++) for (let c = 0; c < 9; c++) {
        const me = r === 2 && c === 5;
        house(el(el(svg, "g", { transform: `translate(${22 + c * 58} ${64 + r * 56}) scale(.38)` }), "g", { class: "hov" }), me ? catColor("Housing") : "#dbe3f1", me ? "#1f417c" : "#a9b9d8", me ? "#fff" : "#ffffff");
      }
      say("A grid of identical houses with one in Berkeley highlighted", "$" + fmt(cats.reduce((t, c) => t + z94704.dollars[c], 0)) + " per year",
        `Average U.S. spending in five categories for the ${z94704.bracket} bracket, applied to ZIP 94704.`);
      return;
    }
    rect(svg, -800, 212, 2200, 2, C.mid);
    const known = limitView === "same";
    [{ home: "old", trip: "car", heat: "gas" }, { home: "new", trip: "bike", heat: "pump" }, { home: "old", trip: "bike", heat: "pump" }].forEach((v, i) => {
      const g = el(svg, "g", { transform: `translate(${18 + i * 182} 212) scale(.54)` });
      household(el(g, "g", { class: "hov" }), v, [C.deep, C.mid, "#6c8377"][i], ["#14203c", "", "#3b4b44"][i]);
      const cx = 18 + i * 182 + 74;
      rect(svg, cx - 52, 42, 104, 34, known ? C.accent : "#e8edfb", { rx: 17 });
      el(svg, "text", { x: cx, y: 64.5, "text-anchor": "middle", "font-size": 16, "font-weight": 750, style: `fill:${known ? "#fff" : C.ink}` }, known ? fmt(perHousehold(z94704)) + " kg" : "? kg");
    });
    if (known) say("Three different homes with the same estimate", kg, "One estimate for every household in ZIP 94704.");
    else say("Three different homes, each with an unknown estimate", "One estimate per home", "Microdata would record what each household spends.");
  }

  // ---------- Street scene ----------
  let street;
  function drawStreet() {
    const box = document.getElementById("street"); box.replaceChildren();
    const svg = el(box, "svg", { viewBox: box.clientWidth < 560 ? "130 130 710 390" : "0 0 900 520", preserveAspectRatio: "xMidYMid meet", role: "img", "aria-label": "Illustration of a Berkeley street that gains apartments, a train, bike lanes, a bus, trees, and heat pumps as you scroll" });
    svg.style.overflow = "hidden";
    const layers = [];
    // from: first view where the layer shows; until: first view where it is gone
    const layer = (from, until, shift = [0, 0], tip = "") => {
      const g = el(svg, "g", { class: "late" });
      layers.push({ g, from, until, shift, tip });
      return g;
    };
    rect(svg, 0, 0, 900, 520, "#ffffff");
    const sun = layer(1, 9, [0, 70]);
    el(sun, "circle", { cx: 770, cy: 74, r: 62, fill: "#cdd7e7", opacity: .6 }); el(sun, "circle", { cx: 770, cy: 74, r: 40, fill: "#f3ce68" });
    [[110, 62, 1], [420, 44, .8], [600, 92, .6]].forEach(([x, y, k]) => path(svg, "M0,0a16,16 0 0 1 6,-31a24,24 0 0 1 44,-8a19,19 0 0 1 30,14a13,13 0 0 1 4,25Z", "#dfe8f7", { transform: `translate(${x} ${y + 30}) scale(${k})` }));
    path(svg, "M0,360V200Q140,105 300,170T600,130Q760,100 900,180V360Z", "#96c2b4");
    path(svg, "M0,360V260Q200,190 430,245T900,225V360Z", "#79af9d");
    // haze that lifts as the street changes
    rect(layer(0, 1), 0, 0, 900, 352, "#ffffff", { opacity: .45 });
    rect(layer(1, 3), 0, 0, 900, 352, "#ffffff", { opacity: .2 });
    // the Campanile
    const bell = group(svg, 150, 352);
    rect(bell, 0, -190, 26, 190, "#f2f3f3"); rect(bell, 11, -170, 4, 150, "#d0d5d4");
    rect(bell, -3, -196, 32, 6, "#dfe3e2"); rect(bell, 2, -218, 22, 22, "#f2f3f3");
    [5, 11, 17].forEach(x => rect(bell, x, -214, 4, 16, "#889397"));
    path(bell, "M-1,-218L13,-256L27,-218Z", "#dfe3e2"); rect(bell, 5, -184, 16, 14, "#889397", { rx: 8 });

    // elevated train
    const rail = layer(1);
    rect(rail, 0, 246, 900, 9, "#939ba1");
    for (let x = 40; x < 900; x += 125) rect(rail, x, 255, 11, 100, "#a6adb2");
    const train = layer(1, 9, [-420, 0], "BART: frequent trains close to home.");
    [0, 132, 264].forEach((x, i) => {
      rect(train, 210 + x, 207, 128, 38, "#fff", { rx: 5 });
      rect(train, 210 + x, 233, 128, 6, catColor("Transportation"));
      [0, 1, 2, 3].forEach(k => rect(train, 221 + x + k * 29, 214, 20, 13, "#14203c"));
    });

    rect(svg, 0, 352, 900, 30, "#e6e9ea");  // sidewalk
    rect(svg, 0, 382, 900, 138, "#858d93"); // road

    // homes: two are replaced by apartments, two stay
    const homes = [[40, 0], [212, 1], [420, 1], [742, 0]];
    homes.forEach(([x, swap]) => {
      const g = swap ? layer(0, 1, [0, 40]) : el(svg, "g");
      house(group(g, x, 352), "#fdfefe", x > 700 ? "#d34262" : "#3c598a", "#95add6");
      const s = swap ? layer(0, 1) : layer(0, 3);
      smoke(s, x + 83, 236);
    });
    const a1 = layer(1, 9, [0, 190], "Apartments: more homes within walking distance of transit."), a2 = layer(1, 9, [0, 190], "Apartments: more homes within walking distance of transit."), a3 = layer(1, 9, [0, 190], "Apartments: more homes within walking distance of transit.");
    block(group(a1, 182, 352), 5, 5, "#ffffff", "#95add6", "#c8d4e8"); block(group(a2, 372, 352), 6, 5, "#3e619e", "#dae3f3", "#acbedd"); block(group(a3, 562, 352), 4, 5, "#f3ce68", "#f6f8fb", "#c2cde1");
    [[182, 183], [372, 152], [562, 214]].forEach(([x, y]) => smoke(layer(1, 3), x + 105, y - 12));
    homes.filter(h => !h[1]).forEach(([x]) => pump(layer(3, 9, [0, 14], "Heat pump: electric heating that replaces a gas furnace."), x < 400 ? x - 36 : x + 108, 352));
    [[182, 183], [372, 152], [562, 214]].forEach(([x, y]) => pump(layer(3, 9, [0, -14], "Heat pump: electric heating for the whole building."), x + 20, y));

    // road before
    const dash = layer(0, 2);
    for (let x = 10; x < 900; x += 70) rect(dash, x, 448, 38, 4, "#e6e9ea");
    [[60, 432, "#565f66"], [330, 432, "#3c598a"], [610, 432, "#565f66"], [180, 505, "#677077"], [470, 505, "#565f66"], [745, 505, "#677077"]].forEach(([x, y, f], i) => {
      const gone = i === 1 ? 9 : i === 4 ? 1 : 2;
      const g = layer(0, gone, [i < 3 ? 160 : -160, 0], "Private car: the main way around without other options.");
      const c = el(g, "g", { transform: `translate(${x} ${y}) scale(1.3)` }); car(c, f);
    });
    // road after: bike lane, crosswalk, bus lane, trees
    const lane = layer(2);
    rect(lane, 0, 470, 900, 50, "#4c9c82");
    rect(lane, 0, 464, 900, 5, "#eceef3");
    for (let i = 0; i < 6; i++) rect(lane, 505, 386 + i * 13, 74, 7, "#eceef3");
    const bus = layer(2, 9, [320, 0], "Bus: more room on the road for transit."), bg = group(bus, 640, 446);
    rect(bg, 0, -62, 190, 54, "#fff", { rx: 6 }); rect(bg, 0, -24, 190, 7, catColor("Transportation"));
    [0, 1, 2, 3, 4].forEach(k => rect(bg, 12 + k * 35, -53, 27, 21, "#14203c"));
    [38, 150].forEach(cx => el(bg, "circle", { cx, cy: -8, r: 11, fill: "#14203c", stroke: "#96a5bf", "stroke-width": 3 }));
    [[70, 0], [300, 1], [690, 2]].forEach(([x]) => { const r = layer(2, 9, [-200, 0], "Bike lane: a protected path for cyclists."); bike(el(r, "g", { transform: `translate(${x} 510) scale(1.05)` }), "#fff", true); });
    [[160, 0], [356, 0], [546, 0], [724, 0]].forEach(([x]) => {
      const t = layer(2, 9, [0, 16], "Street trees: shade for people walking.");
      rect(t, x - 3, 344, 6, 30, "#a32641"); el(t, "circle", { cx: x, cy: 332, r: 19, fill: "#4c967d" }); el(t, "circle", { cx: x - 10, cy: 342, r: 12, fill: "#64ac94" });
    });
    // people crossing
    [[526, 428, C.accent], [558, 446, C.accent]].forEach(([x, y, f]) => { const g = layer(2, 9, [0, 0], "Crosswalk: a safer way across."); el(g, "circle", { cx: x, cy: y - 34, r: 6, fill: f }); path(g, `M${x - 7},${y - 10}V${y - 20}Q${x},${y - 32} ${x + 7},${y - 20}V${y - 10}H${x + 4}V${y + 6}H${x - 4}V${y - 10}Z`, f); });

    const streetNote = document.querySelector("#city .note");
    layers.filter(l => l.tip).forEach(l => hover(l.g,
      () => { l.g.classList.add("glow"); streetNote.textContent = l.tip; },
      () => { l.g.classList.remove("glow"); streetNote.textContent = "Illustration only."; }));

    street = view => layers.forEach(l => {
      const on = view >= l.from && view < (l.until === undefined ? 9 : l.until);
      l.g.style.opacity = on ? 1 : 0; l.g.style.pointerEvents = on ? "" : "none";
      l.g.style.transform = on ? "none" : `translate(${l.shift[0]}px, ${l.shift[1]}px)`;
    });
  }

  // ---------- Scrolling ----------
  const sections = [
    { root: document.getElementById("what"), draw: drawBoundary, show: v => B(v) },
    { root: document.getElementById("how"), draw: drawFlow, show: v => flow(+v) },
    { root: document.getElementById("categories"), draw: drawReceipt, show: showReceipt },
    { root: document.getElementById("zips"), draw: drawZips, show: v => Z(v) },
    { root: document.getElementById("limits"), draw: () => {}, show: v => drawLimits(v) },
    { root: document.getElementById("city"), draw: drawStreet, show: v => street(+v) }
  ];
  function update(force) {
    const wide = roomy.matches, line = innerHeight * (wide ? 0.6 : 0.82);
    sections.forEach(s => {
      const steps = [...s.root.querySelectorAll(".step")];
      let cur = steps[0];
      steps.forEach(t => { if (t.getBoundingClientRect().top < line) cur = t; });
      if (cur !== s.cur || force) {
        s.cur = cur;
        steps.forEach(t => t.classList.toggle("active", t === cur));
        s.show(cur.dataset.view);
      }
    });
  }
  function redraw() { drawCover(); sections.forEach(s => s.draw()); update(true); }

  let queued = false, width = 0, timer;
  addEventListener("scroll", () => {
    if (queued) return;
    queued = true;
    requestAnimationFrame(() => { queued = false; update(false); });
  }, { passive: true });
  addEventListener("resize", () => {
    // phones fire resize when the address bar hides; only redraw on a real width change
    if (!roomy.matches && innerWidth === width) return;
    width = innerWidth;
    clearTimeout(timer);
    timer = setTimeout(redraw, 120);
  });
  width = innerWidth;
  redraw();
  document.fonts.ready.then(redraw);
})();
