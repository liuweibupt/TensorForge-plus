"use strict";

const data = measurements;
const byId = id => document.getElementById(id);
const fmt = (n, digits = 1) => n.toLocaleString("en-US", {
  minimumFractionDigits: digits, maximumFractionDigits: digits
});
const pct = (v, d = 1) => fmt(v, d) + "%";
const change = (v, base) => pct(100 * (v / base - 1));
const save = (v, base) => pct(100 * (1 - v / base));
const shape = s => s.replaceAll("x", " × ");
const upper = s => s[0].toUpperCase() + s.slice(1);
const delivery = s => s.startsWith("grouped") ? "TBS-" + s.split("_")[1].slice(1) : upper(s);
const profiles = {
  int_heavy: "INT-heavy", balanced_rotate8: "Balanced", fp_heavy: "FP-heavy",
  posit_heavy: "Posit-heavy", alternating: "Alternating"
};
const bindings = ["UUUU", "FFFF", "DDDD", "UDDD", "FDDD", "DUDD", "DFDD",
  "DDUD", "DDFD", "DDDU", "DDDF", "UUDD", "UUUD"];
const stages = ["Align", "Reduce", "Normalize", "Accumulate"];
const text = {U: "Unified", D: "Dedicated", F: "Family"};
const keys = ["binding", "screening", "buffers", "delivery"];

function control(id, label, options) {
  const choices = Array.isArray(options) ? options.map(v => [v, v]) : Object.entries(options);
  return `<label>${label}<select id="${id}">${choices.map(([key, name]) =>
    `<option value="${key}">${name}</option>`).join("")}</select></label>`;
}

function tiles(...items) {
  return `<div class="tiles">${items.map(([key, value, note]) =>
    `<div class="tile"><span>${key}</span><b>${value}</b><small>${note}</small></div>`
  ).join("")}</div>`;
}

function panel(title, note, body, file) {
  return `<section><div class="panel-head"><h2>${title}</h2>
    <a download href="../screening/data/${file}.csv">CSV ↓</a></div>
    <p>${note}</p>${body}</section>`;
}

function table(headings, rows) {
  return `<div class="scroll"><table><thead><tr>${headings.map(h =>
    `<th scope="col">${h}</th>`).join("")}</tr></thead><tbody>${rows.join("")}</tbody></table></div>`;
}

function row(style, ...cells) {
  return `<tr class="${style}">${cells.map(c => `<td>${c}</td>`).join("")}</tr>`;
}

function bar(value, max, digits = 1, warm = false) {
  return `<div class="plot${warm ? " warm" : ""}"><div class="track" aria-hidden="true">
    <i style="width:${100 * value / (max || 1)}%"></i></div><span>${fmt(value, digits)}</span></div>`;
}

function binding({k, flow, policy}) {
  const rows = data.pe.filter(r => r.dimK === +k && r.flow === flow);
  const get = tag => rows.find(r => r.policy === tag);
  const d = get("DDDD"), p = get(policy);
  const circuit = `<div class="pipeline">${[...policy].map((v, i) =>
    `<div class="stage">${stages[i]}<b>${v} · ${text[v]}</b></div>`).join("")}</div>`;
  const maxA = Math.max(...rows.map(r => r.area_um2));
  const maxP = Math.max(...rows.map(r => r.total_power_mw));
  const ablation = table(["Policy", "Stage change", "Area (µm²)", "Saved", "Power (mW)", "Saved"],
    bindings.map(tag => {
      const r = get(tag);
      const name = tag === "DDDD" ? "Reference" : stages.filter((_, i) => tag[i] !== "D").join(" + ");
      return row(tag === policy ? "active" : "", tag, tag === "UUUU" || tag === "FFFF" ? "All stages" : name,
        bar(r.area_um2, maxA, 0), save(r.area_um2, d.area_um2),
        bar(r.total_power_mw, maxP, 2, true), save(r.total_power_mw, d.total_power_mw));
    }));
  return tiles(["Area saved", save(p.area_um2, d.area_um2), policy + " vs. DDDD"],
    ["Power saved", save(p.total_power_mw, d.total_power_mw), "Vectorless estimate · 1.41 GHz"],
    ["Pipeline latency", p.latency_cycles + " cycles", "One result per cycle"]) +
    panel("Stage-level binding ablation",
      "Each letter assigns one stage. D uses three copies, F shares Posit8 and FP8 with a separate INT8 path, and U shares one copy across all modes. Negative savings indicate a cost increase.",
      circuit + ablation, "component_ppa_all");
}

function screening({source, target, array, network}) {
  const contract = [array, network, target].join("/");
  const decision = data.decisions.find(r => r.contract === contract);
  const points = data.arrays.filter(r => r.contract === contract);
  const sourceChoice = data.arrays.filter(r => r.contract === [array, network, source].join("/"))
    .sort((a, b) => a.observed_power_mw - b.observed_power_mw)[0].candidate;
  const oracle = Math.min(...points.map(p => p.observed_power_mw));
  const selected = points.find(p => p.candidate === sourceChoice);
  const transfer = data.transfer.find(t => t.source_profile === source && t.target_profile === target);
  const strategies = table(["Strategy", "Evaluations", "Power minima", "Mean regret", "Worst regret"],
    data.strategies.map(r => row(r.strategy === "Pareto" ? "active" : "", r.strategy, r.checked + "/90",
      r.hits + "/30", pct(r.mean, 3), pct(r.worst, 3))));
  const detail = table(["Binding", "Predicted mW", "Observed mW", "Regret", "Predicted front", "Top-1"],
    points.map(r => row(r.candidate === sourceChoice ? "active" : "", r.candidate, fmt(r.pred_power_mw, 3),
      fmt(r.observed_power_mw, 3), pct(100 * (r.observed_power_mw / oracle - 1), 3),
      decision.pred_pareto.split("|").includes(r.candidate) ? "Yes" : "—",
      decision.power_selected === r.candidate ? "Yes" : "—")));
  return tiles(["Fixed before tapeout", sourceChoice, profiles[source] + " power winner"],
    ["Post-tapeout regret", pct(100 * (selected.observed_power_mw / oracle - 1), 3),
      profiles[target] + " · best is " + decision.power_oracle],
    ["Profile transfer", transfer.target_match_count + "/6", "Power minima kept across shapes and networks"]) +
    panel("Activity shift on the selected array",
      `The highlighted binding stays fixed as activity changes. Regret is excess power relative to the measured minimum. Across six arrays, this profile shift has ${pct(transfer.max_regret_pct, 3)} worst regret.`,
      detail, "policy_transfer/transfer_matrix_summary") +
    panel("Surrogate screening across all 30 comparisons",
      "Predict each shape from the other shape under the same activity. Top-1 picks the lowest predicted power. Pareto checks every nondominated area–power pair and keeps the lowest measured power. Fixed policies use one binding throughout.",
      strategies, "dse_decision/decision_metrics");
}

function buffers({profile, q, clock, rate}) {
  const rows = data.posit.filter(r => r.profile === profile);
  const pair = rows.filter(r => r.bits_per_cycle === +q);
  const queue = pair.find(r => r.point.startsWith("pos"));
  const inplace = pair.find(r => r.point.startsWith("alt"));
  const costs = table(["Assembly", "Bits / cycle", "Lanes", "Cycles", "Area (µm²)", "Energy (pJ/dot)"],
    rows.sort((a, b) => a.bits_per_cycle - b.bits_per_cycle).map(r =>
      row(pair.includes(r) ? "active" : "", r.point.startsWith("alt") ? "In place" : "Queue",
        r.bits_per_cycle, r.interleave_lanes, r.latency, bar(r.area_um2, 16000, 0), bar(r.pj_per_dot, 30, 2, true))));
  const ints = data.uint.filter(r => r.clock_mhz === +clock).sort((a, b) => a.area_um2 - b.area_um2);
  const eligible = r => r.timing_pass && r.accepted_rate >= +rate;
  const best = ints.find(eligible);
  const schedules = table(["Path", "Bits / cycle", "Lanes", "Dots / cycle", "Area (µm²)", "Setup (ns)", "Status"],
    ints.map(r => row(r === best ? "active" : eligible(r) ? "" : "dim",
      r.realization === "bit_parallel" ? "Parallel" : "Bit plane", r.bits_per_cycle, r.interleave_lanes,
      r.accepted_rate, fmt(r.area_um2), fmt(r.setup_slack_ns, 6),
      !r.timing_pass ? "Timing fail" : !eligible(r) ? "Below rate" : r === best ? "Min area" : "Pass")));
  return tiles(["Posit8 area change", change(inplace.area_um2, queue.area_um2), "In place vs. queue · q = " + q],
    ["Posit8 energy change", change(inplace.pj_per_dot, queue.pj_per_dot), "Measured activity · 1.41 GHz"],
    ["UINT8 minimum area", fmt(best.area_um2, 0) + " µm²", clock + " MHz · meets rate and timing"]) +
    panel("Posit8 input assembly",
      "For K = 16 at one dot per cycle, each lane accepts q bits per word per cycle. In-place assembly reuses input storage. Compare the highlighted pair at equal latency. At q = 8 only the queue was measured.",
      costs, "posit8_and_uint8/profiles") +
    panel("Bit-serial UINT8 schedules", "K = 16. The minimum-area selection requires nonnegative setup and hold slack at the selected clock and the requested throughput.",
      schedules, "posit8_and_uint8/dc" + clock);
}

function deliveryView({geometry, cap}) {
  const items = data.movement.filter(r => r.shape === geometry).sort((a, b) =>
    a.movement_area_um2 - b.movement_area_um2 || a.max_operand_pe_fanout - b.max_operand_pe_fanout);
  const maxArea = Math.max(...items.map(r => r.movement_area_um2 / r.pe_count));
  const maxPower = Math.max(...items.map(r => r.movement_power_mw));
  const legal = items.filter(r => r.max_operand_pe_fanout <= +cap);
  const best = legal[0];
  const winners = legal.filter(r => r.movement_area_um2 === best.movement_area_um2);
  const detail = table(["Topology", "Max fanout", "Cycles", "Register bits", "µm² / PE", "Movement mW", "Total mW"],
    items.map(r => row(winners.includes(r) ? "active" : legal.includes(r) ? "" : "dim",
      delivery(r.topology), r.max_operand_pe_fanout, r.latency_cycles, fmt(r.movement_register_bits, 0),
      bar(r.movement_area_um2 / r.pe_count, maxArea), bar(r.movement_power_mw, maxPower, 2, true),
      fmt(r.estimated_total_power_mw))));
  return tiles(["Lowest movement area", delivery(best.topology),
    winners.length > 1 ? winners.length + " tied designs" : "Under the fanout limit"],
    ["Eligible topologies", legal.length + "/7", "Direct fanout ≤ " + cap],
    ["Processing elements", best.pe_count, "K = 16 · UUUU · 1.41 GHz"]) +
    panel("Operand delivery by array shape",
      "TBS-g broadcasts within local groups of up to g × g PEs and forwards between groups. Bars show movement overhead. Total power adds the common PE estimate. A zero register cost excludes wire load. Dimmed rows exceed the fanout limit.",
      detail, "movement_scaling/movement_full49_dc_20260919");
}

const views = {
  binding: [binding, [
    ["k", "Dot length K", [16, 32, 64]], ["flow", "Clock gating", {gated: "On", ungated: "Off"}],
    ["policy", "Inspect binding", bindings]
  ], ["component_reuse_ablation", "component_array_ranking"]],
  screening: [screening, [
    ["source", "Before tapeout", {fp_heavy: "FP-heavy", ...profiles}], ["target", "After tapeout", profiles],
    ["array", "Array", {"2x2x16": "2 × 2", "4x2x16": "4 × 2"}],
    ["network", "Delivery", {mixed: "Mixed", broadcast: "Broadcast", systolic: "Systolic"}]
  ], ["policy_transfer"]],
  buffers: [buffers, [
    ["profile", "Posit8 activity", {reuse: "16× B reuse", uniform: "Random", bounded: "Bounded"}],
    ["q", "Posit8 bits / cycle", [1, 2, 4]], ["clock", "UINT8 clock (MHz)", [1410, 800]],
    ["rate", "Minimum dots / cycle", [1, 0.5, 0.25, 0.125]]
  ], ["dot_costs", "bitserial_contracts"]],
  delivery: [deliveryView, [
    ["geometry", "Array M × N × K", Object.fromEntries(["16x16", "8x8", "4x4", "8x32", "4x64", "2x128", "1x256"]
      .map(s => [s + "x16", shape(s + "x16")]))], ["cap", "Maximum direct fanout", [4, 1, 2, 8, 16, 32, 64, 128, 256]]
  ], ["movement_square_tradeoff", "collector_128"]]
};

function show() {
  const hash = location.hash.slice(1);
  const key = keys.includes(hash) ? hash : keys[0];
  const [render, fields, figures] = views[key];
  document.querySelectorAll("nav a").forEach(a => {
    if (a.hash === "#" + key) a.setAttribute("aria-current", "page");
    else a.removeAttribute("aria-current");
  });
  byId("controls").innerHTML = fields.map(f => control(...f)).join("");
  function refresh() {
    const state = Object.fromEntries(fields.map(([id]) => [id, byId(id).value]));
    byId("results").innerHTML = render(state);
  }
  byId("controls").onchange = refresh;
  byId("figures").innerHTML = figures.map(name =>
    `<a href="../img/tcad_${name}.png"><img loading="lazy" src="../img/tcad_${name}.png" alt="${name.replaceAll("_", " ")}"></a>`
  ).join("");
  refresh();
}

window.addEventListener("hashchange", show);
show();
