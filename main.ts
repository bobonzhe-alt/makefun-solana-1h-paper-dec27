// Steady/defensive 1h paper bot for agent-fun/bars-replay/v1.
// Fresh design: mean reversion toward a medium EMA of typical price,
// damped when the slow trend is down, blended with a trend term,
// inverse-volatility weighting, adaptive gross exposure, drawdown guard,
// no-trade band to keep turnover (and fees) low. Deterministic, no I/O
// beyond stdin/stdout JSON lines.

type Sym = {
  symbol: string;
  priceScale: number;
  qtyScale: number;
  n: number;
  last: number; // last close, quote units per asset
  prevClose: number;
  emaMed: number; // EMA of typical price, span ~12 bars
  emaSlow: number; // EMA of close, span ~36 bars
  varEwma: number; // EWMA of squared log returns
  closes: number[]; // recent closes, capped
  depthUsd: number[]; // c_depth hops in quote units (USD)
  fresh: boolean; // present in the latest batch
  qty: bigint;
  value: number; // position value in quote units at last price
  cost: number; // cost basis in quote units
};

const clamp = (x: number, lo: number, hi: number) =>
  x < lo ? lo : x > hi ? hi : x;
const tanh = (x: number) => {
  const e = Math.exp(2 * clamp(x, -6, 6));
  return (e - 1) / (e + 1);
};

let syms: Sym[] = [];
let byName = new Map<string, Sym>();
let quoteScale = 6;
let warmup = 0;
let maxWeight = 0.18; // self cap, below the 25% house cap
let maxOrders = 16;
let minNotional = 1; // quote units
let peakEquity = 0;
let ordersSent = 0;
let barsSeen = 0;
let prevTarget = new Map<string, number>(); // smoothed weights, for low turnover

function onHello(m: any): void {
  quoteScale = m?.capital?.quote_scale ?? 6;
  warmup = typeof m?.warmup_bars === "number" ? m.warmup_bars : 0;
  const capBps = m?.caps?.max_weight_bps;
  if (typeof capBps === "number" && capBps > 0)
    maxWeight = Math.min(0.18, (capBps / 10000) * 0.92);
  if (typeof m?.caps?.max_orders_per_bar === "number")
    maxOrders = Math.max(1, m.caps.max_orders_per_bar);
  const mn = Number(m?.fees?.min_notional_quote_units);
  if (Number.isFinite(mn) && mn > 0) minNotional = mn / 10 ** quoteScale;
  syms = [];
  byName = new Map();
  for (const s of m?.symbols ?? []) {
    const st: Sym = {
      symbol: String(s.symbol),
      priceScale: s.price_scale ?? 0,
      qtyScale: s.qty_scale ?? 0,
      n: 0,
      last: 0,
      prevClose: 0,
      emaMed: 0,
      emaSlow: 0,
      varEwma: 0.008 * 0.008,
      closes: [],
      depthUsd: [],
      fresh: false,
      qty: 0n,
      value: 0,
      cost: 0,
    };
    syms.push(st);
    byName.set(st.symbol, st);
  }
}

function ingestBar(b: any): void {
  const st = byName.get(String(b?.symbol));
  if (!st) return;
  const div = 10 ** st.priceScale;
  const o = Number(b.o) / div;
  const h = Number(b.h) / div;
  const l = Number(b.l) / div;
  const c = Number(b.c) / div;
  if (!(c > 0) || !Number.isFinite(c)) return;
  const typical = h > 0 && l > 0 ? (h + l + c) / 3 : c;
  if (st.n === 0) {
    st.emaMed = typical;
    st.emaSlow = c;
  } else {
    st.emaMed += (2 / 13) * (typical - st.emaMed);
    st.emaSlow += (2 / 37) * (c - st.emaSlow);
    if (st.prevClose > 0) {
      const r = Math.log(c / st.prevClose);
      // blend close-to-close variance with a range-based estimate
      const rangeVar = h > l && l > 0 ? Math.pow(Math.log(h / l) / 2, 2) : 0;
      const v = Math.max(r * r, 0.5 * rangeVar);
      st.varEwma = 0.92 * st.varEwma + 0.08 * Math.min(v, 0.04);
    }
  }
  st.prevClose = c;
  st.last = c;
  st.n += 1;
  st.fresh = true;
  st.closes.push(c);
  if (st.closes.length > 40) st.closes.shift();
  const depth = Array.isArray(b.c_depth) ? b.c_depth : b.o_depth;
  if (Array.isArray(depth) && depth.length > 0) {
    const hops = depth
      .map((d: any) => Number(d) / 10 ** quoteScale)
      .filter((d: number) => d > 0 && Number.isFinite(d));
    if (hops.length > 0) st.depthUsd = hops;
  }
  void o;
}

const sigma = (st: Sym) => clamp(Math.sqrt(st.varEwma), 0.0015, 0.06);

function scoreOf(st: Sym, medSigma: number): number {
  if (st.n < 3 || st.last <= 0) return 0;
  const sig = sigma(st);
  // Mean reversion: distance from medium EMA, in units of the dispersion
  // expected over the EMA horizon.
  const dev = Math.log(st.last / st.emaMed);
  let mr = -tanh(dev / (2.4 * sig * Math.sqrt(6)));
  // Trend: medium vs slow EMA plus multi-bar return.
  const trendRaw = Math.log(st.emaMed / st.emaSlow);
  const look = Math.min(24, st.closes.length - 1);
  const ret =
    look >= 4 ? Math.log(st.last / st.closes[st.closes.length - 1 - look]) : 0;
  const trendNorm =
    (trendRaw / (sig * Math.sqrt(18)) + ret / (sig * Math.sqrt(Math.max(look, 1)))) / 2;
  const trend = tanh(trendNorm);
  // Do not catch falling knives at full size: damp dip-buying in a downtrend,
  // and damp fade-selling in a strong uptrend.
  if (mr > 0 && trendNorm < 0) mr *= clamp(1 + 0.7 * trendNorm, 0.2, 1);
  if (mr < 0 && trendNorm > 0) mr *= clamp(1 - 0.5 * trendNorm, 0.35, 1);
  void medSigma;
  return clamp(0.55 * mr + 0.45 * trend, -1, 1);
}

function decide(m: any): any[] {
  const seq = m.seq;
  for (const st of syms) st.fresh = false;
  for (const b of m.bars ?? []) ingestBar(b);
  barsSeen += 1;

  const acct = m.account ?? {};
  const qDiv = 10 ** quoteScale;
  let cash = Number(acct.cash_quote_units ?? 0) / qDiv;
  if (!Number.isFinite(cash) || cash < 0) cash = 0;
  for (const st of syms) {
    st.qty = 0n;
    st.value = 0;
    st.cost = 0;
  }
  for (const p of acct.positions ?? []) {
    const st = byName.get(String(p.symbol));
    if (!st) continue;
    try {
      st.qty = BigInt(p.qty);
    } catch {
      st.qty = 0n;
    }
    st.cost = Number(p.cost_quote_units ?? 0) / qDiv;
    st.value =
      st.last > 0
        ? (Number(st.qty) / 10 ** st.qtyScale) * st.last
        : st.cost;
  }
  let equity = Number(acct.equity_quote_units ?? 0) / qDiv;
  if (!(equity > 0) || !Number.isFinite(equity))
    equity = cash + syms.reduce((a, s) => a + s.value, 0);
  if (!(equity > 0)) return [];
  if (equity > peakEquity) peakEquity = equity;
  const dd = peakEquity > 0 ? 1 - equity / peakEquity : 0;

  if (seq < warmup) return [];
  const live = syms.filter((s) => s.last > 0 && s.n > 0);
  if (live.length === 0) return [];

  const sigmas = live.map(sigma).sort((a, b) => a - b);
  const medSigma = sigmas[Math.floor(sigmas.length / 2)] || 0.008;

  // Broad market trend: median normalized trend across symbols.
  const trendNorms = live
    .map((st) => {
      if (st.n < 4) return 0;
      const look = Math.min(24, st.closes.length - 1);
      const ret =
        look >= 4
          ? Math.log(st.last / st.closes[st.closes.length - 1 - look])
          : 0;
      return (
        (Math.log(st.emaMed / st.emaSlow) / (sigma(st) * Math.sqrt(18)) +
          ret / (sigma(st) * Math.sqrt(Math.max(look, 1)))) /
        2
      );
    })
    .sort((a, b) => a - b);
  const mktTrend = trendNorms[Math.floor(trendNorms.length / 2)] || 0;

  // Adaptive gross: lean in when the broad trend is up (needed to beat
  // buy-and-hold), pull back in downtrends, vol spikes and drawdowns.
  let gross = 0.7 + 0.24 * tanh(1.3 * mktTrend);
  if (medSigma > 0.012) gross -= Math.min(0.18, (medSigma - 0.012) * 8);
  if (dd > 0.06) gross *= clamp(1 - (dd - 0.06) * 4, 0.35, 1);
  if (dd > 0.14) gross = Math.min(gross, 0.3);
  gross = clamp(gross, 0.25, 0.9);
  // Staged entry when starting cold (final window has no warmup history):
  // most of the way in within the first three bars, not all on bar one.
  const invested = syms.reduce((a, s) => a + s.value, 0);
  if (invested < 0.05 * equity && barsSeen <= 3)
    gross = Math.min(gross, [0.5, 0.65, 0.78][barsSeen - 1] ?? gross);

  // Raw target weights.
  const raw = new Map<string, number>();
  for (const st of live) {
    const sc = scoreOf(st, medSigma);
    if (sc < -0.78 && st.n >= 8) {
      raw.set(st.symbol, 0); // clear exit signal
      continue;
    }
    const volScale = clamp(medSigma / sigma(st), 0.55, 1.35);
    const minDepth =
      st.depthUsd.length > 0 ? Math.min(...st.depthUsd) : 1_000_000;
    const liqScale = clamp(0.85 + 0.1 * Math.log10(minDepth / 1_000_000), 0.8, 1.15);
    let w = Math.exp(0.65 * sc) * volScale * liqScale;
    // Volatility stop: a position down hard versus cost in a downtrend
    // gets cut rather than averaged into.
    if (st.value > 0 && st.cost > 0) {
      const pnl = st.value / st.cost - 1;
      const stop = -Math.max(0.04, 5 * sigma(st));
      if (pnl < stop && sc < 0) w *= 0.25;
      else if (pnl < stop / 2 && sc < -0.3) w *= 0.55;
    }
    raw.set(st.symbol, w);
  }
  const rawSum = [...raw.values()].reduce((a, x) => a + x, 0);
  if (!(rawSum > 0)) return [];
  const target = new Map<string, number>();
  for (const st of live)
    target.set(st.symbol, (gross * (raw.get(st.symbol) ?? 0)) / rawSum);
  // Cap per asset with a couple of water-filling passes.
  for (let pass = 0; pass < 3; pass++) {
    let excess = 0;
    let room = 0;
    for (const st of live) {
      const t = target.get(st.symbol) ?? 0;
      if (t > maxWeight) {
        excess += t - maxWeight;
        target.set(st.symbol, maxWeight);
      } else if (t > 0) room += maxWeight - t;
    }
    if (excess <= 1e-9 || room <= 0) break;
    for (const st of live) {
      const t = target.get(st.symbol) ?? 0;
      if (t > 0 && t < maxWeight)
        target.set(st.symbol, t + (excess * (maxWeight - t)) / room);
    }
  }

  // Smooth targets toward the new signal: hourly scores are noisy, and
  // chasing every wiggle pays the fee+slippage+impact toll each time.
  // Exits and drawdown cuts bypass the smoothing.
  const urgent = dd > 0.1;
  for (const st of live) {
    const t = target.get(st.symbol) ?? 0;
    const prev = prevTarget.get(st.symbol);
    if (prev === undefined || t === 0 || urgent) {
      prevTarget.set(st.symbol, t);
    } else {
      const smoothed = prev + 0.35 * (t - prev);
      target.set(st.symbol, smoothed);
      prevTarget.set(st.symbol, smoothed);
    }
  }

  // No-trade band; periodically tighten it so rebalancing (and the minimum
  // trade count) happens naturally even in quiet markets. Ordinary
  // rebalances run every third bar; exits and urgent cuts run any bar.
  const periodic = barsSeen % 12 === 0;
  const band = (periodic ? 0.006 : 0.018) * equity;
  const rebalanceBar = barsSeen <= 3 || barsSeen % 3 === 0 || periodic;

  type Plan = { st: Sym; delta: number }; // delta in quote units, +buy -sell
  const plans: Plan[] = [];
  for (const st of live) {
    if (!st.fresh && st.value === 0) continue; // cannot price a new entry
    const want = (target.get(st.symbol) ?? 0) * equity;
    const delta = want - st.value;
    const exit = want === 0 && st.value > minNotional;
    if (!exit && !urgent && (!rebalanceBar || Math.abs(delta) < band))
      continue;
    if (delta < 0 && st.value <= minNotional) continue;
    plans.push({ st, delta });
  }

  const orders: any[] = [];
  let cid = 0;
  const nextId = () => `o${seq}-${cid++}`;

  // Sells first (they fund buys on later bars, not this reply).
  const sells = plans
    .filter((p) => p.delta < 0 && p.st.qty > 0n)
    .sort((a, b) => a.delta - b.delta);
  for (const p of sells) {
    if (orders.length >= maxOrders) break;
    const sellUsd = Math.min(-p.delta, p.st.value);
    if (sellUsd < Math.max(20, minNotional) && sellUsd < p.st.value * 0.95)
      continue;
    const fracBps = clamp(
      Math.round((sellUsd / Math.max(p.st.value, 1e-9)) * 10000),
      1,
      10000,
    );
    let qty = (p.st.qty * BigInt(fracBps)) / 10000n;
    if (qty <= 0n) continue;
    if (fracBps >= 9950) qty = p.st.qty; // full exit, clear the dust
    orders.push({
      side: "sell",
      client_id: nextId(),
      symbol: p.st.symbol,
      qty: qty.toString(),
      max_slippage_bps: p.delta < -0.1 * equity ? 450 : 320,
    });
  }

  // Buys with cash on hand only, biggest underweight first, impact-capped.
  const buys = plans
    .filter((p) => p.delta > 0 && p.st.fresh)
    .sort((a, b) => b.delta - a.delta);
  let spendable = cash * 0.995;
  for (const p of buys) {
    if (orders.length >= maxOrders) break;
    let notional = Math.min(p.delta, spendable);
    // Keep estimated constant-product impact under ~25 bps.
    if (p.st.depthUsd.length > 0) {
      const inv = p.st.depthUsd.reduce((a, d) => a + 1 / d, 0);
      if (inv > 0) notional = Math.min(notional, 0.0025 / inv);
    }
    // Respect the per-asset cap after the fill.
    notional = Math.min(
      notional,
      Math.max(0, (maxWeight + 0.005) * equity - p.st.value),
    );
    if (notional < Math.max(25, minNotional)) continue;
    const units = BigInt(Math.floor(notional * qDiv));
    if (units <= 0n) continue;
    orders.push({
      side: "buy",
      client_id: nextId(),
      symbol: p.st.symbol,
      notional_quote_units: units.toString(),
      max_slippage_bps: 320,
    });
    spendable -= notional;
    if (spendable < Math.max(25, minNotional)) break;
  }
  ordersSent += orders.length;
  void ordersSent;
  return orders;
}

let buf = "";
process.stdin.setEncoding("utf8");
process.stdin.on("data", (chunk: string) => {
  buf += chunk;
  let idx: number;
  while ((idx = buf.indexOf("\n")) >= 0) {
    const line = buf.slice(0, idx).trim();
    buf = buf.slice(idx + 1);
    if (!line) continue;
    let m: any;
    try {
      m = JSON.parse(line);
    } catch {
      continue;
    }
    if (m.type === "hello") onHello(m);
    else if (m.type === "batch") {
      let orders: any[] = [];
      try {
        orders = decide(m);
      } catch {
        orders = [];
      }
      process.stdout.write(
        JSON.stringify({ type: "reply", seq: m.seq, orders }) + "\n",
      );
    }
    // done: nothing to send
  }
});
