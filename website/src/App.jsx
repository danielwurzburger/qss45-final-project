import { Fragment, useEffect, useMemo, useState } from "react";
import {
  ResponsiveContainer, ScatterChart, Scatter, BarChart, Bar, LineChart, Line,
  XAxis, YAxis, CartesianGrid, Tooltip, ReferenceLine, Cell,
} from "recharts";
import {
  C, useCsv, useStats, M, Mm, M0, pval, Tabs, Seg, HeatTable, Loading,
} from "./lib.jsx";

const ax = { stroke: C.muted, fontSize: 11, tickLine: false };
const grid = { stroke: "#eef1f2", vertical: false };

// light row tints for the tables (offense / RP in red, defense / SP in blue)
const tintRed = "rgba(196,56,44,0.08)";
const tintBlue = "rgba(52,97,159,0.08)";

// ordinary least squares fit of y on x over a set of rows, plus the x-range to draw it across
function fitLine(rows, xk, yk) {
  const p = rows.filter((r) => typeof r[xk] === "number" && typeof r[yk] === "number");
  const n = p.length;
  const sx = p.reduce((a, r) => a + r[xk], 0), sy = p.reduce((a, r) => a + r[yk], 0);
  const sxx = p.reduce((a, r) => a + r[xk] * r[xk], 0), sxy = p.reduce((a, r) => a + r[xk] * r[yk], 0);
  const b = (n * sxy - sx * sy) / (n * sxx - sx * sx), a = (sy - b * sx) / n;
  const xs = p.map((r) => r[xk]);
  const x0 = Math.min(...xs), x1 = Math.max(...xs);
  return [{ x: x0, y: a + b * x0 }, { x: x1, y: a + b * x1 }];
}

function Tip({ active, payload, rows }) {
  if (!active || !payload || !payload.length) return null;
  const d = payload[0].payload;
  return (
    <div className="tip">
      {d.Name != null && <div className="tip-name">{d.Name}{d.fa_yr ? ` ${d.fa_yr}` : d.Season ? ` ${d.Season}` : ""}</div>}
      {rows(d).map(([k, v]) => <div className="tip-row" key={k}><span>{k}</span><span>{v}</span></div>)}
    </div>
  );
}

// ---------- header + question + data + method ----------

function Header() {
  return (
    <header className="hdr">
      <div className="mark"><span className="dot" /> FA Market<span className="mark-sub">value vs WAR, 2021-2025</span></div>
    </header>
  );
}

function TopStrip() {
  const we = useStats("war_explains_stats.csv");
  const rs = useStats("rp_vs_sp_stats.csv");
  return (
    <div className="strip">
      <div className="q">Is the modern MLB free agent market efficient?<span className="q-sub">A WAR-based analysis</span></div>
      <div className="strip-grid">
        <div className="panel kv">
          <div className="kv-row"><span>Hitter contracts</span><b>339</b></div>
          <div className="kv-row"><span>Pitcher contracts</span><b>424</b></div>
          <div className="kv-row"><span>Signed</span><b>2021-2025</b></div>
          <div className="kv-row"><span>Projections</span><b>ZiPS / Steamer</b></div>
        </div>
        <div className="panel method">
          <div className="formula">going rate = total salary &divide; total projected WAR</div>
          <div className="method-stats">
            <div><b>{we ? Mm(we.going_rate_all / 1e6) : "--"}</b><span>per WAR, hitters</span></div>
            <div><b>{rs ? Mm(rs.going_rate_SP_all / 1e6) : "--"}</b><span>per WAR, starters</span></div>
            <div><b>{rs ? Mm(rs.going_rate_RP_all / 1e6) : "--"}</b><span>per WAR, relievers</span></div>
          </div>
          <div className="datanote">Every MLB free agent contract signed 2021-2025 with projected WAR above 0 (339 hitters, 424 pitchers). Salary is the full contract value; WAR is projected over the whole contract, with aging applied to later years.</div>
        </div>
      </div>
    </div>
  );
}

// ---------- data + methods (the "data" and "method" steps of the arc) ----------

// the three FanGraphs sources, wording pulled from the paper
const DATA_SOURCES = [
  { name: "Projections", tag: "FanGraphs",
    why: "I used ZiPS projections for hitters and Steamer projections for pitchers because each projection system was unreliable in the opposite group in this window. ZiPS was missing strikeout, walk rate, and other rate statistics in its 2021 pitcher projection data, so I used Steamer for pitchers. Steamer, on the other hand, contained display errors in its hitter data." },
  { name: "Salaries", tag: "FanGraphs",
    why: "I also downloaded free agent salary data from FanGraphs for the years 2021-2025." },
  { name: "Actual stats", tag: "FanGraphs",
    why: "The final data I downloaded was actual player performance data from FanGraphs, which I use to compare projections against realized outcomes and to access statistics unavailable in the projections, such as Win Probability Added (WPA)." },
];

// the hitter salary cleaning funnel, wording pulled from the paper
const CLEAN_STEPS = [
  { n: 635, lab: "Raw rows", delta: null,
    note: "In my free agent hitter salary data, there were initially 635 rows." },
  { n: 362, lab: "After cleaning", delta: "−273",
    note: "I filtered out players appearing in the dataset multiple times in the same year, players making below the league minimum ($570,500), players with missing projection data (largely foreign players before their first MLB appearance), and those who didn't fit cleanly into any category (e.g. Shohei Ohtani)." },
  { n: 339, lab: "Final sample", delta: "−23",
    note: "I then kept only players with a first-year WAR projection of at least 0. A negative projection produces meaningless dollars-per-WAR values, and does not show how teams value free agents, as no team would give a salary to a player they project to be worse than a freely available replacement." },
];

function DataSection() {
  const [step, setStep] = useState(CLEAN_STEPS.length - 1);
  const max = CLEAN_STEPS[0].n;
  return (
    <div className="datasec">
      <div className="src-grid">
        {DATA_SOURCES.map((d) => (
          <div className="src-card" key={d.name}>
            <h4>{d.name}</h4>
            <span className="src-src">{d.tag}</span>
            <p>{d.why}</p>
          </div>
        ))}
      </div>
      <div className="funnel-block">
        <div className="funnel-head">Cleaning the hitter salary data <span>click a step</span></div>
        <div className="funnel">
          {CLEAN_STEPS.map((s, i) => (
            <button key={i} className={"fn-step" + (i === step ? " on" : "")} onClick={() => setStep(i)}>
              <span className="fn-n">{s.n}</span>
              <span className="fn-track"><span className="fn-fill" style={{ width: `${(s.n / max) * 100}%` }} /></span>
              <span className="fn-lab">{s.lab}{s.delta && <em>{s.delta}</em>}</span>
            </button>
          ))}
        </div>
        <p className="fn-note">{CLEAN_STEPS[step].note}</p>
        <p className="fn-foot">The same process was conducted for the pitcher salary data, which left me with 424 rows in the pitcher data. Some of the data goes as far back as 2010, but for the purposes of this project I used 2021-2025 projection data.</p>
      </div>
    </div>
  );
}

// one blurb per analysis, sentences taken verbatim from the paper's Methods section
const METHOD_ITEMS = [
  { key: "aging", label: "Aging-adjusted WAR",
    body: "Several of my analyses require a player's projected value over a multi-year contract. I construct total projected WAR by holding the first-year projection constant through age 30, and then declining it each season by a prorated 0.5 WAR per season, with a floor at zero. These choices are deliberate: a uniform decline ensures that my main analysis isn't hinged on prior speculative analysis, scaling by play time avoids unfair punishment to part-time players, starting the aging penalty after age-30 reflects the standard consensus, and the floor at 0 prevents projected value from going negative." },
  { key: "offdef", label: "Offense vs defense",
    body: "I only use 1 year deals for this analysis, to avoid complications from potential systematic aging differences between offensive and defensive players. I also set a minimum WAR at 0.5, as values below this will add non-meaningful noise by flooding the dataset with borderline MLB players. I categorize players as offensive or defensive based on the difference between their projected offensive and defensive value. If Off - Def >= 0, the player is classified as offensive. To test whether offense is paid a premium, I regress salary (AAV) on projected WAR and player type. To test whether offensive players are overpaid more often, I fit an OLS line of salary on projected WAR and label each contract as overpaid or underpaid based on its position above or below the line." },
  { key: "sprp", label: "Relievers vs starters",
    body: "I again restrict to 1 year deals. I first establish that relievers are paid more per WAR than starters by calculating a going rate for each role, taking total salary divided by total projected WAR. Starting pitchers generally project for significantly more WAR than relief pitchers, so if low-WAR pitchers had a mispricing that wasn't dependent on role, this could show up as role-based mispricing. So, I restricted the sample to only include WAR projections as high as the max projected RP WAR projection (0.99), and re-fit salary on projected WAR by role. If relievers are still paid differently than starters in this range, the premium is likely role-based. Finally, to assess whether the mispricing by $/WAR could be plausibly explained as rational, I compare each role's share of the top 50 pitcher-seasons by 2 metrics: WAR and Win Probability Added (WPA), using actual season performance instead of projection." },
  { key: "stars", label: "Stars vs non-stars",
    body: "I use all hitter deals with a first-year projected WAR of greater than 0.5. I bucket players by first-year WAR and place them into 2 groups, a non-star group (0.5-2) and a star group (2+). While I bucket by first-year WAR, I calculate dollars per WAR over the entire contract (total salary divided by total projected WAR), and test the difference in per-contract dollars-per-WAR with a Wilcoxon rank-sum test." },
  { key: "crowd", label: "Crowdsource vs going rate",
    body: "I assess how well a flat price of WAR predicts salary. First, I measure how much of salary a WAR price accounts for on its own: I predict each hitter's AAV by taking the going rate (total salary divided by total projected WAR) times the contract's projected WAR, and report the R² of that prediction against the player's actual AAV, both for one year deals and for all deals. Then, I ask whether the market is able to predict salary better than this flat rate, by comparing my flat rate forecast to FanGraphs crowdsource contract predictions, which are publicly aggregated and released before free agency. To compare, I restrict to contracts where the crowd accurately predicted the number of years correctly, and score each forecast by its R² and Mean Absolute Error." },
  { key: "obp", label: "OBP pricing",
    body: "To test whether OBP is still undervalued, I restrict to one-year hitter deals with a projected wRC+ between 90 and 110 (average-ish hitters). Because wRC+ is an all-encompassing offensive stat, the OBP being higher or lower should have no effect on salary. Within this band, I regress salary on projected OBP. This isolates whether teams misprice OBP." },
  { key: "exit", label: "Average & exit risk",
    body: "To investigate a time trend, I used exit risk as a proxy for a player's valuation. Using actual performance data for every qualified hitter season (250+ plate appearances) across all of MLB from 1980 to 2024, I define a player's exit as his final qualified season (treating 2024 as censored, since those players may still return), and fit a logistic regression, separately by era, of exit on batting average, wRC+, age, defense, and baserunning. I hold wRC+ and age constant, and see the effect of batting average on exit risk between the earlier years (1980-1999), and the modern era (2010-2024)." },
];

function MethodsSection() {
  const [sel, setSel] = useState(0);
  const m = METHOD_ITEMS[sel];
  return (
    <div className="method-grid">
      <nav className="method-nav">
        {METHOD_ITEMS.map((x, i) => (
          <button key={x.key} className={"mnav" + (i === sel ? " on" : "")} onClick={() => setSel(i)}>
            <span className="mnav-num">{`0${i + 1}`}</span>
            <span className="mnav-lab">{x.label}</span>
          </button>
        ))}
      </nav>
      <div className="method-panel">
        <h3 className="mp-title">{m.label}</h3>
        <p className="mp-body">{m.body}</p>
      </div>
    </div>
  );
}

// ---------- sections ----------

function Relievers() {
  const rsS = useStats("rp_vs_sp_stats.csv");
  const lev = useCsv("leverage_top_seasons.csv");
  const levS = useStats("leverage_stats.csv");
  if (!rsS || !lev || !levS) return <Loading />;
  const levRP = lev.filter((r) => r.is_sp === 0), levSP = lev.filter((r) => r.is_sp === 1);
  const tbl = lev.map((r) => ({ ...r, role: r.is_sp === 1 ? "SP" : "RP" }));
  return (
    <div className="detail">
      <div className="detail-main">
        <div className="panel-t">Top pitcher seasons: WAR vs WPA <span className="panel-t-sub">2021-2025 <i className="sw" style={{ background: C.red }} />relievers <i className="sw" style={{ background: C.blue }} />starters</span></div>
        <ResponsiveContainer width="100%" height={320}>
          <ScatterChart margin={{ top: 10, right: 18, bottom: 28, left: 4 }}>
            <CartesianGrid {...grid} />
            <XAxis type="number" dataKey="WAR" domain={[0, 8]} ticks={[0, 2, 4, 6, 8]} {...ax} label={{ value: "WAR", position: "insideBottom", offset: -16, fill: C.muted, fontSize: 11 }} />
            <YAxis type="number" dataKey="WPA" domain={[0, 8]} ticks={[0, 2, 4, 6, 8]} width={36} {...ax} label={{ value: "WPA", angle: -90, position: "insideLeft", offset: 16, fill: C.muted, fontSize: 11 }} />
            <Tooltip content={<Tip rows={(r) => [["Role", r.is_sp === 1 ? "Starter" : "Reliever"], ["WAR", r.WAR.toFixed(1)], ["WPA", r.WPA.toFixed(1)]]} />} />
            <Scatter data={levSP} fill={C.blue} fillOpacity={0.55} />
            <Scatter data={levRP} fill={C.red} fillOpacity={0.85} />
          </ScatterChart>
        </ResponsiveContainer>
        <div className="finding">Relievers cost <b>{M0(rsS.going_rate_RP_all)}</b> per WAR, double the starters at <b>{M0(rsS.going_rate_SP_all)}</b>.</div>
        <div className="lev-stats">
          <div className="lev-stat"><b style={{ color: C.blue }}>{levS.top50_war_RP} / 50</b><span>of the top-50 WAR seasons were relievers, despite more than half of pitchers being relievers</span></div>
          <div className="lev-stat"><b style={{ color: C.red }}>{levS.top50_wpa_RP} / 50</b><span>of the top-50 WPA seasons were relievers</span></div>
        </div>
        <div className="finding">WPA (Win Probability Added) calculates the change in a team's chances of winning a game from each event. Over a full season, this quantifies the contextual impact of a player.</div>
        <div className="finding">Since 2021, <b>0</b> of the top 50 most valuable pitcher seasons by WAR have been by relief pitchers. Meanwhile, more than half of the top 50 most impactful pitcher seasons by WPA (<b>26/50</b>) have been by relief pitchers.</div>
        <div className="finding">Relievers are employed intentionally, and the best are saved for high leverage moments, so their contextual impact can go past their WAR.</div>
        <div className="datanote">Chart and table: every MLB pitcher season 2021-2025 with 40+ innings (all pitchers, not just free agents), actual WAR and actual WPA; shown are the top 50 by either stat. Relievers = under 3 innings per appearance. The going rates are from the 2021-2025 free agent deals (total salary &divide; total projected WAR, all deals with projected WAR above 0).</div>
      </div>
      <div className="detail-side">
        <HeatTable initial={{ key: "WPA", dir: "desc" }}
          columns={[
            { key: "Name", label: "Player" },
            { key: "Season", label: "Yr", num: true },
            { key: "role", label: "" },
            { key: "WAR", label: "WAR", num: true, heat: true, fmt: (v) => v.toFixed(1) },
            { key: "WPA", label: "WPA", num: true, heat: true, fmt: (v) => v.toFixed(1) },
          ]} rows={tbl} />
      </div>
    </div>
  );
}

function OffenseDefense() {
  const d = useCsv("offense_vs_defense.csv");
  const s = useStats("offense_vs_defense_stats.csv");
  if (!d || !s) return <Loading />;
  const off = d.filter((r) => r.player_type === "Offensive");
  const def = d.filter((r) => r.player_type === "Defensive");
  const line = fitLine(d, "WAR_y1", "manual_aav");
  const tipRows = (r) => [
    ["Projected WAR", r.WAR_y1.toFixed(1)],
    ["Salary", M(r.manual_aav)],
    ["Status", r.pay],
  ];
  return (
    <div className="detail">
      <div className="detail-main">
        <div className="panel-t">One-year hitters, salary vs WAR <span className="panel-t-sub"><i className="sw" style={{ background: C.red }} />offense <i className="sw" style={{ background: C.blue }} />defense</span></div>
        <ResponsiveContainer width="100%" height={320}>
          <ScatterChart margin={{ top: 8, right: 16, bottom: 26, left: 8 }}>
            <CartesianGrid {...grid} />
            <XAxis type="number" dataKey="WAR_y1" {...ax} label={{ value: "projected WAR", position: "insideBottom", offset: -16, fill: C.muted, fontSize: 11 }} />
            <YAxis type="number" dataKey="manual_aav" tickFormatter={M0} width={48} {...ax} />
            <Tooltip content={<Tip rows={tipRows} />} />
            <ReferenceLine segment={line} stroke={C.muted} strokeWidth={1.5} strokeDasharray="5 4" ifOverflow="extendDomain" />
            <Scatter data={def} fill={C.blue} fillOpacity={0.6} />
            <Scatter data={off} fill={C.red} fillOpacity={0.7} />
          </ScatterChart>
        </ResponsiveContainer>
        <div className="finding">Offensive players earn <b>+{Mm(s.offense_premium_M)}</b> more at equal WAR ({pval(s.offense_premium_p)}). They have <b>{s.overpaid_OR.toFixed(1)}x</b> the odds of being paid above the WAR line as defensive players ({pval(s.overpaid_OR_p)}).</div>
        <div className="datanote">One-year free agent deals signed 2021-2025 with first-year projected WAR above 0.5 ({s.n_contracts} hitters). Overpaid or underpaid is relative to the salary-on-WAR line fit within this sample, so it means paid more or less than projected WAR alone predicts. Offensive vs defensive is classified from the signing-year ZiPS projection: offensive if projected offensive run value meets or beats defensive value.</div>
      </div>
      <div className="detail-side">
        <HeatTable initial={{ key: "dpw", dir: "desc" }}
          rowTint={(r) => (r.player_type === "Offensive" ? tintRed : tintBlue)}
          columns={[
            { key: "Name", label: "Player" },
            { key: "WAR_y1", label: "Proj", num: true, fmt: (v) => v.toFixed(1) },
            { key: "pay", label: "Pay" },
            { key: "manual_aav", label: "Salary", num: true, heat: true, fmt: M },
          ]} rows={d} />
      </div>
    </div>
  );
}

function StarterReliever() {
  const d = useCsv("rp_vs_sp.csv");
  const s = useStats("rp_vs_sp_stats.csv");
  if (!d || !s) return <Loading />;
  const sp = d.filter((r) => r.Pos === "SP");
  const rp = d.filter((r) => r.Pos === "RP");
  const line = fitLine(d, "WAR_y1", "manual_aav");
  const premium = Math.abs(s.sp_minus_rp_M_at_equal_war);
  const tipRows = (r) => [
    ["Role", r.Pos === "RP" ? "Reliever" : "Starter"],
    ["Projected WAR", r.WAR_y1.toFixed(1)],
    ["Salary", M(r.manual_aav)],
    ["Status", r.pay],
  ];
  return (
    <div className="detail">
      <div className="detail-main">
        <div className="panel-t">One-year pitchers, salary vs WAR <span className="panel-t-sub"><i className="sw" style={{ background: C.red }} />relievers <i className="sw" style={{ background: C.blue }} />starters</span></div>
        <ResponsiveContainer width="100%" height={320}>
          <ScatterChart margin={{ top: 8, right: 16, bottom: 26, left: 8 }}>
            <CartesianGrid {...grid} />
            <XAxis type="number" dataKey="WAR_y1" {...ax} label={{ value: "projected WAR", position: "insideBottom", offset: -16, fill: C.muted, fontSize: 11 }} />
            <YAxis type="number" dataKey="manual_aav" tickFormatter={M0} width={48} {...ax} />
            <Tooltip content={<Tip rows={tipRows} />} />
            <ReferenceLine segment={line} stroke={C.muted} strokeWidth={1.5} strokeDasharray="5 4" ifOverflow="extendDomain" />
            <Scatter data={sp} fill={C.blue} fillOpacity={0.6} />
            <Scatter data={rp} fill={C.red} fillOpacity={0.7} />
          </ScatterChart>
        </ResponsiveContainer>
        <div className="finding">At equal projected WAR, relievers earn <b>+{Mm(premium)}</b> more than starters ({pval(s.sp_vs_rp_p)}).</div>
        <div className="datanote">One-year free agent pitcher deals signed 2021-2025 with first-year projected WAR between 0 and {s.rp_max_war.toFixed(2)}, the highest reliever projection ({s.n_contracts} deals: {s.n_RP} relievers, {s.n_SP} starters). Starters projected above that are excluded so both roles are compared over the same WAR range. Overpaid or underpaid is relative to the salary-on-WAR line fit within this sample. Premium and p-value come from salary ($M) regressed on projected WAR and role.</div>
      </div>
      <div className="detail-side">
        <HeatTable initial={{ key: "manual_aav", dir: "desc" }}
          rowTint={(r) => (r.Pos === "RP" ? tintRed : tintBlue)}
          columns={[
            { key: "Name", label: "Player" },
            { key: "Pos", label: "Role" },
            { key: "WAR_y1", label: "Proj", num: true, fmt: (v) => v.toFixed(1) },
            { key: "pay", label: "Pay" },
            { key: "manual_aav", label: "Salary", num: true, heat: true, fmt: M },
          ]} rows={d} />
      </div>
    </div>
  );
}

function StarPremium() {
  const b = useCsv("star_premium_buckets.csv");
  const s = useStats("star_premium_stats.csv");
  if (!b || !s) return <Loading />;
  return (
    <div className="detail">
      <div className="detail-main wide">
        <div className="panel-t">Dollars per win, by WAR bucket (hitters) <span className="panel-t-sub">{s.n_contracts} deals <i className="sw" style={{ background: C.blue }} />median <i className="sw" style={{ background: C.red }} />overall going rate</span></div>
        <ResponsiveContainer width="100%" height={320}>
          <BarChart data={b} margin={{ top: 18, right: 16, bottom: 22, left: 8 }}>
            <CartesianGrid {...grid} />
            <XAxis dataKey="bucket" {...ax} />
            <YAxis tickFormatter={(v) => `$${v}M`} width={44} {...ax} />
            <Tooltip cursor={{ fill: "#eef1f2" }} content={<Tip rows={(d) => [["Median $/WAR", Mm(d.median_dpw_M)], ["Overall $/WAR", Mm(d.dol_per_war_M)], ["n", d.n]]} />} />
            <Bar dataKey="median_dpw_M" name="Median" fill={C.blue} radius={[2, 2, 0, 0]} isAnimationActive={false} />
            <Bar dataKey="dol_per_war_M" name="Overall" fill={C.red} radius={[2, 2, 0, 0]} isAnimationActive={false} />
          </BarChart>
        </ResponsiveContainer>
        <div className="finding">2+ WAR hitters pay a median of <b>{Mm(s.median_star_M)}</b> per win (overall going rate <b>{Mm(s.going_rate_star_M)}</b>) vs a median of <b>{Mm(s.median_nonstar_M)}</b> (overall <b>{Mm(s.going_rate_nonstar_M)}</b>) below 2 WAR. Stars pay significantly more per win ({pval(s.star_vs_nonstar_p)}, Wilcoxon on per-contract $/WAR).</div>
        <div className="datanote">All free agent hitter deals signed 2021-2025 with first-year projected WAR above 0.5 ({s.n_contracts} deals, one-year and multi-year), bucketed by first-year projected WAR. Median is the per-contract $/WAR; the overall going rate is total contract salary &divide; total aging-adjusted projected WAR.</div>
      </div>
    </div>
  );
}

const WRC = "`wRC+`";
const avgFmt = (v) => v.toFixed(3).replace(/^0/, "");
const fmtP = (p) => (p < 0.001 ? "p < .001" : `p = ${p.toFixed(3).replace(/^0/, "")}`);

function ExitRisk() {
  const coefs = useCsv("exit_risk_coefs.csv");
  const stats = useCsv("exit_risk_stats.csv");
  const [age, setAge] = useState(33);
  const [wrc, setWrc] = useState(100);
  const prob = useMemo(() => {
    if (!coefs || !stats) return null;
    // one risk function per era; Age and wRC+ come from the sliders, Def and BsR are
    // held at each era's own mean, and batting average sweeps across the x-axis
    const riskFn = (era) => {
      const cs = coefs.filter((r) => r.era === era), s = stats.find((r) => r.era === era);
      if (!s) return null;
      const g = (t) => cs.find((r) => r.term === t)?.estimate ?? 0;
      return (a) => 1 / (1 + Math.exp(-(g("(Intercept)") + g("AVG") * a + g(WRC) * wrc + g("Age") * age + g("Def") * s.held_Def + g("BsR") * s.held_BsR)));
    };
    const fPre = riskFn("1_Pre_2000"), fMod = riskFn("3_Modern");
    if (!fPre || !fMod) return null;
    const curve = Array.from({ length: 29 }, (_, i) => {
      const a = 0.200 + i * 0.005;
      return { AVG: a, pre: fPre(a) * 100, mod: fMod(a) * 100 };
    });
    return { curve,
      pPre: stats.find((r) => r.era === "1_Pre_2000").avg_p_value,
      pMod: stats.find((r) => r.era === "3_Modern").avg_p_value };
  }, [coefs, stats, age, wrc]);
  if (!prob) return <Loading />;
  return (
    <div className="detail">
      <div className="detail-side controls">
        <label>Age <b>{age}</b></label>
        <input type="range" min={22} max={40} value={age} onChange={(e) => setAge(+e.target.value)} />
        <label>wRC+ <b>{wrc}</b></label>
        <input type="range" min={60} max={160} value={wrc} onChange={(e) => setWrc(+e.target.value)} />
      </div>
      <div className="detail-main">
        <div className="panel-t">Exit risk by batting average <span className="panel-t-sub">age {age}, wRC+ {wrc} <i className="sw" style={{ background: C.blue }} />1980-99 <i className="sw" style={{ background: C.red }} />2010-24</span></div>
        <ResponsiveContainer width="100%" height={320}>
          <LineChart data={prob.curve} margin={{ top: 14, right: 18, bottom: 24, left: 4 }}>
            <CartesianGrid {...grid} />
            <XAxis dataKey="AVG" type="number" domain={[0.2, 0.34]} ticks={[0.2, 0.24, 0.28, 0.32]} tickFormatter={avgFmt} {...ax} label={{ value: "batting average", position: "insideBottom", offset: -14, fill: C.muted, fontSize: 11 }} />
            <YAxis tickFormatter={(v) => `${v}%`} width={40} domain={[0, 100]} {...ax} />
            <Tooltip content={<Tip rows={(d) => [["AVG", avgFmt(d.AVG)], ["1980-99", `${Math.round(d.pre)}%`], ["2010-24", `${Math.round(d.mod)}%`]]} />} />
            <Line type="monotone" dataKey="pre" stroke={C.blue} strokeWidth={2.5} dot={false} isAnimationActive={false} />
            <Line type="monotone" dataKey="mod" stroke={C.red} strokeWidth={2.5} dot={false} isAnimationActive={false} />
          </LineChart>
        </ResponsiveContainer>
        <div className="finding">Each line is the chance a lineup regular (250+ PA) loses that status the next year, as his batting average changes with age and wRC+ held at the sliders. In the 1980-1999 game, batting average affected a regular's chances of staying in the league on its own ({fmtP(prob.pPre)}). In 2010-2024 it is not statistically significant ({fmtP(prob.pMod)}): once overall offensive value is accounted for, average no longer matters.</div>
        <div className="datanote">Every MLB lineup regular season (250+ PA) from 1980-2024, actual stats, not just free agents. Exit = the player's last 250+ PA season; 2024 seasons are not counted as exits since those careers may continue. Logistic model per era with batting average, wRC+, age, defense, and baserunning; defense and baserunning are held at each era's average.</div>
      </div>
    </div>
  );
}

const METHODS = [{ value: "Crowdsource", label: "Crowdsource" }, { value: "WAR Going Rate", label: "Flat WAR price" }];
const GROUPS = [{ value: "Hitter", label: "Hitters" }, { value: "Pitcher", label: "Pitchers" }];

function CrowdTest() {
  const pred = useCsv("crowd_vs_war_pred.csv");
  const acc = useCsv("crowd_vs_war_accuracy.csv");
  const [group, setGroup] = useState("Hitter");
  const [method, setMethod] = useState("Crowdsource");
  if (!pred || !acc) return <Loading />;
  const pts = pred.filter((r) => r.group === group && r.method === method);
  const aCrowd = acc.find((r) => r.group === group && r.method === "Crowdsource");
  const aRate = acc.find((r) => r.group === group && r.method === "WAR Going Rate");
  const lim = Math.ceil(Math.max(...pts.flatMap((r) => [r.pred, r.manual_aav])) / 5e6) * 5e6;
  return (
    <div className="detail">
      <div className="detail-main">
        <div className="panel-t">
          Predicted vs actual salary
          <span className="panel-t-sub">
            <Seg options={GROUPS} value={group} onChange={setGroup} />
            <Seg options={METHODS} value={method} onChange={setMethod} />
          </span>
        </div>
        <ResponsiveContainer width="100%" height={320}>
          <ScatterChart margin={{ top: 10, right: 18, bottom: 28, left: 8 }}>
            <CartesianGrid {...grid} />
            <XAxis type="number" dataKey="pred" domain={[0, lim]} tickFormatter={M0} {...ax} label={{ value: "predicted AAV", position: "insideBottom", offset: -16, fill: C.muted, fontSize: 11 }} />
            <YAxis type="number" dataKey="manual_aav" domain={[0, lim]} tickFormatter={M0} width={48} {...ax} />
            <Tooltip content={<Tip rows={(r) => [["Predicted", M(r.pred)], ["Actual", M(r.manual_aav)]]} />} />
            <ReferenceLine segment={[{ x: 0, y: 0 }, { x: lim, y: lim }]} stroke={C.muted} strokeWidth={1.5} strokeDasharray="5 4" label={{ value: "perfect call", position: "insideTopRight", fill: C.muted, fontSize: 10.5 }} />
            <Scatter data={pts} fill={method === "Crowdsource" ? C.teal : C.red} fillOpacity={0.65} />
          </ScatterChart>
        </ResponsiveContainer>
        <div className="finding">Two ways to guess a contract's AAV before it signs: the FanGraphs crowdsource median, or the going rate times projected WAR.</div>
        <div className="datanote">2021-2025 free agent deals where the FanGraphs crowd predicted the contract length exactly (60 hitter and 98 pitcher deals with projected WAR above 0), so the head-to-head is fair. Flat WAR price = the group's going rate &times; projected WAR per contract year. The R&sup2; values are computed on this subset only.</div>
      </div>
      <div className="detail-side">
        <div className="lev-stats stacked">
          <div className="lev-stat"><b style={{ color: C.teal }}>{Mm(aCrowd.MAE_M)}</b><span>average miss, crowdsource (R&sup2; {aCrowd.R2.toFixed(2).replace(/^0/, "")}, n = {aCrowd.n})</span></div>
          <div className="lev-stat"><b style={{ color: C.red }}>{Mm(aRate.MAE_M)}</b><span>average miss, flat WAR price (R&sup2; {aRate.R2.toFixed(2).replace(/^0/, "")})</span></div>
        </div>
        <div className="finding">The market guess is about twice as accurate as a pure WAR price. Whatever teams pay for, it is much more than WAR alone.</div>
      </div>
    </div>
  );
}

const obpFmt = (v) => v.toFixed(2);

function ObpSalary() {
  const d = useCsv("obp_salary.csv");
  const s = useStats("obp_salary_stats.csv");
  if (!d || !s) return <Loading />;
  const line = fitLine(d, "OBP_y1", "manual_aav");
  const tipRows = (r) => [
    ["Projected OBP", r.OBP_y1.toFixed(3)],
    ["wRC+", Math.round(r["wRC+_y1"])],
    ["Salary", M(r.manual_aav)],
  ];
  return (
    <div className="detail">
      <div className="detail-main wide">
        <div className="panel-t">One-year hitters, salary vs projected OBP <span className="panel-t-sub">overall offense held roughly constant (wRC+ {s.wrc_lo}-{s.wrc_hi})</span></div>
        <ResponsiveContainer width="100%" height={340}>
          <ScatterChart margin={{ top: 8, right: 16, bottom: 26, left: 8 }}>
            <CartesianGrid {...grid} />
            <XAxis type="number" dataKey="OBP_y1" domain={[0.27, 0.36]} ticks={[0.28, 0.30, 0.32, 0.34, 0.36]} tickFormatter={obpFmt} {...ax} label={{ value: "projected OBP", position: "insideBottom", offset: -16, fill: C.muted, fontSize: 11 }} />
            <YAxis type="number" dataKey="manual_aav" tickFormatter={M0} width={48} {...ax} />
            <Tooltip content={<Tip rows={tipRows} />} />
            <ReferenceLine segment={line} stroke={C.tealHi} strokeWidth={2.5} ifOverflow="extendDomain" />
            <Scatter data={d} fill={C.teal} fillOpacity={0.5} stroke={C.tealHi} strokeWidth={0.5} />
          </ScatterChart>
        </ResponsiveContainer>
        <div className="finding">With overall offense held roughly constant, projected on-base percentage has almost no relationship with salary: R&sup2; <b>{s.r2.toFixed(3).replace(/^0/, "")}</b>, <b>{pval(s.obp_p)}</b>. The on-base skill that Moneyball found underpaid is now absorbed into how teams pay for total offense, not rewarded on its own.</div>
        <div className="datanote">One-year free agent hitter deals signed 2021-2025 with projected wRC+ between {s.wrc_lo} and {s.wrc_hi} ({s.n_contracts} deals), which holds overall offensive value roughly fixed. OBP is the signing-year ZiPS projection; salary is the contract AAV. The line is a simple salary-on-OBP fit, and R&sup2; and the p-value come from it.</div>
      </div>
    </div>
  );
}

function Takeaway() {
  return (
    <div className="takeaway-body">
      <p className="tk-lead">The modern free agent market is not completely efficient based on naive measures of value alone, but the clean and objective inefficiencies of the Moneyball era are gone.</p>
      <ul>
        <li>OBP, which had been undervalued, now has no effect on salary after accounting for overall offense (R&sup2; .003, p = .57). It is priced correctly.</li>
        <li>AVG, which once affected a regular player's risk of losing his job (even after accounting for age and wRC+), now has no statistically significant effect (p = 0.054).</li>
      </ul>
      <p>These are objective because AVG and OBP add nothing to a player's run production after accounting for wRC+.</p>
      <p>The gaps that remain are real but harder to quantify:</p>
      <p className="tk-label">Offense over defense:</p>
      <ul>
        <li>Offensive players have 1.9 times the odds of being overpaid (logistic odds ratio 1.9, p = 0.03) compared with defensive players, but defensive value is based on messy defensive metrics and debated positional adjustments.</li>
      </ul>
      <p className="tk-label">Relievers over starters:</p>
      <ul>
        <li>Relievers receive over 2x more per WAR than their starter counterparts, but WAR may not be properly accounting for their leverage-based value (0% of top 50 WAR, 52% of top 50 WPA).</li>
      </ul>
      <p className="tk-label">Stars vs non-stars:</p>
      <ul>
        <li>Stars receive more dollars-per-WAR than non-stars, but their relative scarcity and the finite number of roster spots may make this rational.</li>
      </ul>
      <p className="tk-close">The market is not clearly efficient, but the obvious inefficiencies of the Moneyball era are gone.</p>
    </div>
  );
}

// ---------- page ----------

const SECTIONS = [
  { id: "data", label: "Data", part: "Data", el: <DataSection /> },
  { id: "method", label: "Methods", part: "Methods", el: <MethodsSection /> },
  { id: "offdef", label: "Offense vs defense", part: "Results", el: <OffenseDefense /> },
  { id: "sprp", label: "Starters vs relievers", part: "Results", el: <StarterReliever /> },
  { id: "stars", label: "Star premium", part: "Results", el: <StarPremium /> },
  { id: "crowd", label: "Predicting salary", part: "Results", el: <CrowdTest /> },
  { id: "relievers", label: "Relievers", part: "Results", el: <Relievers /> },
  { id: "exit", label: "Exit risk", part: "Results", el: <ExitRisk /> },
  { id: "obp", label: "OBP pricing", part: "Results", el: <ObpSalary /> },
  { id: "takeaway", label: "Takeaway", part: "Takeaway", el: <Takeaway /> },
];

// the four parts of the narrative arc, in order, for the big section labels
const PART_NUM = { Data: "01", Methods: "02", Results: "03", Takeaway: "04" };

// active section = the last one whose top has passed under the sticky nav
function useScrollSpy(ids) {
  const [active, setActive] = useState(ids[0]);
  useEffect(() => {
    const onScroll = () => {
      let cur = ids[0];
      for (const id of ids) {
        const el = document.getElementById(id);
        if (el && el.getBoundingClientRect().top <= 130) cur = id;
      }
      // pinned to the bottom = the last section, even if its top never reaches the nav
      if (window.innerHeight + window.scrollY >= document.documentElement.scrollHeight - 4) cur = ids[ids.length - 1];
      setActive(cur);
    };
    window.addEventListener("scroll", onScroll, { passive: true });
    window.addEventListener("resize", onScroll);
    onScroll();
    return () => { window.removeEventListener("scroll", onScroll); window.removeEventListener("resize", onScroll); };
  }, [ids.join(",")]);
  return [active, setActive];
}

export default function App() {
  const [active, setActive] = useScrollSpy(SECTIONS.map((s) => s.id));
  const jump = (id) => {
    setActive(id);
    document.getElementById(id)?.scrollIntoView({ behavior: "smooth", block: "start" });
  };
  return (
    <>
      <Header />
      <main>
        <TopStrip />
        <nav className="secnav">
          <Tabs tabs={SECTIONS} value={active} onChange={jump} />
        </nav>
        {SECTIONS.map((s, i) => {
          const newPart = i === 0 || SECTIONS[i - 1].part !== s.part;
          return (
            <Fragment key={s.id}>
              {newPart && (
                <div className="part-head" id={`part-${s.part.toLowerCase()}`}>
                  <h2 className="part-name">{s.part}</h2>
                  <span className="part-num">{PART_NUM[s.part]} / 04</span>
                </div>
              )}
              <section id={s.id} className="panel detail-panel">{s.el}</section>
            </Fragment>
          );
        })}
        <footer className="ftr">QSS45 Final Project</footer>
      </main>
    </>
  );
}
