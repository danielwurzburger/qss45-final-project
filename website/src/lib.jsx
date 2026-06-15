import { useEffect, useState } from "react";
import Papa from "papaparse";

// Baseball Savant-style palette: light cool gray page, white panels, teal accent,
// blue->red diverging for the data (Savant's poor->great).
export const C = {
  bg:     "#eceff1",
  panel:  "#ffffff",
  border: "#d6dde0",
  teal:   "#0e7c86",
  tealHi: "#0a5b63",
  ink:    "#17222c",
  muted:  "#69757f",
  red:    "#c4382c",
  blue:   "#34619f",
};

// diverging color, t in [0,1]: blue -> pale -> red (solid, for bars/markers)
export function heat(t) {
  t = Math.max(0, Math.min(1, t));
  const L = (a, b, u) => Math.round(a + (b - a) * u);
  if (t < 0.5) { const u = t / 0.5; return `rgb(${L(52,234,u)},${L(97,238,u)},${L(159,240,u)})`; }
  const u = (t - 0.5) / 0.5; return `rgb(${L(234,196,u)},${L(238,56,u)},${L(240,44,u)})`;
}

// light cell tint for tables (low = faint blue, high = faint red)
export function heatBg(t) {
  t = Math.max(0, Math.min(1, t));
  if (t < 0.5) { const u = 1 - t / 0.5; return `rgba(52,97,159,${(0.06 + 0.34 * u).toFixed(3)})`; }
  const u = (t - 0.5) / 0.5; return `rgba(196,56,44,${(0.06 + 0.42 * u).toFixed(3)})`;
}

export function useCsv(name) {
  const [rows, setRows] = useState(null);
  useEffect(() => {
    let alive = true;
    Papa.parse(`${import.meta.env.BASE_URL}data/${name}`, {
      download: true, header: true, dynamicTyping: true, skipEmptyLines: true,
      complete: (res) => { if (alive) setRows(res.data); },
    });
    return () => { alive = false; };
  }, [name]);
  return rows;
}

export function useStats(name) {
  const rows = useCsv(name);
  if (!rows) return null;
  const o = {};
  rows.forEach((r) => (o[r.stat] = r.value));
  return o;
}

export const M  = (x) => (x == null ? "" : `$${(x / 1e6).toFixed(1)}M`);
export const Mm = (x) => (x == null ? "" : `$${x.toFixed(1)}M`);
export const M0 = (x) => `$${Math.round(x / 1e6)}M`;
export const pctOf = (x) => `${Math.round(x * 100)}%`;
export const pval = (p) => (p < 0.001 ? "p<.001" : `p=${(p < 0.01 ? p.toFixed(3) : p.toFixed(2)).replace(/^0/, "")}`);

// Savant-style tab strip
export function Tabs({ tabs, value, onChange }) {
  return (
    <div className="tabs">
      {tabs.map((t) => (
        <button key={t.id} className={"tab" + (t.id === value ? " on" : "")} onClick={() => onChange(t.id)}>
          {t.label}
        </button>
      ))}
    </div>
  );
}

// segmented control (smaller, for in-panel toggles)
export function Seg({ options, value, onChange }) {
  return (
    <div className="seg">
      {options.map((o) => {
        const v = o.value ?? o, lab = o.label ?? o;
        return <button key={v} className={"seg-btn" + (v === value ? " on" : "")} onClick={() => onChange(v)}>{lab}</button>;
      })}
    </div>
  );
}

// Savant percentile-style bar: label, a filled track colored by magnitude, value at the end
export function Bullet({ label, t, value }) {
  return (
    <div className="bullet">
      <div className="bullet-lab">{label}</div>
      <div className="bullet-track">
        <div className="bullet-fill" style={{ width: `${Math.max(2, t * 100)}%`, background: heat(t) }} />
        <span className="bullet-val" style={{ left: `${Math.max(2, t * 100)}%` }}>{value}</span>
      </div>
    </div>
  );
}

// dense, sortable, heat-shaded table (Savant statcast-table style)
export function HeatTable({ columns, rows, initial, rowTint }) {
  const [sort, setSort] = useState(initial || { key: columns[0].key, dir: "asc" });
  const ranges = {};
  columns.forEach((c) => {
    if (c.heat) {
      const vals = rows.map((r) => r[c.key]).filter((v) => typeof v === "number");
      ranges[c.key] = [Math.min(...vals), Math.max(...vals)];
    }
  });
  const sorted = [...rows].sort((a, b) => {
    const va = a[sort.key], vb = b[sort.key], d = sort.dir === "desc" ? -1 : 1;
    if (typeof va === "number" && typeof vb === "number") return (va - vb) * d;
    return String(va).localeCompare(String(vb)) * d;
  });
  const click = (k) => setSort((s) => (s.key === k ? { key: k, dir: s.dir === "desc" ? "asc" : "desc" } : { key: k, dir: "desc" }));
  return (
    <div className="heat-wrap">
      <table className="heat">
        <thead>
          <tr>{columns.map((c) => (
            <th key={c.key} className={(c.num ? "num " : "") + (sort.key === c.key ? "sorted" : "")} onClick={() => click(c.key)}>
              {c.label}{sort.key === c.key ? (sort.dir === "desc" ? " ▾" : " ▴") : ""}
            </th>
          ))}</tr>
        </thead>
        <tbody>
          {sorted.map((r, i) => (
            <tr key={i} style={rowTint ? { background: rowTint(r) } : undefined}>
              {columns.map((c) => {
                let bg;
                if (c.heat && typeof r[c.key] === "number") {
                  const [lo, hi] = ranges[c.key];
                  bg = heatBg(hi === lo ? 0.5 : (r[c.key] - lo) / (hi - lo));
                }
                return <td key={c.key} className={c.num ? "num" : ""} style={bg ? { background: bg } : undefined}>
                  {c.fmt ? c.fmt(r[c.key], r) : r[c.key]}
                </td>;
              })}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

export function Loading() { return <div className="loading">loading</div>; }
