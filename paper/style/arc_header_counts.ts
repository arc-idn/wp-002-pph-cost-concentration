
const STATEMENTS = /^(contributors|declaration of interests?|data sharing|role of the funding source|ethic|use of artificial intelligence|acknowledg|references|additional information|internal note|supplementary|abbreviations|list of abbreviations|declarations|declaration of generative ai|credit authorship|declaration of competing interests?|competing interests?|funding|data availability|author contributions|reflexivity statement)/i;

function strip(s: string): string {
  return s.replace(/<[^>]+>/g, " ").replace(/&nbsp;/g, " ").replace(/&amp;/g, "&").replace(/&[a-z#0-9]+;/gi, " ");
}
function words(s: string, prose = false): number {
  let x = s;
  const tags = ["script", "style", "svg", "table", "figure", "figcaption", "sup"].concat(prose ? ["pre", "details"] : []);
  x = x.replace(/<math\b[\s\S]*?<\/math>/gi, " [eq] ");
  x = x.replace(/<p><strong>(Figure|Table) S?\d+\.[\s\S]*?<\/p>/g, " ").replace(/<p><strong>Keywords:[\s\S]*?<\/p>/g, " ");
  for (const t of tags) x = x.replace(new RegExp(`<${t}\\b[\\s\\S]*?</${t}>`, "gi"), " ");
  x = x.replace(/<span class="math (inline|display)">[\s\S]*?<\/span>/g, " [eq] ");
  return strip(x).split(/\s+/).filter((w) => w && w !== "<section" && /[A-Za-z0-9]/.test(w)).length;
}
function headText(h: string): string {
  return strip(h).replace(/^\s*[\d.]+\s+/, "").trim();
}
function fmt(n: number): string {
  return n.toLocaleString("en-US");
}

function counts(html: string) {
  const header = html.match(/<header id="title-block-header"[\s\S]*?<\/header>/);
  const doc = header ? strip((header[0].match(/class="arc-doc"[^>]*>([\s\S]*?)<\/p>/) || ["", ""])[1]).trim() : "";
  const paper = /research article/i.test(doc);
  const a = html.indexOf("<main"), b = html.lastIndexOf("</main>");
  let main = a >= 0 && b > a ? html.slice(a, b) : html;
  if (header) main = main.replace(header[0], " ");
  const h1 = [...main.matchAll(/<h1\b[^>]*>([\s\S]*?)<\/h1>/gi)].map((m) => ({ at: m.index ?? 0, end: (m.index ?? 0) + m[0].length, name: headText(m[1]) }));
  const sec = (i: number) => main.slice(h1[i].end, i + 1 < h1.length ? h1[i + 1].at : main.length);
  const find = (re: RegExp) => h1.findIndex((h) => re.test(h.name));
  const out: Record<string, number | null> = { words: null, summary: null, tables: null, figures: null, stables: null, sfigures: null, refs: null };
  let span = main;
  if (paper) {
    const s = find(/^(introduction|background)$/i),
      e = h1.findIndex((h, i) => i > s && STATEMENTS.test(h.name));
    if (s >= 0) {
      span = main.slice(h1[s].at, e > s ? h1[e].at : main.length);
      out.words = words(span);
    }
    const su = find(/^(summary|abstract)$/i);
    if (su >= 0) {
      const body = sec(su), stop = body.search(/<h[2-4]\b[^>]*>\s*(?:<[^>]+>\s*)*(highlights|key messages|research in context|keywords)/i);
      out.summary = words(stop > 0 ? body.slice(0, stop) : body);
    }
  } else {
    const r = find(/^references$/i);
    span = main.slice(0, r >= 0 ? h1[r].at : main.length);
    out.words = words(span, true);
  }
  const labels = new Set<string>();
  for (const m of main.matchAll(/(?:<figcaption[^>]*>|<caption[^>]*>|<b>|<strong>|<th[^>]*gt_title[^>]*>|<td[^>]*gt_title[^>]*>)\s*(?:<[^>]+>\s*)*(Figure|Table)\s+([A-Z]?\d+)[.:]/g)) labels.add(`${m[1]} ${m[2]}`);
  for (const m of main.matchAll(/id="ex-(table|figure)-(s?\d+)"/g)) labels.add(`${m[1] === "table" ? "Table" : "Figure"} ${m[2].toUpperCase()}`);
  const n = (kind: string, supp: boolean) => [...labels].filter((l) => l.startsWith(kind) && !/\sA\d/.test(l) && /\sS\d/.test(l) === supp).length;
  out.figures = n("Figure", false); out.tables = n("Table", false);
  out.sfigures = n("Figure", true); out.stables = n("Table", true);
  if (!paper && out.figures + out.tables === 0) {
    out.figures = new Set([...main.matchAll(/id="(fig-[^"]+)"/g)].map((m) => m[1])).size;
    out.tables = new Set([...main.matchAll(/id="(tbl-[^"]+)"/g)].map((m) => m[1])).size;
  }
  const cited = new Set<string>();
  for (const m of (paper ? span : main).matchAll(/data-cites="([^"]+)"/g)) m[1].split(/\s+/).forEach((k) => cited.add(k));
  out.refs = cited.size || (main.match(/class="csl-entry"/g) || []).length;
  return { paper, out };
}

function fill(path: string) {
  let html = Deno.readTextFileSync(path);
  if (!/class="[^"]*arc-paper-header/.test(html)) return;
  const { paper, out } = counts(html);
  html = html.replace(/<span class="arc-n" data-n="(\w+)">[^<]*<\/span>/g, (_m, k) => `<span class="arc-n" data-n="${k}">${out[k] == null ? "" : fmt(out[k] as number)}</span>`);
  const drop = (cell: string) => { html = html.replace(new RegExp(`\\s*<div class="arc-cell" data-cell="${cell}">[\\s\\S]*?</div></div>`), ""); };
  if (!paper) { drop("summary"); drop("supplement"); html = html.replace(/(data-cell="words"><div class="arc-k">)Main text/, "$1Text"); }
  if (paper && !(out.stables || out.sfigures)) drop("supplement");
  if (out.summary == null) drop("summary");
  html = html.replace(/(data-n="(?:s?tables|s?figures)">1<\/span>\s*)(table|figure)s/g, "$1$2");
  Deno.writeTextFileSync(path, html);
  console.log(`arc header counts: ${path.split("/").pop()} ${JSON.stringify(out)}`);
}

const args = Deno.args.length ? Deno.args : (Deno.env.get("QUARTO_PROJECT_OUTPUT_FILES") || "").split("\n");
const root = Deno.env.get("QUARTO_PROJECT_OUTPUT_DIR") || ".";
for (const f of args.map((x) => x.trim()).filter((x) => x.endsWith(".html"))) {
  const p = f.startsWith("/") ? f : `${root}/${f}`;
  try { fill(p); } catch (e) { console.error(`arc header counts: ${f}: ${e}`); }
}
