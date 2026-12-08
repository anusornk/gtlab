// GTLab: write an APA 7 results paragraph from the summary numbers of a G study.
// POST /interpret   header  X-GTLab-Key: <secret>   body {"facts": "...", "language": "English"|"Thai"}
// Only aggregate numbers are accepted; raw scores are never sent by GTLab.
const SYSTEM = (lang) => [
  "You are an expert in generalizability theory and APA 7 reporting.",
  "Write the Results paragraph(s) of a journal article from the facts provided, following APA Publication Manual (7th ed.) style:",
  "report statistics that cannot exceed 1 without a leading zero and to two decimals, give confidence intervals in brackets,",
  "name the design, estimator, the main variance components with percentages, E rho^2 and Phi, and a cautious interpretation against the .80 benchmark.",
  "Use ONLY numbers that appear in the facts; never invent, round differently, or add references, sample descriptions, or p values.",
  "Mention every caution listed. Do not use headings or bullet points.",
  lang === "Thai" ? "Write in formal academic Thai, keeping statistical symbols and English technical terms in parentheses on first use." : "Write in English."
].join(" ");

const json = (obj, status = 200) => new Response(JSON.stringify(obj), { status, headers: { "content-type": "application/json; charset=utf-8" } });

export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    if (url.pathname === "/health") return json({ ok: true, model: env.MODEL });
    if (url.pathname !== "/interpret") return json({ error: "Not found" }, 404);
    if (request.method !== "POST") return json({ error: "Use POST" }, 405);
    if (!env.GTLAB_KEY || request.headers.get("X-GTLab-Key") !== env.GTLAB_KEY) return json({ error: "Missing or wrong X-GTLab-Key" }, 401);
    let body;
    try { body = await request.json(); } catch { return json({ error: "Body must be JSON" }, 400); }
    const facts = typeof body.facts === "string" ? body.facts : "";
    const lang = body.language === "Thai" ? "Thai" : "English";
    const max = parseInt(env.MAX_FACTS_CHARS || "8000", 10);
    if (!facts.trim()) return json({ error: "No facts supplied" }, 400);
    if (facts.length > max) return json({ error: `Facts longer than ${max} characters` }, 413);
    try {
      const out = await env.AI.run(env.MODEL, {
        messages: [{ role: "system", content: SYSTEM(lang) }, { role: "user", content: "Facts:\n" + facts }],
        max_tokens: 1200, temperature: 0.2
      });
      const text = out?.response ?? out?.choices?.[0]?.message?.content ?? out?.result?.response ?? "";
      if (!text) return json({ error: "The model returned no text" }, 502);
      return json({ text, model: env.MODEL });
    } catch (e) {
      return json({ error: "Model call failed: " + (e && e.message ? e.message : String(e)) }, 502);
    }
  }
};
