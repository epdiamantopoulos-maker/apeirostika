// Κοινά εργαλεία των βίντεο: ομαλές μεταβάσεις, σκηνές, κάρτα τέλους.
const ease = x => x < 0 ? 0 : x > 1 ? 1 : x * x * (3 - 2 * x);
const fadeIn = (t, a, d = 0.4) => ease((t - a) / d);
const lerp = (a, b, s) => a + (b - a) * s;
const $ = id => document.getElementById(id);
// scenes: [[id, αρχή, τέλος], ...]· κάθε σκηνή μπαίνει και βγαίνει με ομαλή μετάβαση
function showScenes(t, scenes) {
  for (const [id, a, b] of scenes) {
    const el = $(id);
    el.style.opacity = Math.min(ease((t - a) / 0.4), ease((b - t) / 0.4));
    el.style.transform = `translateY(${(1 - ease((t - a) / 0.5)) * 30}px)`;
  }
}
// μικρός βοηθός για στοιχεία SVG
function svgEl(parent, tag, attrs) {
  const e = document.createElementNS("http://www.w3.org/2000/svg", tag);
  for (const k in attrs) e.setAttribute(k, attrs[k]);
  parent.appendChild(e); return e;
}
// κάρτα τέλους με το λογότυπο· line = η φράση πάνω από το apeirostika.com
function endCard(id, line) {
  const d = document.createElement("div"); d.className = "scene"; d.id = id;
  d.innerHTML = `<svg width="260" height="260" viewBox="0 0 64 64" style="position:absolute;left:80px;top:380px">
      <circle cx="32" cy="32" r="30" fill="#1f6f6b"/>
      <path d="M 32 45 L 32 33 C 37 24 44 22 52 27 L 52 45 Z" fill="#f28e2b"/>
      <line x1="29.5" y1="45.5" x2="54.5" y2="45.5" stroke="#ffffff" stroke-opacity="0.75" stroke-width="1.8"/>
      <path d="M 32 15 C 29.5 11 24.5 12 24 18.5 L 22.5 43.5 C 22 51 17 52 14.5 48.5" fill="none" stroke="#ffffff" stroke-width="4.2" stroke-linecap="round"/></svg>
    <div style="position:absolute;left:80px;right:160px;top:700px;display:flex;flex-direction:column;gap:36px">
      <div class="big" style="position:static">Apeirostika</div>
      <div class="mid" style="position:static">${line}</div>
      <div class="mid hl" style="position:static;font-weight:800">apeirostika.com</div>
      <div class="mid" style="position:static;color:#1f6f6b">🔗 Σύνδεσμος στο προφίλ</div>
    </div>`;
  document.body.appendChild(d);
}
