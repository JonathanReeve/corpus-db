# Plan: Example 6 — *Mapping the Five-Foot Shelf: A Geographic Atlas of the Harvard Classics*

> **Slug:** `harvard-classics-geographic-map`
> **Dual Deliverable:** (1) An interactive scholarly notebook at `/examples/harvard-classics-geographic-map` (strict MLA prose, REST API-native, interactive Plotly geographic maps) **and** (2) an embedded interactive geographic map directly on the featured subcorpus page `/subcorpora/harvard-classics`!

---

## 1. Literary & Curatorial Framing
When Harvard president Charles W. Eliot assembled *The Harvard Classics* ("Dr. Eliot's Five-Foot Shelf of Books," 1909–1910), he promised working readers a liberal education spanning human civilization—from Homer's *Odyssey* and the *Analects* of Confucius to Molière's *Tartuffe*, Goethe's *Faust*, and Darwin's *Origin of Species*. Yet how "global" was Eliot's canon in actual geographic practice?

Following Franco Moretti's *Atlas of the European Novel* (1998) and Matthew Wilkens's computational literary geography, mapping the original geographic provenance of all **111 works** in Corpus-DB's `harvard-classics` subcorpus turns an abstract canon debate into an immediate spatial argument—visually exposing the dense concentration around Athens, Rome, London, Paris, Weimar, and Boston alongside the dramatic sparsity of Asia, Africa, and Latin America.

---

## 2. Geocoding Pipeline (Origin Locations for All 111 Works)
For each work in `GET /api/v1/subcorpora/harvard-classics`, determine its canonical **origin location** (latitude, longitude, historical place name, modern country/region, and geographic provenance source):

1. **Primary Metadata Signals from Corpus-DB + Wikidata:**
   - Author birthplace / floruit city (`P19` place of birth / `P937` work location / `P27` country of citizenship via Wikidata QIDs already stored on `agent.wikidata_qid`), cross-checked with work-level `P495` (country of origin) and `P840` (narrative location).
   - Historical polities mapped to precise classical/historical coordinates (e.g., *Ionian League* → Smyrna/Chios, Greece; *Classical Athens* → Athens; *Lu* → Qufu, Shandong, China; *Ancient Rome* → Rome; *Kingdom of Judah* → Jerusalem; *Vedic/Epic India* → Kurukshetra / Northern India; *Weimar* → Weimar, Germany; *Paris* → Paris; *Stratford/London* → London; *La Mancha / Madrid* → Madrid).
2. **Curated Verification Table (`corpora/enrichment/harvard_classics_geo.json` & `maps/geo_harvard-classics.json`):**
   - Because the Harvard Classics subcorpus is a fixed, canonical 111-work set, we combine automated Wikidata SPARQL extraction (`P19`/`P937`/`P495`/`P840` + `P625` coordinates) with a human-audited override table so every single iconic work lands on its exact historical pin (*Odyssey* in Greece, *Tartuffe* in Paris, *Analects* in Qufu, *Bhagavad Gita* in India, *Beowulf* in Denmark/Anglo-Saxon England, *Divine Comedy* in Florence, *Don Quixote* in Spain, *Two Years Before the Mast* in Boston/California).
   - Slight deterministic jitter (`±0.15°`) or spiderfy/clustering for crowded literary capitals (Athens, Rome, London, Paris) so every individual work remains clickable and inspectable!

---

## 3. Notebook Analyses & Interactive Maps (`examples/harvard-classics-geographic-map.ipynb`)
- **Map 1 — Interactive World Atlas of the Harvard Classics (Plotly `scatter_geo`, Natural Earth projection):**
  - Every work plotted at its historical origin location, colored by **Historical Era** (Antiquity `< 500 CE`, Medieval & Renaissance `500–1650`, Enlightenment `1650–1800`, Nineteenth Century `1800–1910`) and sized by word count or Corpus-DB download popularity.
  - Hover card displays: Title, Author, Original Year, Historical Origin City/Polity, Genre/Form, and direct link to `/works/{work_id}`.
- **Map 2 — Zoomed Inset of Europe & the Mediterranean (Plotly `scatter_geo`, `scope="europe"`):**
  - Untangles the extraordinary density of the classical Mediterranean (Athens, Rome, Florence) and Northern European capitals (London, Edinburgh, Paris, Weimar, Geneva).
- **Chart 3 — Spatio-Temporal Migration of the Canon (Longitude/Region Over Time, 800 BCE – 1909 CE):**
  - Interactive Plotly timeline showing how Eliot's "universal" canon jumps from the Eastern Mediterranean & East/South Asia in Antiquity to Italy/Britain/France in the Renaissance, and finally narrows overwhelmingly to Anglophone Britain and New England in the nineteenth century.
- **Literary-Critical Discussion (MLA style):** Engages Charles W. Eliot's 1909 *Introduction* to the Harvard Classics, Franco Moretti (1998), Pascale Casanova (*The World Republic of Letters*, 1999), and John Guillory (*Cultural Capital*, 1993) on how canon formation constructs a geography of cultural authority.

---

## 4. Embedding the Geographic Map on `/subcorpora/harvard-classics`
- Store the lightweight verified coordinates artifact at `maps/geo_harvard-classics.json` (served via `GET /api/v1/subcorpora/harvard-classics/geo` or embedded in the subcorpus snapshot).
- On `crates/corpus-server/templates/subcorpus.html`, when `summary.slug == "harvard-classics"` (or whenever a subcorpus has a geographic map artifact!), render an interactive **Geographic Origins of the Harvard Classics** card (Leaflet or Plotly `scatter_geo`, matching the site's light/dark theme) right alongside the existing **Explore UMAP/PaCMAP Literary Map** button, with clickable pins linking directly to each work's `/works/{work_id}` page!
