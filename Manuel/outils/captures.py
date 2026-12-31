"""captures.py — captures du manuel « La régression linéaire simple » (BayesReg).
Usage : python3 captures.py URL DOSSIER"""
import os, re, sys
from playwright.sync_api import sync_playwright
URL = sys.argv[1]; OUT = sys.argv[2] if len(sys.argv) > 2 else "images"
MJ = os.environ.get("MATHJAX_DIR", "/tmp/claude-0/src/mj/package"); os.makedirs(OUT, exist_ok=True)
erreurs = []
def att(page, x=1.0):
    page.wait_for_timeout(400)
    page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=180000)
    page.wait_for_timeout(int(x * 1000))
SOUS = {"resultats": "sous_analyse", "bf": "sous_analyse", "prediction": "sous_analyse", "mco": "sous_analyse", "calcul": "sous_analyse",
        "repeter": "sous_sim", "planifier": "sous_sim", "suivre": "sous_sim"}
PARENT = {"sous_analyse": "analyse", "sous_sim": "simulations"}
def onglet(page, v):
    if v in SOUS:
        page.locator(f"#onglet a[data-value='{PARENT[SOUS[v]]}']").click(); att(page, 1)
        page.locator(f"#{SOUS[v]} a[data-value='{v}']").click()
    else:
        page.locator(f"#onglet a[data-value='{v}']").click()
    att(page, 2)
def verif(page, c):
    e = [x for x in page.locator(".shiny-output-error:visible").all_inner_texts() if x.strip()]
    if e: erreurs.append(f"{c}: {e}")
def capture(page, nom, sels, marge=6):
    js = """(sels) => { const b = []; const aj = (e) => { const r = e.getBoundingClientRect();
      if (r.width > 0 && r.height > 0) { b.push({x: r.left + scrollX, y: r.top + scrollY, r: r.right + scrollX, b: r.bottom + scrollY}); return; }
      for (const c of e.children) aj(c); };
      for (const s of sels) for (const e of document.querySelectorAll(s)) aj(e); return b; }"""
    bx = page.evaluate(js, sels)
    if not bx: erreurs.append("capture " + nom); return
    x1 = min(b["x"] for b in bx); y1 = min(b["y"] for b in bx); x2 = max(b["r"] for b in bx); y2 = max(b["b"] for b in bx)
    page.screenshot(path=os.path.join(OUT, nom + ".png"), full_page=True,
      clip={"x": max(0, x1 - marge), "y": max(0, y1 - marge), "width": x2 - x1 + 2 * marge, "height": y2 - y1 + 2 * marge})
    print("capture", nom)
ACTIF = "#onglet + div.tab-content > div.tab-pane.active"
with sync_playwright() as p:
    nav = p.chromium.launch()
    page = nav.new_page(viewport={"width": 1500, "height": 1000}, device_scale_factor=1.5)
    page.on("pageerror", lambda e: erreurs.append("pageerror " + str(e)))
    def servir(route):
        rel = re.sub(r"^https://[^/]+/(mathjax/|ajax/libs/mathjax/)?(latest|[0-9.]+)/", "", route.request.url).split("?")[0]
        c = os.path.join(MJ, rel); route.fulfill(path=c) if os.path.exists(c) else route.abort()
    page.route(re.compile(r"https://(mathjax\.rstudio\.com|cdn\.jsdelivr\.net/npm/mathjax@[^/]+|cdnjs\.cloudflare\.com/ajax/libs/mathjax/[^/]+)/.*"), servir)
    page.goto(URL); att(page, 3)
    # Introduction, panneau, cas de référence (chapitres 0 et 1)
    capture(page, "app-introduction", [ACTIF])
    capture(page, "app-panneau", ["form.well"])
    page.click("#charger_scenario"); att(page, 4); verif(page, "Résultats")
    capture(page, "app-resultats", ["#bilan", "#lecture"])
    # Chapitre 10 : compte rendu
    onglet(page, "compte_rendu"); att(page, 2); verif(page, "Compte rendu")
    capture(page, "app-compte-rendu", [ACTIF])
    # Chapitre 2 : onglet Calcul
    onglet(page, "calcul"); att(page, 3); verif(page, "Calcul")
    capture(page, "app-calcul", ["#calcul"])
    # Chapitre 4 : pente, ROPE, effet ; chapitre 5 : Savage–Dickey
    onglet(page, "resultats")
    capture(page, "app-pente-gain", ["#zone_pente", "#pente"])
    page.click("input[name='zone_pente'][value='rope']"); att(page, 2)
    capture(page, "app-pente-rope", ["#zone_pente", "#pente"])
    page.click("input[name='zone_pente'][value='gain']"); att(page, 2)
    capture(page, "app-effet", ["#effet"])
    onglet(page, "bf"); verif(page, "Facteur de Bayes")
    capture(page, "app-savage", ["#savage", "#lecture_savage"])
    capture(page, "app-robustesse", ["#robustesse", "#lecture_robustesse"])
    onglet(page, "introduction"); page.click("input[name='scenario'][value='nette']"); att(page, 1)
    page.click("#charger_scenario"); att(page, 4); onglet(page, "bf"); verif(page, "BF nette")
    capture(page, "app-savage-net", ["#savage"])
    onglet(page, "introduction"); page.click("input[name='scenario'][value='modeste']"); att(page, 1)
    page.click("#charger_scenario"); att(page, 4)
    # Chapitre 6 : prédiction à 15 heures ; chapitre 7 : diagnostics
    onglet(page, "prediction"); page.fill("#x0", "15"); page.locator("#x0").press("Tab"); att(page, 4); verif(page, "Prédiction")
    capture(page, "app-prediction", ["#x0", "#prediction", "#tab_prediction", "#lecture_prediction"])
    page.fill("#x0", "12"); page.locator("#x0").press("Tab"); att(page, 2)
    onglet(page, "diagnostics"); att(page, 2); verif(page, "Diagnostics")
    capture(page, "app-diagnostics", ["#diag_dispo", "#residus", "#influence", "#tab_influence", "#lecture_diag"])
    onglet(page, "activites"); page.click("#act5b"); att(page, 6); verif(page, "Exclusion")
    capture(page, "app-exclusion", ["form.well .shiny-input-container:has(#exclure)", "#diag_dispo", "#residus", "#influence", "#lecture_diag"])
    onglet(page, "introduction"); page.click("input[name='scenario'][value='modeste']"); att(page, 1)
    page.click("#charger_scenario"); att(page, 4)
    # Chapitre 8 : comparaison aux MCO, études répétées, planification
    onglet(page, "mco"); verif(page, "MCO")
    capture(page, "app-mco", ["#mco_lecture", "#comparaison"])
    onglet(page, "activites"); page.click("#act8"); att(page, 2); page.click("#rep_lancer"); att(page, 8); verif(page, "Répéter")
    capture(page, "app-repeter", ["#rep_p", "#rep_bf", "#rep_table", "#rep_lecture"])
    onglet(page, "activites"); page.click("#act9"); att(page, 2); page.click("#pl_lancer"); att(page, 15); verif(page, "Planifier")
    capture(page, "app-planifier", ["#pl_graph", "#pl_lecture"])
    # Chapitre 3 : Données (scénario, simulation, fichier)
    onglet(page, "donnees"); verif(page, "Données")
    capture(page, "app-donnees", ["#tab_donnees", "#nuage", "#lecture_donnees"])
    page.click("input[name='source'][value='simuler']"); att(page, 3); verif(page, "Données simulées")
    capture(page, "app-donnees-sim", ["#tab_donnees", "#nuage", "#lecture_donnees"])
    page.click("input[name='source'][value='fichier']"); att(page, 2)
    page.set_input_files("#fichier_xy", "donnees/anscombe-3.csv"); att(page, 4); verif(page, "Fichier")
    capture(page, "app-fichier", ["form.well div[data-display-if*='fichier']"])
    page.set_input_files("#fichier_xy", "donnees/anscombe-4.csv"); att(page, 4); onglet(page, "diagnostics"); verif(page, "Anscombe 4")
    print(page.inner_text("#lecture_diag"))
    page.click("input[name='source'][value='scenario']"); att(page, 3)
    nav.close()
print("=== Aucune erreur ===" if not erreurs else "ERREURS :\n" + "\n".join(erreurs))
