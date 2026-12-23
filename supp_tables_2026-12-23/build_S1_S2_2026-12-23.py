# Build Supplementary Tables S1 and S2 (2026-12-23) from the 2026-12-09 S1/S2 Word file,
# keeping its exact layout, and from the 2026-12-16 refit bootstrap aggregates.
import copy, pandas as pd, docx
from docx.oxml.ns import qn

SRC = "/workspace/thesis/supp_tables_2026-12-09/output/BS_TBG_SuppTables_S1_S2_2026-12-09.docx"
OUT = "/workspace/thesis/supp_and_fig4_2026-12-23"
tier = pd.read_csv(f"{OUT}/inputs/tiered_combinations_all442_2026-11-25.csv")
agg = pd.read_csv(f"{OUT}/data/aggregates_212_215_297.csv")

def set_par_text(p_el, new):
    """Replace the text of a paragraph whose runs each hold one w:t; keeps first run formatting."""
    ts = p_el.findall('.//' + qn('w:t'))
    assert ts, "no text"
    ts[0].text = new
    ts[0].set('{http://www.w3.org/XML/1998/namespace}space', 'preserve')
    for t in ts[1:]:
        t.text = ""

def body_pars(d):
    return [el for el in d.element.body if el.tag == qn('w:p')]

def ptext(el):
    return ''.join(t.text or '' for t in el.iter(qn('w:t')))

# ---------------- S1 ----------------
FAMS = ["Acanthuridae", "Scaridae", "Holocentridae", "Carangidae", "Lutjanidae"]
REGS = ["MHI", "NWHI", "MARI", "PRIA", "SAMOA"]
REG = dict(zip(REGS, ["MHI", "NWHI", "MARI", "PRIA", "AMSM"]))
fl = tier[tier.flagged == True].copy()
fl['fo'] = fl.FAMILY.map(FAMS.index); fl['ro'] = fl.REGION.map(REGS.index)
fl = fl.sort_values(['fo', 'ro', 'SPECIES'], kind='stable').reset_index(drop=True)
three = (fl.REGION == 'SAMOA') & fl.SPECIES.isin(['SCRU', 'SCSC', 'SCSI'])
keep = fl.species_level & ~three

d = docx.Document(SRC)
body = d.element.body
t1 = d.tables[0]
assert len(t1.rows) == 139
rows_doc = [[c.text for c in r.cells] for r in t1.rows[1:]]
assert [r[2] for r in rows_doc] == list(fl.SPECIES) and [r[1] for r in rows_doc] == list(fl.REGION.map(REG))
removed = {"nonspecies": 0, "refit3": 0}
for i in range(len(fl) - 1, -1, -1):
    if not keep[i]:
        tr = t1.rows[i + 1]._tr
        tr.getparent().remove(tr)
        if not fl.species_level[i]: removed["nonspecies"] += 1
        else: removed["refit3"] += 1
# relabel family
for r in t1.rows:
    for c in r.cells:
        for t in c._tc.iter(qn('w:t')):
            if t.text and 'Scaridae' in t.text:
                t.text = t.text.replace('Scaridae', 'Scarinae')

CAP_S1_OLD_START = "Supplementary Table S1. "
CAP_S1 = ("Species \u00d7 region combinations flagged by the reliability screen (n = 105; 82 of the 105 were among the 297 "
          "combinations recorded at \u2265 5 sites without boundary estimates and were in earlier totals). For each combination: "
          "family, region, NOAA-CREP species code, taxon, number of detection sites, mean \u03c8 and p, uncorrected SSB (tonnes, "
          "95% bootstrap CI), 1/p SSB point estimate (marked unreliable and not used in any total; blank where p = 0) and the "
          "reason for the flag (could not be refitted; non-convergence; unusable standard errors; low p; unstable 1/p correction).")
pars = body_pars(d)
cap = [p for p in pars if ptext(p).startswith("Supplementary Table S1.")][0]
runs_t = cap.findall('.//' + qn('w:t'))
assert runs_t[0].text == CAP_S1_OLD_START
runs_t[1].text = CAP_S1
for t in runs_t[2:]: t.text = ""

# drop everything from the page break paragraph (before S2) onward, keep sectPr
kids = list(body)
pb = [i for i, el in enumerate(kids) if el.tag == qn('w:p') and el.find('.//' + qn('w:br')) is not None]
assert len(pb) == 2, pb
for el in kids[pb[0]:]:
    if el.tag != qn('w:sectPr'):
        body.remove(el)
for el in body.iter(qn('w:t')):
    if el.text and 'Scaridae' in el.text: el.text = el.text.replace('Scaridae', 'Scarinae')
cp = d.core_properties; cp.author = "Bobbie Suarez"; cp.last_modified_by = "Bobbie Suarez"
d.save(f"{OUT}/Supplementary_Table_S1_Flagged_Combinations_2026-12-23.docx")
print("S1 removed:", removed, "rows left:", len(d.tables[0].rows) - 1)

# ---------------- S2 ----------------
MEAS = [("uncorrected", "Uncorrected"), ("occupancy_allsite_psi", "Occupancy-corrected (Eq. 12)"),
        ("occupancy_only_psi", "Recorded-site occupancy"), ("corrected_psi_p", "1/p (Eq. 13)")]
lvl_all = [("all_five_families_all_regions", "ALL_FIVE", "ALL"), ("all_five_families_excl_NWHI", "ALL_FIVE", "ALL_excl_NWHI")]
ROWS = lvl_all + [("family_pooled_all_regions", f, "ALL") for f in FAMS] + \
       [("family_pooled_excl_NWHI", f, "ALL_excl_NWHI") for f in FAMS] + \
       [("region_five_families", "ALL_FIVE", g) for g in REGS] + \
       [("family_region", f, g) for f in FAMS for g in REGS]
assert len(ROWS) == 42
def reg_lab(g):
    return {"ALL": "All regions", "ALL_excl_NWHI": "All regions excl. NWHI"}.get(g, REG.get(g))
def fmt1(x):
    if pd.isna(x): return ""
    if 0 < x < 0.05: return "<0.1"
    return f"{x:,.1f}"
def fmt2(x): return f"{x:.2f}"

def s2_rows(setname):
    dd = agg[agg.set == setname]
    out = []; num = []
    for (lv, f, g) in ROWS:
        x = dd[(dd.level == lv) & (dd.family == f) & (dd.region == g)]
        assert len(x) == 4, (setname, lv, f, g)
        x = x.set_index('measure').loc[[m for m, _ in MEAS]]
        row = ["All five families" if f == "ALL_FIVE" else f.replace("Scaridae", "Scarinae"), reg_lab(g), str(int(x.n.iloc[0]))]
        for m, _ in MEAS:
            row.append(f"{fmt1(x.loc[m, 'point_t'])}\n({fmt1(x.loc[m, 'ci_lo_t'])}\u2013{fmt1(x.loc[m, 'ci_hi_t'])})")
        for m, _ in MEAS:
            row.append(f"{fmt2(x.loc[m, 'ci_hi_t'] / x.loc[m, 'point_t'])}\n{fmt2(x.loc[m, 'boot_mean_t'] / x.loc[m, 'point_t'])}")
        out.append(row)
        for m, lab in MEAS:
            num.append(dict(Set=setname, Family=row[0], Region=row[1], n_combinations=int(x.n.iloc[0]), Estimator=lab,
                            Point_t=x.loc[m, 'point_t'], CI_lo_t=x.loc[m, 'ci_lo_t'], CI_hi_t=x.loc[m, 'ci_hi_t'],
                            Boot_mean_t=x.loc[m, 'boot_mean_t'],
                            Upper_over_point=x.loc[m, 'ci_hi_t'] / x.loc[m, 'point_t'],
                            BootMean_over_point=x.loc[m, 'boot_mean_t'] / x.loc[m, 'point_t']))
    return out, num

A, numA = s2_rows("screened_215")
B, numB = s2_rows("all_297")

def set_cell_lines(tc, text):
    lines = text.split("\n")
    ts = tc.findall('.//' + qn('w:t'))
    assert len(ts) == len(lines), (text, [t.text for t in ts])
    for t, l in zip(ts, lines):
        t.text = l

d = docx.Document(SRC)
body = d.element.body
kids = list(body)
# remove S1 part: everything before the S2 caption
s2cap_i = [i for i, el in enumerate(kids) if el.tag == qn('w:p') and ptext(el).startswith("Supplementary Table S2.")][0]
for el in kids[:s2cap_i]:
    body.remove(el)
# S2 caption (user's final wording, 23 Dec)
CAP_S2 = ("Uncorrected, occupancy-corrected (Eq. 12), recorded-site occupancy and 1/p (Eq. 13) standing stock biomass "
          "(tonnes, 95% bootstrap CI) by family, region and pooled, for the 215 combinations that passed the reliability "
          "screen and for all 297 combinations recorded at \u2265 5 sites without boundary estimates (including the 82 flagged), "
          "with the ratios of the upper confidence limit and of the bootstrap mean to the point estimate as measures of right "
          "skew. Both sets use the same 1000 bootstrap replicates (seed 20261125).")
cap = [p for p in body_pars(d) if ptext(p).startswith("Supplementary Table S2.")][0]
rt = cap.findall('.//' + qn('w:t'))
assert rt[0].text == "Supplementary Table S2. "
rt[1].text = CAP_S2
for t in rt[2:]: t.text = ""
for p in body_pars(d):
    tx = ptext(p)
    if tx.startswith("Part A."):
        set_par_text(p, "Part A. The 215 combinations that passed the reliability screen")
    elif tx.startswith("Part B."):
        set_par_text(p, "Part B. All 297 combinations recorded at \u2265 5 sites without boundary estimates (including the 82 flagged)")
for tbl, data in zip(d.tables, [A, B]):
    assert len(tbl.rows) == 44
    labels = [[c.text for c in r.cells][:2] for r in tbl.rows[2:]]
    for r_i, row in enumerate(data):
        tr = tbl.rows[r_i + 2]
        old = [c.text for c in tr.cells]
        assert old[1] == row[1] and old[0].replace("Scaridae", "Scarinae") == row[0], (old[:2], row[:2])
        tcs = tr._tr.findall(qn('w:tc'))
        for c_i, val in enumerate(row):
            if "\n" in val or "\n" in old[c_i]:
                set_cell_lines(tcs[c_i], val)
            else:
                ts = tcs[c_i].findall('.//' + qn('w:t'))
                ts[0].text = val
                for t in ts[1:]: t.text = ""
for el in body.iter(qn('w:t')):
    if el.text and 'Scaridae' in el.text: el.text = el.text.replace('Scaridae', 'Scarinae')
cp = d.core_properties; cp.author = "Bobbie Suarez"; cp.last_modified_by = "Bobbie Suarez"
d.save(f"{OUT}/Supplementary_Table_S2_Screened_vs_Unscreened_SSB_2026-12-23.docx")
pd.DataFrame(numA + numB).to_csv(f"{OUT}/data/S2_numeric_215_297_2026-12-23.csv", index=False)
print("S2 written")
