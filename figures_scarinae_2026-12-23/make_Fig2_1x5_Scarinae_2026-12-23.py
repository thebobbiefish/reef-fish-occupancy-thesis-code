"""Rebuild manuscript Fig. 2 (1 x 5 strip embedded in rev5.18c) with Scarinae.
Derived from ../../results_5fam/make_5fam.py (model-selection block + Fig. 2 plotting
block), run in a copy folder so the originals stay untouched. Only change: the
second panel title 'Scaridae' is drawn as 'Scarinae' (data key stays Scaridae).
Plain text, CRLF line endings.
"""
"""Five-family tables & figures (Acanthuridae, Scaridae, Carangidae, Lutjanidae, Holocentridae).
Inputs: results_5fam/S1,S2 (from build5.py = results_build/build.py with FOCAL = 5 families),
GOF: gof/GOF_species_region.csv (4 families, full500 run) + gof/results/parts/holo250 (Holocentridae, same R script/settings, 250 reps)."""
import glob, numpy as np, pandas as pd, matplotlib; matplotlib.use('Agg'); import matplotlib.pyplot as plt, math
B='/workspace/thesis/'; import os
O=os.environ.get('O5',B+'results_5fam/'); T=O+'tables/'; FG=O+'figures/'
F5=['Acanthuridae','Scaridae','Carangidae','Lutjanidae','Holocentridae']; REG=['MHI','NWHI','MARI','PRIA','SAMOA']
RL={'MHI':'MHI','NWHI':'NWHI','MARI':'Marianas','PRIA':'PRIA','SAMOA':'Am. Samoa'}
S=pd.read_csv(O+'S1_species_psi_p_by_region.csv'); S=S[S.FAMILY.isin(F5)&S.species_level].copy()
sp=pd.read_csv(O+'S2_species_SSB_by_region.csv'); sp=sp[sp.FAMILY.isin(F5)].copy()
S=S.merge(sp[['REGION','SPECIES','boundary','ssb_set']],on=['REGION','SPECIES'],how='left')
S['reliable']=S.ssb_set.fillna(False).astype(bool)
# ---- model selection (all 20 models, top = lowest AIC; dAIC<=2 frequency) for 5 families
import sys; sys.path.insert(0,B+'results_build')
MM=pd.concat([pd.read_csv(B+'drive/outputs/'+f,encoding='latin-1').assign(REGION=r) for r,f in {'MHI':'MHI_MODELS_MERGED.csv','NWHI':'NWHI_MODEL_MERGE.csv','MARI':'MARIANA_MODEL_MERGE.csv','PRIA':'PRIA_MODEL_MERGE.csv','SAMOA':'SAMOA_MODEL_MERGE.csv'}.items()],ignore_index=True)
MM['SPECIES']=MM.SPECIES.astype(str).str.strip().str.upper(); MM['DAIC']=pd.to_numeric(MM.DAIC,errors='coerce')
from common import CANON, parse_model
_C={(frozenset(a),frozenset(b)):k for k,(a,b) in CANON.items()}; MM['MODEL_ID']=MM.Model.map(lambda s:_C.get(parse_model(s)))
key=S[['REGION','SPECIES','FAMILY']].assign(SPECIES=lambda d:d.SPECIES.str.upper())
M5=MM.merge(key,on=['REGION','SPECIES'])
top=M5.sort_values('DAIC').drop_duplicates(['REGION','SPECIES'])
w2=M5[M5.DAIC<=2]
ms=[]
for fam in F5:
    t=top[top.FAMILY==fam]; w=w2[w2.FAMILY==fam]; n=len(t)
    for k in range(1,21): ms.append(dict(FAMILY=fam,MODEL=k,n_top=int((t.MODEL_ID==k).sum()),pct_top=100*(t.MODEL_ID==k).mean(),n_dAIC_le2=int((w.MODEL_ID==k).sum()),pct_species_dAIC_le2=100*(w.MODEL_ID==k).sum()/n,n_species_region=n))
MS=pd.DataFrame(ms); MS.to_csv(T+'T5F_3_model_selection_by_family.csv',index=False)
cov={'psi: latitude':('Lat',0),'psi: longitude':('Long',0),'psi: habitat':('Hab',0),'psi: depth':('Depth',0),'p: diver benthic cover':('D1_HC',1),'p: site benthic cover':('HC',1),'p: diver experience':('D1_exp',1),'p: effort':('Effort',1)}
rows=[]
for fam in F5:
    t=top[top.FAMILY==fam]; d={'FAMILY':fam,'n':len(t),'pct_null_top':100*(t.MODEL_ID==1).mean(),'pct_global_top':100*(t.MODEL_ID==20).mean(),'median_n_models_dAIC_le2':w2[w2.FAMILY==fam].groupby(['REGION','SPECIES']).size().median()}
    for lab,(c,i) in cov.items(): d['pct_top_incl '+lab]=100*t.MODEL_ID.map(lambda k: k in CANON and c in CANON[k][i]).mean()
    rows.append(d)
pd.DataFrame(rows).to_csv(T+'T5F_3b_covariates_in_top_model.csv',index=False)
# ---- figures
cols={'Acanthuridae':'#1b9e77','Scaridae':'#d95f02','Carangidae':'#7570b3','Lutjanidae':'#e7298a','Holocentridae':'#66a61e'}
fig,axs=plt.subplots(1,5,figsize=(15,3.4),sharey=True)
for ax,fam in zip(axs,F5):
    m=MS[MS.FAMILY==fam]; ax.bar(m.MODEL,m.pct_species_dAIC_le2,color=cols[fam]); ax.set_title('Scarinae' if fam=='Scaridae' else fam,fontsize=10,style='italic'); ax.set_xticks(range(1,21)); ax.tick_params(axis='x',labelsize=6); ax.set_xlabel('Candidate model')
axs[0].set_ylabel('% of species × region\nwith model ΔAIC ≤ 2')
plt.tight_layout(); plt.savefig(FG+'Fig2_model_selection_1x5_Scarinae_2026-12-23.png',dpi=300); plt.close()
