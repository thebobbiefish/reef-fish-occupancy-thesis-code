"""Compare the 2026-11-24 rerun of the author's RPresence scripts with the original outputs.
Inputs (read only): rerun out/<REG>/Species/*/<CODE>/ files; drive/outputs/*MODEL_MERGE*.csv (original AIC tables);
drive/data/*_FINAL_COMPLETE.csv (original site x species psi/p); results_5fam/S1_species_psi_p_by_region.csv.
Outputs: compare/rerun_vs_original_species.csv, compare/rerun_vs_original_region_summary.csv"""
import pandas as pd, numpy as np, glob, os, re, csv, sys
sys.path.insert(0,'/workspace/thesis/results_build'); from load import load
R='/workspace/thesis/rerun_original_2026-11-24'; T='/workspace/thesis'
AIC={'PRIA':'PRIA_MODEL_MERGE.csv','MARI':'MARIANA_MODEL_MERGE.csv','SAMOA':'SAMOA_MODEL_MERGE.csv','NWHI':'NWHI_MODEL_MERGE.csv','MHI':'MHI_MODELS_MERGED.csv'}
FIN={'PRIA':'PRIA_FINAL_COMPLETE.csv','MARI':'MARIANA_FINAL_COMPLETE_2021-04.csv','SAMOA':'SAMOA_FINAL_COMPLETE.csv','NWHI':'NWHI_FINAL_COMPLETE.csv','MHI':'MHI_FINAL_COMPLETE.csv'}
def norm(s): return s.astype(str).str.strip().str.upper().str.replace('_','-',regex=False)
def unit_sites(reg):   # site name of each RPresence unit, in the row order the script passed to createPao
    I=T+'/gof/input/'
    if reg=='PRIA': d=pd.read_csv(I+'PRIA/PRIA_count.csv'); return list(d[d.SPECIES==d.SPECIES.iloc[0]].SITE)
    if reg=='SAMOA': d=pd.read_csv(I+'SAMOA/SAMOA_Species_0_1.csv'); return list(d[d.Species==d.Species.iloc[0]].Site)
    if reg=='MARI': d=pd.read_csv(R+'/inputs/marianas_0_1_with_header.csv'); return list(d[d.SPECIES==d.SPECIES.iloc[0]].SITE)
    if reg=='NWHI': return list(pd.read_csv(R+'/out/NWHI/Species/NWHI_Species/ABAB/ABAB_count.csv').Site)
    if reg=='MHI': return list(pd.read_csv(R+'/out/MHI/Species/MHI_Species/ABAB/ABAB_count.csv').SITE)
def rd_rp(f):  # write.table output: header has one fewer field than rows (row names)
    d=pd.read_csv(f,index_col=0); return d
def topname(m): return re.sub(r'\s+','',str(m).replace(' P ','+').replace('p()','p(1)').replace('psi()','psi(1)'))
S1=pd.read_csv(T+'/results_5fam/S1_species_psi_p_by_region.csv'); S1['SPECIES']=S1.SPECIES.str.upper()
rows=[]
for reg in ['MHI','NWHI','MARI','PRIA','SAMOA']:
    o=pd.read_csv(T+'/drive/outputs/'+AIC[reg]); o['SPECIES']=o.SPECIES.astype(str).str.strip().str.upper()
    fin=load(reg).rename(columns={'psi':'psi_est','p':'p_est'}); fin=fin[fin.SITE.notna()]
    fin['SITE_N']=norm(fin.SITE); fin['SPECIES']=fin.SPECIES.astype(str).str.strip().str.upper()
    us=[x.replace('_','-').upper() for x in unit_sites(reg)]; uidx={s:i for i,s in enumerate(us)}
    for f in sorted(glob.glob(f'{R}/out/{reg}/Species/*/*/*_AICTable.csv')):
        code=os.path.basename(os.path.dirname(f)).upper()
        a=rd_rp(f); a.index=a.index.astype(int); oo=o[o.SPECIES==code].set_index('MODEL_NUMBER')
        r={'REGION':reg,'SPECIES':code,'n_models_rerun':len(a),'n_models_orig':len(oo)}
        if len(oo):
            j=a.join(oo[['AIC','neg2ll']],rsuffix='_o',how='inner'); d=(j.AIC-j.AIC_o).abs()
            r.update(n_models_compared=len(j),n_models_AIC_match_0p01=int((d<0.01).sum()),max_abs_dAIC=round(d.max(),4),
                     top_model_orig=int(oo.AIC.idxmin()),top_model_rerun=int(a.AIC.idxmin()),
                     null_neg2ll_orig=oo.neg2ll.get(1,np.nan),null_neg2ll_rerun=a.neg2ll.get(1,np.nan))
            r['same_top_model']=r['top_model_orig']==r['top_model_rerun']
        pf=f.replace('_AICTable.csv','_psi.csv'); qf=f.replace('_AICTable.csv','_p.csv')
        if os.path.exists(pf) and os.path.exists(qf):
            ps=rd_rp(pf); pp=rd_rp(qf); n=len(us)
            ps=ps.iloc[:n]; p1=pp.iloc[:n]   # survey-1 p rows (p1_unit*) as merged in the original
            fr=fin[fin.SPECIES==code].copy(); fr['u']=fr.SITE_N.map(uidx); fr=fr[fr.u.notna()]; fr['u']=fr.u.astype(int)
            if len(fr):
                fr['psi_rr']=ps.est.values[fr.u]; fr['psise_rr']=ps.se.values[fr.u]; fr['p_rr']=p1.est.values[fr.u]; fr['pse_rr']=p1.se.values[fr.u]
                r.update(n_final_rows=len(fr),site_max_abs_dpsi=round((fr.psi_rr-fr.psi_est).abs().max(),6),site_max_abs_dp=round((fr.p_rr-fr.p_est).abs().max(),6),
                         psi_rerun=fr.psi_rr.mean(),p_rerun=fr.p_rr.mean(),psi_se_rerun=fr.psise_rr.mean(),p_se_rerun=fr.pse_rr.mean(),
                         psi_final=fr.psi_est.mean(),p_final=fr.p_est.mean(),psi_se_final=fr.psi_se.mean(),
                         share_final_rows_se0=round((fr.psi_se==0).mean(),3))
        s=S1[(S1.REGION==reg)&(S1.SPECIES==code)]
        if len(s): s=s.iloc[0]; r.update(FAMILY=s.FAMILY,TAXON=s.TAXON,focal=s.focal,psi_S1=s.psi,psi_se_S1=s.psi_se,p_S1=s.p,p_se_S1=s.p_se,S1_flag=s['flag'])
        rows.append(r)
D=pd.DataFrame(rows)
FS=pd.read_csv(R+'/inputs/five_family_species_list.csv'); FS['five_family']=True
D=D.merge(FS[['REGION','SPECIES','five_family']],on=['REGION','SPECIES'],how='left'); D['five_family']=D.five_family.fillna(False).astype(bool)
D=D[D.five_family].copy()   # restricted to the five manuscript families (2026-11-24 decision)
for c in ['psi','p']:
    if c+'_rerun' in D and c+'_S1' in D: D['d_'+c+'_vs_S1']=D[c+'_rerun']-D[c+'_S1']
D.to_csv(R+'/compare/rerun_vs_original_species.csv',index=False,lineterminator='\r\n')
def summ(x):
    m=x[x.n_models_orig>0]
    return pd.Series({'species_rerun':len(x),'species_in_original_AIC':len(m),
        'species_all_models_AIC_match':int((m.n_models_AIC_match_0p01==m.n_models_compared).sum()),
        'species_same_top_model':int(m.same_top_model.sum()),'model_fits_compared':int(m.n_models_compared.sum()),
        'model_fits_AIC_match_0p01':int(m.n_models_AIC_match_0p01.sum()),
        'species_null_model_match':int(((m.null_neg2ll_orig-m.null_neg2ll_rerun).abs()<0.01).sum()),
        'species_site_psi_match_0p001':int((x.site_max_abs_dpsi<0.001).sum()),'species_with_site_rows':int(x.n_final_rows.notna().sum()),
        'median_abs_dpsi_vs_S1':x.d_psi_vs_S1.abs().median() if 'd_psi_vs_S1' in x else np.nan})
G=D.groupby('REGION').apply(summ).reset_index(); G.to_csv(R+'/compare/rerun_vs_original_region_summary.csv',index=False,lineterminator='\r\n')
print(G.to_string())
