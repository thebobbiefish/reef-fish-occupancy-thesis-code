"""compare2: five-family rerun vs original outputs, joined by MODEL NAME (not model number).
Writes (new files): rerun_vs_original_species_v2.csv, rerun_vs_original_region_summary_v2.csv, rerun_site_rows_five_families.csv,
top_model_frequency_original_vs_rerun.csv, family_habitat_psi_vs_thesis.csv, detail_flags_v2.csv"""
import pandas as pd, numpy as np, glob, os, re, sys
sys.path.insert(0,'/workspace/thesis/results_build'); from load import load
R='/workspace/thesis/rerun_original_2026-11-24'; T='/workspace/thesis'
AIC={'PRIA':'PRIA_MODEL_MERGE.csv','MARI':'MARIANA_MODEL_MERGE.csv','SAMOA':'SAMOA_MODEL_MERGE.csv','NWHI':'NWHI_MODEL_MERGE.csv','MHI':'MHI_MODELS_MERGED.csv'}
FS=pd.read_csv(R+'/inputs/five_family_species_list.csv')
def nm(m): return re.sub(r'\s+','',str(m).replace(' P ','+').replace('p()','p(1)').replace('psi()','psi(1)'))
def norm(s): return s.astype(str).str.strip().str.upper().str.replace('_','-',regex=False)
def units(reg):
    I=T+'/gof/input/'
    if reg=='PRIA': d=pd.read_csv(I+'PRIA/PRIA_count.csv'); return list(d[d.SPECIES==d.SPECIES.iloc[0]].SITE)
    if reg=='SAMOA': d=pd.read_csv(I+'SAMOA/SAMOA_Species_0_1.csv'); return list(d[d.Species==d.Species.iloc[0]].Site)
    if reg=='MARI': d=pd.read_csv(R+'/inputs/marianas_0_1_with_header.csv'); return list(d[d.SPECIES==d.SPECIES.iloc[0]].SITE)
    if reg=='NWHI': return list(pd.read_csv(R+'/out/NWHI/Species/NWHI_Species/ABAB/ABAB_count.csv').Site)
    if reg=='MHI': return list(pd.read_csv(R+'/out/MHI/Species/MHI_Species/ABAB/ABAB_count.csv').SITE)
rows=[]; site_rows=[]; tm=[]
for reg in ['MHI','NWHI','MARI','PRIA','SAMOA']:
    o=pd.read_csv(T+'/drive/outputs/'+AIC[reg]); o['SPECIES']=o.SPECIES.astype(str).str.strip().str.upper(); o['key']=o.Model.map(nm)
    fin=load(reg).rename(columns={'psi':'psi_est','p':'p_est'}); fin['SITE_N']=norm(fin.SITE)
    us=[x.replace('_','-').upper() for x in units(reg)]; uidx={s:i for i,s in enumerate(us)}
    for _,t in FS[FS.REGION==reg].iterrows():
        code=t.SPECIES; fl=glob.glob(f'{R}/out/{reg}/Species/*/{code}/*_AICTable.csv')
        r={'REGION':reg,'FAMILY':t.FAMILY,'SPECIES':code,'TAXON':t.TAXON}
        if not fl: r['status']='NOT RERUN'; rows.append(r); continue
        a=pd.read_csv(fl[0],index_col=0); a['key']=a.Model.map(nm); oo=o[o.SPECIES==code]
        j=a.merge(oo[['key','AIC','neg2ll','warn.VC']],on='key',suffixes=('','_o'))
        d=(j.AIC-j.AIC_o).abs()
        r.update(status='rerun',n_models_orig=len(oo),n_models_rerun=len(a),n_models_matched_by_name=len(j),n_AIC_match_0p01=int((d<0.01).sum()),
                 n_AIC_match_0p5=int((d<0.5).sum()),max_abs_dAIC=round(d.max(),4),
                 top_orig=oo.loc[oo.AIC.idxmin(),'key'] if len(oo) else None,top_rerun=a.loc[a.AIC.idxmin(),'key'])
        r['same_top_model']=r['top_orig']==r['top_rerun']
        nul=j[j.key=='psi(1)p(1)']
        if len(nul): r.update(null_AIC_orig=nul.AIC_o.iloc[0],null_AIC_rerun=nul.AIC.iloc[0])
        # delta-AIC<=2 sets
        so=set(oo[oo.AIC-oo.AIC.min()<=2].key); sr=set(a[a.AIC-a.AIC.min()<=2].key); r['dAIC2_set_same']=so==sr
        for k in so: tm.append((reg,'original',k))
        for k in sr: tm.append((reg,'rerun',k))
        pf=fl[0].replace('_AICTable.csv','_psi.csv'); qf=fl[0].replace('_AICTable.csv','_p.csv')
        if os.path.exists(pf) and os.path.exists(qf):
            ps=pd.read_csv(pf,index_col=0).iloc[:len(us)]; pp=pd.read_csv(qf,index_col=0).iloc[:len(us)]
            fr=fin[fin.SPECIES==code].copy(); fr['u']=fr.SITE_N.map(uidx); fr=fr[fr.u.notna()].copy(); fr['u']=fr.u.astype(int)
            if len(fr):
                fr['psi_rr']=ps.est.values[fr.u]; fr['p_rr']=pp.est.values[fr.u]
                r.update(n_site_rows=len(fr),site_max_abs_dpsi=round((fr.psi_rr-fr.psi_est).abs().max(),6),site_max_abs_dp=round((fr.p_rr-fr.p_est).abs().max(),6),
                         share_site_psi_within_0p001=round(((fr.psi_rr-fr.psi_est).abs()<0.001).mean(),4),
                         psi_mean_rerun=fr.psi_rr.mean(),psi_mean_original=fr.psi_est.mean(),p_mean_rerun=fr.p_rr.mean(),p_mean_original=fr.p_est.mean())
                fr['REGION']=reg; fr['FAMILY']=t.FAMILY; site_rows.append(fr[['REGION','FAMILY','SPECIES','SITE','HAB','psi_est','psi_rr','p_est','p_rr']])
        rows.append(r)
D=pd.DataFrame(rows)
D['all_AIC_match_0p01']=D.n_AIC_match_0p01==D.n_models_matched_by_name
D['verdict']=np.where(D.status!='rerun','not rerun',np.where(D.same_top_model&(D.max_abs_dAIC<0.01),'identical',np.where(D.same_top_model&(D.max_abs_dAIC<2.5),'minor (same top model, dAIC<2.5)',np.where(D.same_top_model,'same top model, some AIC differ >=2.5','different top model'))))
D.to_csv('rerun_vs_original_species_v2.csv',index=False,lineterminator='\r\n')
S=pd.concat(site_rows); S.to_csv('rerun_site_rows_five_families.csv',index=False,lineterminator='\r\n')
g=D.groupby('REGION').agg(species_in_five_families=('SPECIES','size'),rerun=('status',lambda x:(x=='rerun').sum()),
  identical=('verdict',lambda x:(x=='identical').sum()),minor=('verdict',lambda x:x.str.startswith('minor').sum()),
  same_top_model=('same_top_model',lambda x:(x==True).sum()),different_top_model=('verdict',lambda x:(x=='different top model').sum()),
  models_compared=('n_models_matched_by_name','sum'),models_AIC_match_0p01=('n_AIC_match_0p01','sum'),models_AIC_match_0p5=('n_AIC_match_0p5','sum')).reset_index()
g.loc[len(g)]=['ALL']+[g[c].sum() for c in g.columns[1:]]
g.to_csv('rerun_vs_original_region_summary_v2.csv',index=False,lineterminator='\r\n'); print(g.to_string()); print(D.verdict.value_counts())
print(D[D.verdict.isin(['different top model','same top model, some AIC differ >=2.5'])][['REGION','SPECIES','verdict','top_orig','top_rerun','max_abs_dAIC','n_AIC_match_0p01','null_AIC_orig','null_AIC_rerun']].to_string())
T2=pd.DataFrame(tm,columns=['REGION','source','model']); F=T2.groupby(['model','source']).size().unstack(fill_value=0).reset_index()
F['model_n']=F.model; F.to_csv('top_model_frequency_original_vs_rerun.csv',index=False,lineterminator='\r\n')
# site-level
print('site rows',len(S),'psi within .001: %.4f'%((S.psi_rr-S.psi_est).abs()<0.001).mean(),'within .01: %.4f'%((S.psi_rr-S.psi_est).abs()<0.01).mean(),'p within .001: %.4f'%((S.p_rr-S.p_est).abs()<0.001).mean())
# family x habitat vs thesis
def stat(df,col,fam,habs):
    x=df[(df.FAMILY==fam)&(df.HAB.isin(habs))]; m=x.groupby('SPECIES')[col].mean(); return len(x),len(m),m.mean(),m.std()/np.sqrt(len(m)) if len(m)>1 else np.nan
out=[]
for fam,lab,habs,th in [('Acanthuridae','aggregate patch reef (APR/APS)',['APR','APS'],'0.81 ± 0.06'),('Acanthuridae','pavement (PAV)',['PAV'],'0.60 ± 0.05'),
    ('Carangidae','all habitats',None,'0.50 ± 0.05'),('Carangidae','scattered coral/rock (SCR)',['SCR'],'0.27 ± 0.06 (thesis: "sand with soft coral and rocks")'),
    ('Scaridae','spur and groove (SAG)',['SAG'],'0.65 ± 0.07'),('Scaridae','aggregate patch reef (APR/APS)',['APR','APS'],'0.85 ± 0.10'),
    ('Lutjanidae','aggregate patch reef (APR/APS), thesis value pools Lethrinidae+Lutjanidae',['APR','APS'],'0.69 ± 0.12'),('Lutjanidae','pavement (PAV), thesis pools Lethrinidae+Lutjanidae',['PAV'],'0.36 ± 0.05')]:
    h=habs if habs else list(S.HAB.dropna().unique())
    for src,col in [('original FINAL files','psi_est'),('rerun','psi_rr')]:
        n,ns,m,se=stat(S,col,fam,h); out.append(dict(family=fam,habitat=lab,source=src,site_species_rows=n,species=ns,mean_of_species_means=round(m,3),se_across_species=round(se,3) if se==se else None,thesis_value=th))
H=pd.DataFrame(out); H.to_csv('family_habitat_psi_vs_thesis.csv',index=False,lineterminator='\r\n'); print(H.to_string())
# NALI
n=S[S.SPECIES=='NALI'].groupby('REGION').agg(sites=('SITE','size'),psi_original=('psi_est','mean'),psi_rerun=('psi_rr','mean')); print(n)
