import pandas as pd, numpy as np, pyfixest as pf, pyreadr, warnings; warnings.filterwarnings('ignore')
RACAS=["Branca","Preta","Parda","Indígena","Amarela"]
pop=pd.read_pickle('dados/python/pop_raca.pkl')
c=pd.read_parquet('saidas/sinan_ind/casos_confirmados_lt5.parquet')
c=c[c.periodo.isin(['2016–2019','jul/2024–dez/2025'])].copy()
c['ano']=np.where(c.periodo=='jul/2024–dez/2025',9999,pd.to_datetime(c.dt_sin).dt.year)
c['grupo']=np.where(c.idade_meses<6,'lt_6m','6m_4a'); c['uf']=c.code_muni.str[:2]; c['per']=np.where(c.ano==9999,'onda','ref')
print(c.faixa.unique(), len(c))
cs=c.groupby(['code_muni','uf','ano','per','grupo','raca'],as_index=False).size().rename(columns={'size':'casos'})
k=cs[cs.raca!='Ignorada']
s1=k.groupby(['uf','per','grupo','raca']).casos.sum(); s1=(s1/s1.groupby(level=[0,1,2]).transform('sum')).rename('p1').reset_index()
s2=k.groupby(['uf','per','raca']).casos.sum(); s2=(s2/s2.groupby(level=[0,1]).transform('sum')).rename('p2').reset_index()
ig=cs[cs.raca=='Ignorada'].drop(columns='raca').merge(pd.DataFrame({'raca':RACAS}),how='cross')
ig=ig.merge(s1,on=['uf','per','grupo','raca'],how='left').merge(s2,on=['uf','per','raca'],how='left')
ig['tem1']=ig.groupby(['code_muni','ano','grupo']).p1.transform(lambda s: s.notna().any())
ig['casos']=ig.casos*np.where(ig.tem1,ig.p1.fillna(0),ig.p2.fillna(0))
cols=['code_muni','ano','grupo','raca','casos']
CEN={'Principal':pd.concat([k[cols],ig[cols]]),'Excl':k[cols]}
print({a:b.casos.sum() for a,b in CEN.items()})
e=pd.read_pickle('dados/python/expo_coorte.pkl')[['code_muni','gap_coorte','delta_coorte','dtpa_coorte']]
a=pyreadr.read_r('dados/processados/aps_mun.rds')[None][['code_muni','aps']]
reg=pyreadr.read_r('dados/processados/painel_mensal.rds')[None][['code_muni','regiao']].drop_duplicates()
EXPO=[('6m_4a','gap_coorte',1,'DTP coverage gap'),('6m_4a','delta_coorte',-1,'Decline DTP'),('6m_4a','aps',-1,'Lower FHS'),('lt_6m','dtpa_coorte',-1,'Lower Tdap 2024'),('lt_6m','aps',-1,'Lower FHS')]
G={'Branca':['Branca'],'Negra':['Preta','Parda'],'Preta':['Preta'],'Parda':['Parda'],'Indígena':['Indígena']}
def dat(cs,gr):
    p=pop[pop.raca.isin(G[gr])].groupby(['code_muni','ano','grupo'],as_index=False).pa.sum()
    q=cs[cs.raca.isin(G[gr])].groupby(['code_muni','ano','grupo'],as_index=False).casos.sum()
    d=p.merge(q,how='left',on=['code_muni','ano','grupo']); d['casos']=d.casos.fillna(0); d=d[d.pa>0]
    d['alvo']=(d.ano==9999).astype(int); d['raca_g']=gr
    return d.merge(reg,on='code_muni',how='left').merge(e,on='code_muni',how='left').merge(a,on='code_muni',how='left')
out=[]
for cen,cs in CEN.items():
    for gr in G:
        d0=dat(cs,gr)
        for g,v,s,lab in EXPO:
            d=d0[(d0.grupo==g)&d0[v].notna()].copy(); d['contalvo']=s*d[v]/10*d.alvo; d['lpa']=np.log(d.pa); d['ano']=d.ano.astype(str)
            try: m=pf.fepois('casos ~ contalvo | code_muni + regiao^ano',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
            except Exception as ex: print(gr,lab,ex); continue
            b,se=m.coef()['contalvo'],m.se()['contalvo']
            used=d.loc[d.code_muni.isin(m._data.code_muni.unique()) if hasattr(m,'_data') else d.index]
            out.append(dict(cen=cen,grupo=g,expo=lab,raca=gr,rr=np.exp(b),lo=np.exp(b-1.96*se),hi=np.exp(b+1.96*se),p=m.pvalue()['contalvo'],n_muni=m._N if False else d.code_muni.nunique(),n_obs=m._N,casos_onda=d.casos[d.alvo==1].sum()))
    dj=pd.concat([dat(cs,'Branca'),dat(cs,'Negra')]); dj['negra']=(dj.raca_g=='Negra').astype(int)
    for g,v,s,lab in EXPO:
        d=dj[(dj.grupo==g)&dj[v].notna()].copy(); d['contalvo']=s*d[v]/10*d.alvo; d['cn']=d.contalvo*d.negra; d['lpa']=np.log(d.pa)
        d['ano']=d.ano.astype(str); d['mr']=d.code_muni+d.raca_g; d['rar']=d.regiao.astype(str)+d.ano+d.raca_g
        m=pf.fepois('casos ~ contalvo + cn | mr + rar',data=d,offset='lpa',vcov={'CRV1':'code_muni'})
        b,se=m.coef()['cn'],m.se()['cn']
        out.append(dict(cen=cen,grupo=g,expo=lab,raca='Interação N/B',rr=np.exp(b),lo=np.exp(b-1.96*se),hi=np.exp(b+1.96*se),p=m.pvalue()['cn']))
r=pd.DataFrame(out); r.to_csv('saidas/python/modelos_raca_coorte.csv',index=False)
pd.set_option('display.width',250); print(r.round(3).to_string())
