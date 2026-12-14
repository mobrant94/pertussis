import pandas as pd, numpy as np
e=pd.read_pickle('dados/python/expo_coorte.pkl'); ca=pd.read_pickle('dados/python/cobertura_mun_ano.pkl')
nv=ca[ca.ano.between(2019,2024)].groupby('code_muni').nv.sum(); nv24=ca[ca.ano==2024].set_index('code_muni').nv
e=e.set_index('code_muni'); e['nv']=nv; e['nv24']=nv24
def ter(x,w):
    k=x.notna()&w.notna()&(w>0); o=x[k].sort_values(); cw=w[k][o.index].cumsum()/w[k].sum()
    c1=o[cw>=1/3].iloc[0]; c2=o[cw>=2/3].iloc[0]
    cat=pd.cut(x,[-np.inf,c1,c2,np.inf],labels=[1,2,3]); return round(c1,1),round(c2,1),cat.value_counts().sort_index().tolist()
print('gap',ter(e.gap_coorte,e.nv)); print('dtpa',ter(e.dtpa_coorte,e.nv24))
d=e.delta_coorte; print('delta cats', (d>=0).sum(), ((d<0)&(d>-10)).sum(), (d<=-10).sum(), d.isna().sum())
print('n gap NA',e.gap_coorte.isna().sum(),'dtpa NA',e.dtpa_coorte.isna().sum())
# implausible counts 2019-2024 (raw <1 were set NA in bruta; recompute from excel)
X="dados_brutos/pni_completo.xlsx"
for aba in ('DTP','DTPA'):
    x=pd.read_excel(X,sheet_name=aba).rename(columns={'Municipio':'code_muni'}).melt(id_vars='code_muni',var_name='v',value_name='b')
    x['ano']=x.v.str.extract(r'(\d{4})').astype(int); x['b']=pd.to_numeric(x.b,errors='coerce')
    yrs=(2019,2024) if aba=='DTP' else (2023,2024)
    s=x[x.ano.between(*yrs)]
    print(aba,yrs,'n',len(s),'>100',(s.b>100).sum(),round((s.b>100).mean()*100,1),'>120',(s.b>120).sum(),round((s.b>120).mean()*100,1),'<1',(s.b<1).sum(),'NA',s.b.isna().sum())
    print(s.assign(g=s.b>100).groupby('ano').g.mean().round(3).to_dict())
# national cohort-weighted coverage (cap 120 like national description), and cap100
for cap in (100,120):
    c=ca.copy(); c['d']=c.dtp_bruta.clip(upper=cap)
    W={2019:0.0154,2020:0.1420,2021:0.2222,2022:0.2222,2023:0.2222,2024:0.1543+0.0216}
    num=sum(w*(c[c.ano==y].d*c[c.ano==y].nv).sum() for y,w in W.items()); den=sum(w*c[c.ano==y].nv[c[c.ano==y].d.notna()].sum() for y,w in W.items())
    pre=c[c.ano.between(2010,2014)]; pre=(pre.d*pre.nv).sum()/pre.nv[pre.d.notna()].sum()
    t=c[c.ano==2024]; tt=(t.dtpa_bruta.clip(upper=cap)*t.nv).sum()/t.nv[t.dtpa_bruta.notna()].sum()
    print('cap',cap,'cohort DTP',round(num/den,1),'pre',round(pre,1),'Tdap2024',round(tt,1))
print('median delta',e.delta_coorte.median())
