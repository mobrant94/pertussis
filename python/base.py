import pyreadr, pandas as pd, numpy as np, pyfixest as pf, warnings
warnings.filterwarnings("ignore")
P="dados/processados/"
painel=pyreadr.read_r(P+"painel_mensal.rds")[None]
painel["data"]=pd.to_datetime(painel["data"])
cob=pd.read_pickle("dados/python/cobertura_mun.pkl")
JAN={"principal":("2024-07-01","2025-12-01"),"bienio":("2024-01-01","2025-12-01"),"ano_2024":("2024-01-01","2024-12-01"),"ano_2025":("2025-01-01","2025-12-01"),"jul_dez_2024":("2024-07-01","2024-12-01")}
def recorte(j):
    ini,fim=map(pd.Timestamp,JAN[j])
    d=painel.copy(); d["alvo"]=((d.data>=ini)&(d.data<=fim)).astype(int)
    d=d[d.ano.between(2016,2019)|(d.alvo==1)].copy(); d.loc[d.alvo==1,"ano"]=9999
    return d
def painel_ano(j, grp_fun=None, casos_col="casos"):
    d=recorte(j)
    d["grupo"]=np.where(d.faixa=="lt_6m","lt_6m","6m_4a") if grp_fun is None else grp_fun(d)
    g=d.groupby(["code_muni","regiao","uf","grupo","ano"],as_index=False).agg(casos=(casos_col,"sum"),pop=("pop","sum"),notif=("notif","sum"))
    g["pa"]=g["pop"]/12; g=g[g.pa>0]; g["alvo"]=(g.ano==9999).astype(int)
    return g.merge(cob,on="code_muni",how="left")
EXP={"naovac":("6m_4a","nao_vac",1),"delta":("6m_4a","delta_dtp",-1),"dtpa":("lt_6m","dtpa_2324",-1)}
def fit(d, fe="code_muni + regiao^ano", extra="", cluster="code_muni", y="casos"):
    d=d.copy(); d["lpa"]=np.log(d.pa); d["ano"]=d.ano.astype(int).astype(str)
    f=f"{y} ~ contalvo{extra} | {fe}"
    m=pf.fepois(f, data=d, offset="lpa", vcov={"CRV1":cluster})
    return m
def prep(j, e, **kw):
    g,col,s=EXP[e]; d=painel_ano(j,**kw); d=d[d.grupo==g].copy()
    d["cont"]=s*d[col]/10; d=d[d.cont.notna()]; d["contalvo"]=d.cont*d.alvo
    return d
def rr(m, term="contalvo"):
    b=m.coef()[term]; se=m.se()[term]; return round(np.exp(b),3), round(np.exp(b-1.96*se),3), round(np.exp(b+1.96*se),3)
