import pandas as pd, numpy as np, statsmodels.formula.api as smf, statsmodels.api as sm, warnings; warnings.filterwarnings("ignore")
d=pd.read_parquet("saidas/sinan_ind/casos_confirmados_lt5.parquet")
d=d[d.periodo.isin(["2016–2019","jul/2024–dez/2025"])]
t=d.groupby(["periodo","faixa3"],observed=True).agg(casos=("obito","size"),hosp=("cs_hospita",lambda x:(x==1).sum()),hosp_known=("cs_hospita",lambda x:x.notna().sum()),obitos=("obito",lambda x:(x==1).sum())).reset_index()
tt=d.groupby("periodo").agg(casos=("obito","size"),hosp=("cs_hospita",lambda x:(x==1).sum()),hosp_known=("cs_hospita",lambda x:x.notna().sum()),obitos=("obito",lambda x:(x==1).sum())).reset_index(); tt["faixa3"]="Total"
t=pd.concat([t,tt]); t["pct_hosp"]=(100*t.hosp/t.casos).round(1); t["letal"]=(100*t.obitos/t.casos).round(2)
t["casos_ano"]=np.where(t.periodo=="2016–2019",t.casos/4,t.casos/1.5).round(0); t["hosp_ano"]=np.where(t.periodo=="2016–2019",t.hosp/4,t.hosp/1.5).round(0); t["obitos_ano"]=np.where(t.periodo=="2016–2019",t.obitos/4,t.obitos/1.5).round(1)
print(t.to_string()); t.to_csv("saidas/python/m7_gravidade.csv",index=False)
# óbito por estado vacinal em 2–5 meses, ajustado por idade em meses e período
s=d[(d.idade_meses>=2)&(d.idade_meses<6)&d.n_doses.notna()&d.obito.notna()].copy()
s["vac1"]=(s.n_doses>=1).astype(int); s["im"]=s.idade_meses.astype(int)
for f in ["obito ~ vac1 + C(periodo)","obito ~ vac1 + C(im) + C(periodo)","obito ~ vac1 + C(im) + C(periodo) + C(regiao)"]:
    m=smf.glm(f,data=s,family=sm.families.Poisson()).fit(cov_type="HC1"); b=m.params["vac1"]; se=m.bse["vac1"]
    print(f, round(np.exp(b),2), round(np.exp(b-1.96*se),2), round(np.exp(b+1.96*se),2), "n",len(s),"obitos",int(s.obito.sum()))
