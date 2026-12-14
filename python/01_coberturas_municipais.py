import pandas as pd, numpy as np, pyreadr
X="dados_brutos/pni_completo.xlsx"
def aba(a):
    x=pd.read_excel(X,sheet_name=a).rename(columns={"Municipio":"code_muni"})
    l=x.melt(id_vars="code_muni",var_name="v",value_name="bruta")
    l["ano"]=l.v.str.extract(r"(\d{4})").astype(int); l["code_muni"]=l.code_muni.astype(int).map("{:06d}".format)
    l["bruta"]=pd.to_numeric(l.bruta,errors="coerce"); l.loc[l.bruta<1,"bruta"]=np.nan
    l["cob"]=l.bruta.clip(upper=100); return l[["code_muni","ano","cob","bruta"]]
dtp=aba("DTP").rename(columns={"cob":"dtp","bruta":"dtp_bruta"})
dtpa=aba("DTPA").rename(columns={"cob":"dtpa","bruta":"dtpa_bruta"})
dtpa.loc[dtpa.ano<2015,["dtpa","dtpa_bruta"]]=np.nan
old=pyreadr.read_r("dados/processados/cobertura_mun_ano.rds")[None][["code_muni","ano","nv"]]
ca=dtp.merge(dtpa,on=["code_muni","ano"],how="outer").merge(old,on=["code_muni","ano"],how="left")
def m(s): return s.mean() if s.notna().any() else np.nan
g=ca.groupby("code_muni")
c=pd.DataFrame({"dtp_pre":g.apply(lambda d:m(d.dtp[d.ano.between(2010,2014)])),
 "dtp_pan":g.apply(lambda d:m(d.dtp[d.ano.between(2019,2023)])),
 "dtpa_2324":g.apply(lambda d:m(d.dtpa[d.ano.between(2023,2024)])),
 "nv_1923":g.apply(lambda d:d.nv[d.ano.between(2019,2023)].sum())}).reset_index()
nv=ca[ca.ano.between(2019,2023)&ca.dtp.notna()&ca.nv.notna()&(ca.nv>0)].copy()
nv["u"]=nv.nv*(1-nv.dtp/100)
k=nv.groupby("code_muni").agg(n=("ano","size"),u=("u","sum"),nv=("nv","sum")).reset_index()
k["nao_vac"]=np.where(k.n>=3,100*k.u/k.nv,np.nan)
c=c.merge(k[["code_muni","nao_vac"]],on="code_muni",how="left"); c["delta_dtp"]=c.dtp_pan-c.dtp_pre
c.to_pickle("dados/python/cobertura_mun.pkl"); ca.to_pickle("dados/python/cobertura_mun_ano.pkl"); print(c.describe().T)
