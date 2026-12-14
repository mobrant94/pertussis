exec(open("python/base.py").read())
s=pyreadr.read_r(P+"sinan_lt5.rds")[None]
s=s[(s.CLASSI_FIN=="1")].copy(); s["data"]=pd.to_datetime(s.dt_sin).dt.to_period("M").dt.to_timestamp()
s["sub"]=np.select([s.idade_m<3,s.idade_m<6,s.idade_m<12],["lt3","3_5","6_11"],"1_4")
cs=s.groupby(["code_muni","data","sub"]).size().unstack(fill_value=0).reset_index()
painel=painel.merge(cs,on=["code_muni","data"],how="left")
for c in ["lt3","3_5","6_11","1_4"]: painel[c]=painel[c].fillna(0)
# a contagem por subfaixa só vale na faixa correspondente
painel.loc[painel.faixa!="lt_6m",["lt3","3_5"]]=0
painel.loc[painel.faixa!="6_11m","6_11"]=0; painel.loc[painel.faixa!="1_4a","1_4"]=0
painel["descart"]=(painel.notif-painel.casos).clip(lower=0)
print("check lt6:", painel.loc[painel.faixa=="lt_6m","casos"].sum(), painel[["lt3","3_5"]].sum().sum())
CAP={"110020","120040","130260","140010","150140","160030","172100","211130","221100","230440","240810","250750","261160","270430","280030","292740","310620","320530","330455","355030","410690","420540","431490","500270","510340","520870","530010"}
q=cob[["code_muni","nv_1923"]].copy(); q["porte"]=pd.qcut(np.log1p(q.nv_1923),4,labels=["q1","q2","q3","q4"]).astype(str)
q["capital"]=q.code_muni.isin(CAP).astype(int); print("capitais achadas:",q.capital.sum())
def prepx(j,e,y="casos",grupo=None):
    g,col,sg=EXP[e]; d=painel_ano(j, casos_col=y) if grupo is None else painel_ano(j, grp_fun=grupo, casos_col=y)
    d=d[d.grupo==(g if grupo is None else d.grupo.iloc[0])].copy() if grupo is None else d.copy()
    d=d.merge(q[["code_muni","porte","capital"]],on="code_muni",how="left")
    d["cont"]=sg*d[col]/10; d=d[d.cont.notna()]; d["contalvo"]=d.cont*d.alvo
    for k in ["q2","q3","q4"]: d[f"p_{k}"]=(d.porte==k).astype(int)*d.alvo
    d["capalvo"]=d.capital*d.alvo
    return d
ADJ=" + p_q2 + p_q3 + p_q4 + capalvo"
res=[]
def add(lab,j,e,m,d):
    r=rr(m); n=d.loc[d.casos>0,"code_muni"].nunique() if "casos" in d else np.nan
    res.append(dict(analise=lab,janela=j,exposicao=e,rr=r[0],lo=r[1],hi=r[2],n_obs=m._N))
for j in ["principal","jul_dez_2024","ano_2025"]:
    for e in EXP:
        d=prepx(j,e)
        add("principal (região×período)",j,e,fit(d),d)
        add("UF×período",j,e,fit(d,fe="code_muni + uf^ano"),d)
        add("porte+capital×período",j,e,fit(d,extra=ADJ),d)
        add("UF×período+porte+capital",j,e,fit(d,fe="code_muni + uf^ano",extra=ADJ),d)
        add("erros por UF",j,e,fit(d,cluster="uf"),d)
# controles negativos (janela principal)
d=prepx("principal","naovac",y="descart"); d2=d.rename(columns={"casos":"y"}); 
m=fit(d); add("controle negativo: descartadas ~ não vacinados","principal","naovac",m,d)
# dTpa sobre 1–4 anos
def g14(dd): return np.where(dd.faixa=="1_4a","x","y")
d=painel_ano("principal",grp_fun=g14); d=d[d.grupo=="x"].copy(); d["cont"]=-d["dtpa_2324"]/10; d=d[d.cont.notna()]; d["contalvo"]=d.cont*d.alvo
add("controle negativo: dTpa ~ 1–4 anos","principal","dtpa",fit(d),d)
# gradiente etário da dTpa
for y,fx in [("lt3","lt_6m"),("3_5","lt_6m"),("6_11","6_11m")]:
    def gg(dd,fx=fx): return np.where(dd.faixa==fx,"x","y")
    d=painel_ano("principal",grp_fun=gg,casos_col=y); d=d[d.grupo=="x"].copy(); d["cont"]=-d["dtpa_2324"]/10; d=d[d.cont.notna()]; d["contalvo"]=d.cont*d.alvo
    add(f"gradiente dTpa: {y}","principal","dtpa",fit(d),d)
    add(f"gradiente dTpa: {y} UF+porte","principal","dtpa",fit(d.merge(q[["code_muni","porte","capital"]],on="code_muni").assign(**{f"p_{k}":lambda x,k=k:(x.porte==k).astype(int)*x.alvo for k in ["q2","q3","q4"]},capalvo=lambda x:x.capital*x.alvo),fe="code_muni + uf^ano",extra=ADJ),d)
o=pd.DataFrame(res); o.to_csv("saidas/python/m3_m4_modelos.csv",index=False); print(o.to_string())
# N municípios que contribuem e fração dos nascidos vivos (janela principal)
for e in EXP:
    d=prepx("principal",e); tot=d.groupby("code_muni").casos.sum(); muni=tot[tot>0].index
    print(e, "municípios com caso:", len(muni), "de", d.code_muni.nunique(), "| fração NV 2019–2023:", round(100*cob.loc[cob.code_muni.isin(muni),"nv_1923"].sum()/cob.nv_1923.sum(),1))
