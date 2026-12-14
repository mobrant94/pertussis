exec(open("python/base.py").read())
import statsmodels.api as sm, statsmodels.formula.api as smf
def nb_rr(d, y="casos"):
    s=d.groupby(["data","mes","alvo"],as_index=False).agg(y=(y,"sum"),pop=("pop","sum"))
    s["mes"]=s.mes.astype(int).astype(str)
    m=smf.negativebinomial("y ~ alvo + C(mes)", data=s, offset=np.log(s["pop"])).fit(disp=0, maxiter=500)
    b=m.params["alvo"]; se=m.bse["alvo"]; return round(np.exp(b),2),round(np.exp(b-1.96*se),2),round(np.exp(b+1.96*se),2)
def janela(ref_anos, alvo_ini, alvo_fim):
    d=painel.copy(); d["alvo"]=((d.data>=alvo_ini)&(d.data<=alvo_fim)).astype(int)
    return d[d.ano.isin(ref_anos)|(d.alvo==1)]
def inc(d):  # casos por 100.000 pessoas-ano
    return round(1e5*d.casos.sum()/(d["pop"].sum()/12),1)
out=[]
comps={"principal_vs_1619":(range(2016,2020),"2024-07-01","2025-12-01"),
 "bienio_vs_1619":(range(2016,2020),"2024-01-01","2025-12-01"),
 "2014_vs_1619":(range(2016,2020),"2014-01-01","2014-12-01"),
 "2012_2014_vs_1619":(range(2016,2020),"2012-01-01","2014-12-01"),
 "principal_vs_2014":([2014],"2024-07-01","2025-12-01"),
 "bienio_vs_2014":([2014],"2024-01-01","2025-12-01")}
for nome,(ref,a,b) in comps.items():
    d=janela(ref,pd.Timestamp(a),pd.Timestamp(b))
    for est,sub in [("total",d)]+[(f,d[d.faixa==f]) for f in ["lt_6m","6_11m","1_4a"]]+[(r,d[d.regiao==r]) for r in sorted(d.regiao.unique())]:
        r=nb_rr(sub); out.append(dict(comp=nome,estrato=est,rr=r[0],lo=r[1],hi=r[2],inc_alvo=inc(sub[sub.alvo==1]),inc_ref=inc(sub[sub.alvo==0])))
o=pd.DataFrame(out); o.to_csv("saidas/python/m1_ciclo.csv",index=False); print(o.to_string())
# incidencias anuais
ia=painel.groupby(["ano","faixa"]).apply(lambda x:1e5*x.casos.sum()/(x["pop"].sum()/12)).unstack().round(1)
ia["total"]=painel.groupby("ano").apply(lambda x:1e5*x.casos.sum()/(x["pop"].sum()/12)).round(1); print(ia)
ia.to_csv("saidas/python/m1_incidencia_anual.csv")
