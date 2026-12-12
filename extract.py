import re, json, sys
src = open(sys.argv[1], encoding='utf-8').read()
# strip comments (not inside strings)
out=[]; i=0; instr=False
while i < len(src):
    c=src[i]
    if instr:
        out.append(c)
        if c=='\\': out.append(src[i+1]); i+=2; continue
        if c=='"': instr=False
        i+=1; continue
    if c=='"': instr=True; out.append(c); i+=1; continue
    if c==';':
        while i < len(src) and src[i]!='\n': i+=1
        continue
    out.append(c); i+=1
src=''.join(out)

def tokenize(s):
    toks=re.findall(r'"(?:[^"\\]|\\.)*"|\(|\)|\'|[^\s()\']+', s)
    return toks
def parse(toks, pos=0):
    res=[]
    while pos < len(toks):
        t=toks[pos]
        if t=='(':
            sub,pos=parse(toks,pos+1); res.append(sub)
        elif t==')':
            return res,pos+1
        elif t=="'":
            pos+=1; continue   # drop quote
        else:
            if t.startswith('"'): res.append({'str':t[1:-1]})
            else:
                try: res.append(int(t))
                except ValueError:
                    try: res.append(float(t))
                    except ValueError: res.append(t.lower())
            pos+=1
    return res,pos
forms,_=parse(tokenize(src))
rules=[];questions=[];jeux=[]
for f in forms:
    if not isinstance(f,list) or not f: continue
    if f[0]=='add-regle':
        rules.append({'name':f[1].upper(),'conds':f[2],'ccl':f[3]})
    elif f[0]=='add-question':
        questions.append({'attr':f[1],'enonce':f[2]['str'],'reponses':f[3],'explication':f[4]['str']})
    elif f[0]=='setq' and f[1]=='*jeux_essai*' and isinstance(f[2],list):
        for v in f[2]:
            jeux.append({'num':v[0],'desc':v[1]['str'],'attendu':v[2],'reponses':{a:b for a,b in v[3]}})
json.dump({'rules':rules,'questions':questions,'jeux':jeux},open('src/base.json','w'),ensure_ascii=False,indent=1)
print(len(rules),'regles',len(questions),'questions',len(jeux),'jeux')
