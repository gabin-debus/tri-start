import json
t=open('src/template.html',encoding='utf-8').read()
base=json.load(open('src/base.json',encoding='utf-8'))
m=open('src/moteur.js',encoding='utf-8').read()
t=t.replace('/*__BASE__*/','// Base de connaissances extraite automatiquement de TP3_tri_START.cl (add-regle, add-question)\nconst BASE = '+json.dumps({'rules':base['rules'],'questions':base['questions']},ensure_ascii=False)+';')
t=t.replace('/*__MOTEUR__*/',m)
head='<!DOCTYPE html>\n<html lang="fr">\n<head>\n<meta charset="utf-8">\n<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">\n'
i=t.index('<div class="scene">')
open('index.html','w',encoding='utf-8').write(head+t[:i]+'</head>\n<body>\n'+t[i:]+'\n</body>\n</html>\n')
print('ok')
