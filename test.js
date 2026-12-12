const BASE=require('../src/base.json'); const {creerMoteur}=require('../src/moteur.js');
const m=creerMoteur(BASE); let ok=0,total=0;
const attenduRegles={1:'R26',2:'R1 R5 R27',3:'R1 R6 R28',4:'R1 R7 R28',5:'R1 R8 R16 R29',6:'R1 R8 R17 R22 R30',7:'R1 R8 R17 R23 R31',8:'R1 R8 R19 R23 R31',9:'R1 R8 R17 R23 R31',10:'R2 R11 R28',11:'R2 R14 R28',12:'R2 R15 R21 R24 R30',13:'R2 R15 R21 R25 R31',14:'R3 R7 R28',15:'R4 R15 R21 R25 R31',16:'R1 R8'};
for(const j of BASE.jeux){
  // comme *REPONSES_TEST* : réponse absente => indetermine
  const rep={...j.reponses}; let r;
  while(!(r=m.lancer(rep)).fini){ rep[r.attribut]='indetermine'; }
  const n=r.posees.length; total+=n;
  const good = r.couleur===j.attendu && r.declenchees.join(' ')===attenduRegles[j.num];
  if(good) ok++;
  console.log(j.num, r.couleur, n, r.declenchees.join(' '), good?'':'  <-- ECART');
}
console.log('corrects',ok,'/16  questions',total);
