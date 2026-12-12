// Moteur en chaînage arrière, profondeur d'abord : retranscription fidèle de TP3_tri_START.cl
// (chercher-valeur, verifier_ou, verifier_et, appartient, declencher-regle).
// Le moteur est relancé depuis le début à chaque réponse ; il s'arrête quand il a besoin
// d'une réponse qu'il n'a pas encore (exception Besoin), comme le (read) de ask-question.

function creerMoteur(BASE) {
  const RULES = BASE.rules;
  const QUESTIONS = {};
  BASE.questions.forEach(q => { QUESTIONS[q.attr] = q; });

  class Besoin {
    constructor(attribut, regle) { this.attribut = attribut; this.regle = regle; }
  }

  function lancer(reponses) {
    const bf = new Map();            // *baseDefaits*
    const declenchees = [];          // *REGLES_DECLENCHEES*
    const enCours = [];              // *REGLES_EN_COURS*
    const posees = [];               // *QUESTIONS_POSEES*
    const trace = [];

    const fait = a => bf.has(a);
    const valeur = a => bf.get(a);

    function appartient(cond) {
      const [op, attr, val2] = cond;
      const val1 = valeur(attr);
      if (val1 === undefined || val1 === null) return false;
      if (['<', '>', '<=', '>='].includes(op) && typeof val1 !== 'number') return false;
      switch (op) {
        case 'equal': return val1 === val2;
        case '<': return val1 < val2;
        case '>': return val1 > val2;
        case '<=': return val1 <= val2;
        case '>=': return val1 >= val2;
        case 'member': return Array.isArray(val2) && val2.includes(val1);
        default: throw new Error('Opérateur inconnu : ' + op);
      }
    }

    function declencher(regle, i) {
      bf.set(regle.ccl[0], regle.ccl[1]);
      declenchees.push(regle.name);
      trace.push({ t: 'regle', i, regle: regle.name, attr: regle.ccl[0], val: regle.ccl[1] });
    }

    function askQuestion(attr, i) {
      posees.push(attr);
      if (!Object.prototype.hasOwnProperty.call(reponses, attr)) {
        throw new Besoin(attr, enCours.length ? enCours[enCours.length - 1] : null);
      }
      bf.set(attr, reponses[attr]);
      trace.push({ t: 'question', i, attr, val: reponses[attr] });
    }

    function chercherValeur(attr, i) {
      // reverse de regles_candidates = ordre d'écriture
      const regles = RULES.filter(r => r.ccl[0] === attr);
      if (regles.length) {
        for (const r of regles) {
          if (fait(attr)) break;
          trace.push({ t: 'ou', i, attr, regle: r.name });
          if (verifierEt(r, i)) declencher(r, i);
        }
      } else if (QUESTIONS[attr]) {
        askQuestion(attr, i);
      }
      if (!fait(attr)) {
        bf.set(attr, 'indetermine');
        trace.push({ t: 'indet', i, attr });
      }
    }

    function verifierOu(cond, i) {
      if (!fait(cond[1])) chercherValeur(cond[1], i + 3);
      return appartient(cond);
    }

    function verifierEt(regle, i) {
      let ok = true;
      const conds = regle.conds.slice();
      enCours.push(regle);
      while (conds.length && ok) {
        const c = conds.shift();
        trace.push({ t: 'et', i, regle: regle.name, cond: c });
        ok = verifierOu(c, i);
      }
      enCours.pop();
      return ok;
    }

    try {
      chercherValeur('couleur', 0);
      return { fini: true, couleur: valeur('couleur'), declenchees, posees, trace, bf };
    } catch (e) {
      if (e instanceof Besoin) {
        return { fini: false, attribut: e.attribut, regle: e.regle, declenchees, posees, trace, bf };
      }
      throw e;
    }
  }

  return { lancer, RULES, QUESTIONS };
}

if (typeof module !== 'undefined') module.exports = { creerMoteur };
