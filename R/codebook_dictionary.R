# =============================================================================
# codebook_dictionary.R
# Dictionary operationalisation of the codebook
# "Newsworthiness of citizens' assemblies" (C3 / ELC / CTC)
#
# One row = one code from your Taguette open-coding pass.
#   category        : category of your typology (as in your table)
#   parent          : higher-level category, so that Valence / Novelty can be
#                     rolled up into "Exogenous" or analysed separately
#   code            : code label EXACTLY as in Taguette (used for validation)
#   pattern         : ICU regex, applied to ASCII-transliterated text
#                     (accents removed, « » -> << >>, ’ -> ')
#   auto            : TRUE  = coded automatically by the dictionary
#                     FALSE = interpretive code, left to manual / assisted coding
#   requires        : code that must ALSO be present in the same paragraph
#                     (co-occurrence rule), or NA
#   case_sensitive  : TRUE only for patterns that rely on capital letters
#
# IMPORTANT. These patterns are a FIRST PROPOSAL, not a validated instrument.
# Precision and recall must be checked against your manual coding
# (validate_coding.R) before any result is reported.
# =============================================================================

suppressPackageStartupMessages(library(tibble))

# -----------------------------------------------------------------------------
# 1. Convention identifiers (used to attribute articles to a convention AND
#    masked before coding, so that "Convention citoyenne pour le CLIMAT" does
#    not trigger "Questions écologiques", nor "citoyenne" trigger "Citoyens")
# -----------------------------------------------------------------------------
convention_patterns <- c(
  C3  = "convention citoyenne pour le climat|convention (citoyenne )?(pour|sur|du) (le )?climat|convention climat|\\bccc\\b",
  ELC = "convention citoyenne sur la fin de vie|convention (citoyenne )?(sur|de) la fin de vie|convention fin de vie|fin de vie ?: la convention",
  CTC = "convention citoyenne sur (les |le )?temps de l'enfant|convention (citoyenne )?(sur|des) (les )?(temps|rythmes) (de l'enfant|des enfants|scolaires)|convention (sur le )?temps de l'enfant"
)

# Launch dates: used to break ties when an article names several conventions
# (a convention cannot be the main topic of an article published before it existed)
convention_launch <- as.Date(c(C3 = "2019-10-04", ELC = "2022-12-09", CTC = "2025-06-25"))

# Other strings masked before coding (institution names containing issue words)
mask_patterns <- c(
  "conseil economique,? social et environnemental",
  "convention(s)? citoyenne(s)?"
)

# -----------------------------------------------------------------------------
# 2. Codebook
# -----------------------------------------------------------------------------
codebook <- tribble(
  ~category, ~parent, ~code, ~pattern, ~auto, ~requires, ~case_sensitive,

  # ---------------- DELIBERATIVENESS (Floridia, 2018) ------------------------
  "Deliberativeness", "Deliberativeness", "Débats internes",
  "debat(s|tu|tent|tre)? (entre|au sein)|echanges? entre (les )?(citoyens|conventionnels|membres|participants)|discussions? (entre|en groupe|en atelier)|ateliers?|groupes? de travail|sous-groupes?", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Diversité des points de vue",
  "points? de vue (divergents|differents|varies|opposes)|diversite des (opinions|points de vue|avis|positions)|avis (partages|divises|divergents)|desaccords?", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Consensus des conventionnés",
  "consensus|consensuel|a l'unanimite|unanimement|large majorite|\\d+ ?% des (votants|voix|suffrages|conventionnels|citoyens|participants)", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Mise en avant d'avis contre",
  "(ont |a )?vote contre|se (sont|est) prononce(e|s|es)? contre|avis minoritaires?|position minoritaire|contributions? minoritaires?", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Mise en avant de la conflictualité",
  "tensions?|houleu(x|se|ses)|vifs? debats?|debats? (vifs|animes|passionnes|tendus)|polemiques?|conflits?|s'opposent|frictions?|clivages?", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Neutralité",
  "neutralite(?! carbone)|(debat|cadre|processus|organisation|animation)s? (n'est pas |pas )?neutres?|impartial(e|ite)?|garants? (de la convention|du processus|de l'exercice|de l'independance)|college des garants|sans (orienter|influencer)|influence(s)? des (experts|organisateurs|intervenants)|independance des (citoyens|participants)", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Place de l'information",
  "auditions?|auditionne(s|es)?|experts?|intervenants?|s'informer|informes?|fiches? (pedagogiques|documentaires)|formation des (citoyens|participants)|socle de connaissances", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Mise en avant du caractère intense du travail de convention",
  "week-?ends? de travail|travail (intense|acharne|considerable|colossal|titanesque)|heures de (debat|travail|discussion)|marathon|epuisant(e)?|sans relache|d'arrache-pied", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Tension organisation / point de vue participant",
  "(reprochent|critiquent|denoncent) (aux |les )?organisateurs|cadre (impose|contraignant|rigide)|sentiment d'etre (guides|manipules|orientes|encadres)|(ont|avoir) ete (guides|orientes)", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Effet de la convention sur les participants",
  "change(ment)? d'avis|change d'opinion|(fait )?evolue(r)? (leur|mon|son|ma|sa) (avis|position|opinion|regard)|prise de conscience|ne (sont|suis) plus (le|la|les) meme|cela m'a (change|transforme|ouvert)", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Procédures / Organisation",
  "ordre du jour|methodologie|comite de gouvernance|animateurs?|facilitateurs?|prestataires?|vote(s)? (final|finaux|electronique)|amendements?|mode de scrutin|regles? du jeu", TRUE, NA, FALSE,
  "Deliberativeness", "Deliberativeness", "Temporalité de la convention",
  "\\d+ (sessions|week-ends|mois|semaines)|(premiere|deuxieme|troisieme|derniere|neuvieme|prochaine) session|prolong(e|ee|ation)|repor(t|te|tee)|calendrier|delais?|duree des travaux", TRUE, NA, FALSE,

  # ---------------- INCLUSIVENESS ---------------------------------------------
  "Inclusiveness", "Inclusiveness", "Procédure de sélection",
  "tir(e|es|ee|ees)s? au sort|tirage au sort|selectionne(s|es)? (au hasard|aleatoirement)|numeros? (de telephone )?(aleatoires?|generes?)|appels? (telephoniques?|aleatoires?)|institut de sondage|harris interactive", TRUE, NA, FALSE,
  "Inclusiveness", "Inclusiveness", "Représentativité / Diversité",
  "diversite (des profils|sociale|des participants)|profils? (varies|divers|differents)|de tous (horizons|ages|milieux|bords)|ages? de \\d+ a \\d+ ans|categories? socio|(agriculteur|ouvrier|etudiant|infirmier|chomeur|artisan|aide-soignant|lyceen|cheffe? d'entreprise)(ne|e)?s?", TRUE, NA, FALSE,
  "Inclusiveness", "Inclusiveness", "Représentativité",
  "representati(f|fs|ve|ves|vite)|echantillon|microcosme|mini-?(public|france)|france en miniature|a l'image de (la|notre) (population|societe|france)|quotas?", TRUE, NA, FALSE,
  "Inclusiveness", "Inclusiveness", "Les conventionnés comme représentants",
  "porte-?paroles?|au nom des (francais|citoyens)|represente(nt)? (les|la) (francais|france|societe)|voix des (francais|citoyens)", TRUE, NA, FALSE,
  "Inclusiveness", "Inclusiveness", "Non-professionnels de la politique",
  "citoyens? ordinaires|monsieur et madame tout-le-monde|simples? citoyens|non-?specialistes|profanes|novices|n'(y )?connaissai(en)?t rien|pas des (experts|specialistes)|citoyens lambda|francais lambda", TRUE, NA, FALSE,
  "Inclusiveness", "Inclusiveness", "Question de la légitimité de la convention",
  "legitim(e|es|ite)|illegitim(e|es|ite)|qui (les )?a elus|(n'ont |pas )?ete elus|non-?elus|au nom de quoi", TRUE, NA, FALSE,

  # ---------------- PUBLIC INFLUENCE (Setälä, 2017) ----------------------------
  "Public influence", "Public influence", "Objectifs",
  "objectifs?|mandat|lettre de mission|feuille de route|40 ?%|missionne(s|es)?", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Récit du \"sans-filtre\"",
  "sans[- ]filtre", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Rappel de l'engagement du gouvernement",
  "(s'est|s'etait|s'etaient) engage(e|s)? a|promesses?|avait promis|a promis|engagement (presidentiel|du president|du chef de l'etat|du gouvernement)|reprendre (toutes |l'ensemble des |les )?propositions", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Attente du gouvernement",
  "(le gouvernement|l'executif|l'elysee|matignon) (attend|souhaite|espere|compte)|attentes? (de l'executif|du gouvernement|de l'elysee|du president)", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Résultats de la convention",
  "propositions?|recommandations?|rapport final|conclusions?|mesures? (proposees|adoptees|votees)|avis final|ont adopte|ont vote", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Denonciation d'un manque de prise en compte",
  "(pas|peu|mal) (ete )?pris(e|es)? en compte|enterr(e|ee|ees|er|ement)|(au fond d'un |dans un )?tiroir|detricot|edulcor|trahi(s|son)?|jokers?|rabot|vide(e|es)? de (sa|leur) substance|lettre morte", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Prise en compte comme condition de reussite",
  "(sera|serait) un (echec|succes) si|tout dependra|(la )?reussite (dependra|tient)|credibilite (du processus|de la convention|de l'exercice)|a condition que", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Espoir de voir les choses changer",
  "espoirs?|esper(e|ent|ons|ait|aient)|changer les choses|faire bouger les (choses|lignes)|faire avancer", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Risque de déception citoyenne",
  "deception|decu(e|s|es)?|desillusion|frustrations?|amertume", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Inquiétude quant aux résultats",
  "inquiet(e|s|es|ude|udes)?.{0,40}(resultats?|suites?|propositions?|sort)|(sort|suites?|avenir) (des|reserve aux) propositions", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Référendum",
  "referendums?|referendaire", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Parlement",
  "parlement(aire|aires)?|assemblee nationale|senat|deputes?|senateurs?|projet de loi|proposition de loi|legislati(f|ve)", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Idée d'associer les citoyens à la décision",
  "associer les (citoyens|francais)|co-?construction|co-?construire|participation (citoyenne|des citoyens) a la decision|faire participer les (citoyens|francais)", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Efficacité de la délibération",
  "efficac(e|es|ite)|a (bien )?fonctionne|ca marche|porte(r)? ses fruits", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Inefficacité de la convention",
  "inefficac(e|es|ite)|inutile|pour rien|coup d'epee dans l'eau|(operation|coup) de (com|communication)|gadget|alibi|poudre aux yeux|faire-valoir", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Réussite",
  "(reussite|succes) (de |du |pour )?(la |cette |leur |l')?(convention|exercice|experience|processus|CONVREF)|CONVREF\\w* (est|a ete|fut) (un|une) (succes|reussite)|(convention|exercice|experience|processus) (a )?reussi(e)?|exemplaire|pari (gagne|reussi)", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Critique d'un manque d'ambition",
  "manque d'ambition|pas assez ambitieu|timide(s|ment)?|insuffisant(e|es|s)?|en deca|a minima|frilos", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Rappel de l'objectif initial",
  "objectif initial|initialement|au depart|a l'origine", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Caractère vague du mandat citoyen",
  "(mandat|question|commande) (floue?|vague|tres large|trop large|imprecise?|ouverte)|on ne sait pas (vraiment |tres bien )?(ce que|a quoi)", TRUE, NA, FALSE,
  "Public influence", "Public influence", "Acceptabilité",
  "acceptab(le|les|ilite)|acceptation sociale|faire accepter|accepte(e|es)? par (la population|les francais)", TRUE, NA, FALSE,

  # ---------------- CITIZENS' INVOLVEMENT -------------------------------------
  "Citizens' involvement", "Citizens' involvement", "Citoyens",
  "citoyen(ne)?s?|conventionnel(le)?s|membres de la convention|participant(e)?s", TRUE, NA, FALSE,
  "Citizens' involvement", "Citizens' involvement", "Incarnation",
  "[A-Z][a-z]+(-[A-Z][a-z]+)?( [A-Z]\\.)?, \\d{2} ans", TRUE, NA, TRUE,
  "Citizens' involvement", "Citizens' involvement", "Citation directe d'un citoyen",
  "(<<|\")[^>\"]{15,}(>>|\")", TRUE, "_speaker_is_citizen", FALSE,
  # auxiliary code (not reported): the paragraph identifies a member as speaker
  "_aux", "_aux", "_speaker_is_citizen",
  "[A-Z][a-z]+(-[A-Z][a-z]+)?( [A-Z]\\.)?, \\d{2} ans|\\b([Uu]n|[Uu]ne|[Cc]ette|[Cc]e|[Ll]'un|[Ll]'une) (des )?(citoyen|citoyenne|conventionnel|conventionnelle|participant|participante|membres? de la convention|tire au sort|tiree au sort)s?\\b|(citoyen|conventionnel|participant)(ne|le|e)?s? (de |du |venu|originaire|habitant)|(temoigne|raconte|confie)(nt)? (un|une|les)? ?(citoyens?|conventionnel|participants?)", TRUE, NA, TRUE,
  "Citizens' involvement", "Citizens' involvement", "Ressenti des citoyens",
  "fier(e|s|es|te)|emotion(s|ne|nes|nel)?|emu(e|s|es)?|touche(e|s|es)?|ressenti|boule au ventre|bouleverse", TRUE, "Citoyens", FALSE,
  "Citizens' involvement", "Citizens' involvement", "Aspiration des citoyens",
  "(veulent|voudraient|souhaitent|aspirent a|reclament|revent)", TRUE, "Citoyens", FALSE,
  "Citizens' involvement", "Citizens' involvement", "Engagement individuel",
  "(s'est|se sont|s'etait) (engage|investi)e?s?|engagement (personnel|individuel)|(a|ont) (pris|consacre) (sur )?(son|leur) temps|conge(s)? pour (participer|sieger)", TRUE, "Citoyens", FALSE,
  "Citizens' involvement", "Citizens' involvement", "Mise en avant de l'engagement citoyen",
  "engagement (citoyen|des citoyens|de ces citoyens)|implication (des citoyens|citoyenne)|mobilisation (des citoyens|citoyenne)", TRUE, NA, FALSE,
  "Citizens' involvement", "Citizens' involvement", "Motivations des participants",
  "motivations?|a accepte (de participer|l'invitation|de sieger)|par curiosite|envie de (participer|comprendre|m'impliquer)", TRUE, NA, FALSE,
  "Citizens' involvement", "Citizens' involvement", "Désengagement citoyen",
  "abandonne|ont quitte la convention|demission(ne)?|se sont retire|desist|absenteisme|ne sont (plus )?venus", TRUE, NA, FALSE,
  "Citizens' involvement", "Citizens' involvement", "Nécessité de s'engager",
  "il faut (s'engager|agir|que chacun)|chacun doit|devoir (de )?citoyen|necessite (de s'engager|d'agir)", TRUE, NA, FALSE,

  # ---------------- ISSUE-RELATED ----------------------------------------------
  "Issue-related", "Issue-related", "Questions écologiques",
  "climat(ique|iques)?|ecolog|environnement|emissions?|gaz a effet de serre|co2|carbone|renovation (thermique|energetique)|biodiversite|ecocide", TRUE, NA, FALSE,
  "Issue-related", "Issue-related", "Sensibilité écologie",
  "sensib(le|les|ilite) (a l'|aux questions )?ecolog|conscience ecologique|fibre ecolog|ecolos?\\b", TRUE, NA, FALSE,
  "Issue-related", "Issue-related", "Lier social et écologie",
  "fin du monde.{0,30}fin du mois|transition juste|(social|sociale|sociales).{0,40}(ecolog|climat)|(ecolog|climat).{0,40}(social|sociale|sociales)", TRUE, NA, FALSE,
  "Issue-related", "Issue-related", "\"esprit de justice sociale\"",
  "justice sociale|equit(e|able)|inegalites?", TRUE, NA, FALSE,
  "Issue-related", "Issue-related", "Sujet de débat",
  "fin de vie|euthanasie|suicide assiste|aide (active )?a mourir|soins palliatifs|sedation|claeys-leonetti|rythmes? (scolaires|de l'enfant|des enfants)|vacances scolaires|temps de l'enfant|ecrans?|sommeil|periscolaire|semaine de quatre jours", TRUE, NA, FALSE,
  "Issue-related", "Issue-related", "Importance du sujet",
  "sujet (majeur|essentiel|crucial|sensible|grave|delicat|intime)|question (de societe|essentielle|intime|existentielle)|enjeu (majeur|de societe|essentiel)", TRUE, NA, FALSE,
  "Issue-related", "Issue-related", "Mise en avant des enjeux",
  "enjeux?\\b|en jeu", TRUE, NA, FALSE,

  # ---------------- EXOGENOUS ---------------------------------------------------
  "Exogenous", "Exogenous", "Contexte",
  "sur fond de|dans un contexte|dans un climat (de|social|politique)|en pleine (crise|pandemie|reforme)|covid|confinement|pandemie|reforme des retraites", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Gilets Jaunes",
  "gilets? jaunes?|ronds?-points?", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Pourquoi la convention ?",
  "grand debat|nee? (de|du|apres) la crise|issue du grand debat|(pourquoi|origine de) (cette|la) convention|repondre a la crise", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Enjeu politique",
  "enjeu politique|calcul politique|strategie (politique|presidentielle)|electoral(e|es|iste)?|presidentielle|reelection|campagne (presidentielle|electorale)", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Tensions au sein de la majorité",
  "(au sein de|dans) la majorite|majorite (divisee|presidentielle)|renaissance|\\blrem\\b|republique en marche|\\bmodem\\b|horizons", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Point de vue macroniste sur la convention",
  "macronistes?|(depute|ministre|proche|cadre)s? (lrem|renaissance|macronistes?|de la majorite)|entourage du (president|chef de l'etat)|(l'elysee|l'executif) (estime|juge|considere|assure)", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Dénonciation de la politisation",
  "politis(ation|e|ee|es)|instrumentalis|recuper(ation|e|ee)|tribune politique|manipul", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Pression des militants",
  "militant(e)?s?|lobbys?|lobbies|groupes? de pression|activistes?|\\bong\\b|\\badmd\\b|associations? (ecologistes|militantes|pro-?euthanasie)", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Personnalités",
  # Extend this list with the names YOU consider relevant (guarantors, ministers, figures)
  "cyril dion|laurence tubiana|thierry pech|claire thoury|nicolas hulot|elisabeth borne|barbara pompili|olivier veran|agnes firmin le bodo|catherine vautrin|gabriel attal|francois bayrou|jean-?francois delfraissy|pap ndiaye|elisabeth borne", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Avis externes sur la convention",
  "politologue|sociologue|chercheu(r|se|rs|ses)|professeur(e)? (de|a|en)|universitaire|philosophe|selon (le|la|les) (specialiste|expert)s?", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Institutions",
  "conseil (constitutionnel|d'etat)|cour des comptes|association des maires|\\bamf\\b|haut conseil|\\bccne\\b|comite consultatif national d'ethique|ministere|matignon|prefecture", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Intérêt international",
  "(interet|echo|retentissement|regard|presse|observateurs?|delegations?|medias?) (international|internationaux|etrangers?|etrangeres?)|monde entier|(suivie?s?|observee?s?|etudiee?s?|regardee?s?|copiee?s?|imitee?s?) (a l'etranger|par d'autres pays|hors de nos frontieres|dans d'autres pays)|(conventions?|assemblees?|jurys?) citoyen(ne)?s? (a l'etranger|en (allemagne|belgique|espagne|ecosse|irlande|europe))|modele (pour|a) l'etranger", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Coût économique de la convention",
  "cout(e)? (de la convention|de l'exercice|de cette convention)|(la convention|l'exercice) (a )?coute|budget (de la convention|de l'exercice|alloue)|millions? d'euros.{0,60}CONVREF|CONVREF.{0,60}millions? d'euros|defray|indemnis(e|es|ation)? (des )?(citoyens|participants|membres|conventionnels)|(citoyens|participants|membres|conventionnels) (sont |etaient )?indemnis", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Médiatisation",
  "mediatis|medias?\\b|journalistes?|couverture mediatique|cameras?|projecteurs", TRUE, NA, FALSE,
  "Exogenous", "Exogenous", "Mise en avant du président",
  "macron|chef de l'etat|president de la republique|l'elysee", TRUE, NA, FALSE,

  # ---------------- EXOGENOUS: VALENCE -----------------------------------------
  "Exogenous: Valence", "Exogenous", "Critiques adressées / Doutes",
  "critique(s)? (de|contre|a l'egard|a l'encontre|virulente|severe)|critiquent|critiquer|critique (la|le|les|l')|doutes? (sur|quant|de)|met(tent)? en doute|sceptic|perplex|mefian|emettent des reserves|(avec|des|de fortes|quelques) reserves (sur|quant)", TRUE, NA, FALSE,
  "Exogenous: Valence", "Exogenous", "Craintes",
  "crain(t|te|tes|dre|nent)|peurs?|redout|apprehension", TRUE, NA, FALSE,
  "Exogenous: Valence", "Exogenous", "Le ver était-il dans le fruit ?",
  NA, FALSE, NA, FALSE,
  "Exogenous: Valence", "Exogenous", "Volonté de rassurer",
  "rassur(er|ant|ante|e)|se veut (rassurant|confiant)e?|pas d'inquietude", TRUE, NA, FALSE,
  "Exogenous: Valence", "Exogenous", "Incertitude sur la manière d'interpréter la convention",
  NA, FALSE, NA, FALSE,
  "Exogenous: Valence", "Exogenous", "Surprise",
  "surpri(s|se|ses|nant|nante)|etonn|inattendu(e|s|es)?|contre toute attente", TRUE, NA, FALSE,
  "Exogenous: Valence", "Exogenous", "Défiance des citoyens",
  "defiance|mefiance|crise de confiance|perte de confiance|discredit|desaffection", TRUE, NA, FALSE,

  # ---------------- EXOGENOUS: NOVELTY ------------------------------------------
  "Exogenous: Novelty", "Exogenous", "Mise en avant du caractère inédit / important",
  "inedit(e|s|es)?|sans precedent|(une )?premiere (fois|en france|mondiale)|historique|jamais vu|unique en son genre", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Rappel d'expériences precédentes",
  # + automatic rule in europresse_coding.R: a paragraph naming ANOTHER convention
  #   than the article's main convention is coded here
  "precedente convention|(comme|a l'instar de) (pour |lors de )?la (convention|precedente)|grand debat national", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Renouveau democratique",
  "renouveau democratique|revitalis|reinvent(er)? la democratie|souffle (democratique|nouveau)", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Innovation démocratique",
  "innovation(s)? democratique(s)?|democratie (participative|deliberative|directe)|experimentation democratique|exercice democratique|laboratoire", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Renouveler la représentation",
  "renouveler la representation|completer la democratie representative|troisieme chambre|chambre (citoyenne|du futur)", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Critique de la representation",
  "crise de la (representation|democratie)|elus (deconnectes|coupes)|deconnexion (des elus|entre)", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Démocratie contre populisme",
  "populis(me|te|tes)|antidote", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Irlande",
  "irland", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Expériences locales",
  "(conventions?|assemblees?) (citoyenne?s? )?(locales?|municipales?|regionales?|departementales?)|budgets? participatifs?|a l'echelle (locale|de la ville|d'une commune)", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Différences avec les expériences précédentes",
  "contrairement a (la|celle)|a la difference de|differemment de la", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Inefficacite des innovations démocratiques",
  NA, FALSE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Initiative citoyenne",
  "initiative citoyenne|\\bric\\b|referendum d'initiative|petitions?", TRUE, NA, FALSE,
  "Exogenous: Novelty", "Exogenous", "Importance de la convention",
  NA, FALSE, NA, FALSE
)
