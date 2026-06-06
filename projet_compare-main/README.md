# Shoot'em Up Haskell 🚀

Un jeu d'arcade *shoot'em up* à défilement vertical, entièrement développé en **Haskell** avec la bibliothèque graphique [Gloss](https://hackage.haskell.org/package/gloss).

Vous pilotez un vaisseau, esquivez (ou détruisez) les obstacles qui défilent vers le bas, ramassez des bonus et tentez de survivre le plus longtemps possible pour maximiser votre score — le tout dans un brouillard de guerre qui s'épaissit au fil de la partie.

> Projet réalisé dans le cadre de l'UE **Programmation Comparée (LU3IN032)** à Sorbonne Université.

## ✨ Fonctionnalités

- **Défilement automatique** : les obstacles (cailloux) tombent du haut de l'écran à un rythme régulier.
- **Système de tir** : détruisez les obstacles avec vos munitions pour gagner des points bonus.
- **Bonus à ramasser** :
  - `+` **Soin** — restaure 1 point de vie (maximum 5)
  - `@` **Bouclier** — absorbe le prochain choc
  - `!` **Munition** — recharge une munition pour tirer
  - `A` **Aimant** — aspire tous les bonus présents à l'écran et octroie des points
- **Brouillard de guerre dynamique** : la zone visible se réduit au fur et à mesure que le score augmente, augmentant progressivement la difficulté.
- **Gestion des points de vie et du bouclier**, avec écran de fin de partie.
- **Système de score** récompensant la survie et la destruction d'obstacles.

## 🎮 Contrôles

| Touche          | Action                |
|-----------------|-----------------------|
| `C`             | Démarrer la partie    |
| `Z` `Q` `S` `D` | Déplacer le vaisseau  |
| `Espace`        | Tirer                 |

## 🛠️ Aspects techniques

Ce projet met en pratique plusieurs concepts centraux de la programmation fonctionnelle :

- **Monade d'état personnalisée** (`Etat s a`) : implémentée à la main avec ses instances `Functor`, `Applicative` et `Monad`, elle encapsule l'évolution de l'environnement de jeu (`Envi`) à chaque tour.
- **Monade `Maybe`** : utilisée pour résoudre proprement l'application des effets de bonus (recherche dans un dictionnaire d'effets, sans exception).
- **Types algébriques** : modélisation du joueur, des obstacles, des bonus, des tirs et de l'état de la partie via des `data` types.
- **Dictionnaires (`Data.Map.Strict`)** : association des étiquettes de bonus à leurs effets sur l'environnement.
- **Génération pseudo-aléatoire déterministe** : apparition des obstacles et des bonus calculée à partir de l'état courant (positions, score), sans dépendance externe.
- **Séparation logique / affichage** : toute la logique du jeu est pure (module `Lib`), l'interface graphique (`Gui`) ne fait qu'observer et faire évoluer l'état via le pattern `play` de Gloss (`render` / `event` / `update`).

## 📁 Structure du projet

```
.
├── app/
│   └── Main.hs        # Point d'entrée : lance l'interface graphique
├── src/
│   ├── Lib.hs         # Cœur du jeu : types, monade d'état, logique (mouvement, tirs, collisions, scroll)
│   └── Gui.hs         # Rendu graphique et gestion des événements (Gloss)
├── test/
│   └── Spec.hs        # Tests unitaires (Hspec)
├── package.yaml       # Configuration du projet (hpack)
├── projet.cabal       # Fichier Cabal généré
├── stack.yaml         # Configuration Stack
└── README.md
```

> Note : une version textuelle (rendu ASCII dans le terminal) de la boucle de jeu est conservée en commentaire dans `app/Main.hs` et `src/Lib.hs`, à titre historique.

## 🚀 Installation et lancement

Le projet utilise [Stack](https://docs.haskellstack.org/). Gloss s'appuie sur OpenGL/GLUT, qui doit être disponible sur votre système.

```bash
# Cloner le dépôt
git clone https://github.com/<votre-utilisateur>/<votre-repo>.git
cd <votre-repo>

# Compiler le projet
stack build

# Lancer le jeu
stack run
```

### Dépendances système (GLUT / OpenGL)

Selon votre plateforme, vous devrez peut-être installer les bibliothèques graphiques :

- **Linux (Debian/Ubuntu)** : `sudo apt install freeglut3-dev`
- **macOS** : GLUT est généralement déjà présent.
- **Windows** : un fichier `freeglut.dll` est fourni à la racine du projet.

## 🧪 Tests

Une suite de tests unitaires couvre les fonctions clés de la logique (somme, détection de collisions, application des bonus, perte de PV, déplacements, tirs, défilement) :

```bash
stack test
```

## 👥 Auteurs

- **Clément JIANG**
- **Catherine LI**

## 📄 Licence

Ce projet est distribué sous licence **BSD-3-Clause**. Voir le fichier [LICENSE](LICENSE) pour plus de détails.
