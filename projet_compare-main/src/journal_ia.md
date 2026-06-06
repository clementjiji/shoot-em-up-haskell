Quand je déplace mon vaisseau trop à gauche ou en haut, ses coordonnées deviennent négatives et il sort de l'écran. Voici ma fonction actuelle
-- modifie l'etat du jeu pour deplacer le vaisseau
depJ :: Direction -> EtatJeu ()
depJ dir = Etat (\env -> 
    let jou = envJou env
        (C x y)=jCoord jou
        newX=case dir of
            G->x-1
            D-x+1
            _->x
        newY=case dir of
            H->y-1
            B->y+1
            _->y
        newJ=jou {jCoord = C newX newY}
    in (env{envJou=newJ}, ()))


Aide moi a corriger cette erreur de type : * Couldn't match expected type `Integer' with actual type `Int'
    * In the first argument of `(*)', namely `nbDetruits'
      In the second argument of `(+)', namely `nbDetruits * 10'
      In the expression: envScore env + nbDetruits * 10
    |
402 |         nouveauScore = envScore env + nbDetruits * 10


Dans quelle partie du code actuel faire ca ?  Maybe : l’utilisation de Data.Map doit ˆetre faite de mani`ere ´el´egante (do-notation), en enchaˆınant les
requˆetes (lookup) dans la monade Maybe.


Est ce que c bien comme ca? --identifier le type d'un item
etiquette :: Item -> Etiquette
etiquette (Soin _)     = "soin"
etiquette (Bouclier _) = "bouclier"
etiquette (Munition _) = "munition"
etiquette (Aimant _)   = "aimant"

--convertit la liste des objets en un dictionnaire
itemsParCoord :: [Item] -> Map Coord Etiquette
itemsParCoord items= Map.fromList [(coordItem i,etiquette i) | i<-items]

--dictionnaire associant chaque etiquette d'objet a son effet sur le jeu
effetsParEtiquette :: Map Etiquette (Envi->Envi)
effetsParEtiquette = Map.fromList
    [("soin", \env->env {envJou=(envJou env) {jPv=min 5 (jPv(envJou env)+1)}})
    ,("bouclier",\env->env {envJou=(envJou env) {jBouclier=True}})
    ,("munition",\env->env {envJou=(envJou env) {jMunitions=jMunitions (envJou env)+1}})
    ,("aimant",\env->env {envScore=envScore env + 5 })
    ]





J'aimerais ajouter un sorte de brouillard qui gene la vision du joueur a partir d'un certain score pour rendre le jeu un peu plus compliqué. Comment faire?


Je dois utiliser Hspec mais je ne comprends pas trop comment ca marche. Donne moi un exemple simple pour que je vois a quoi ressemble la syntaxe avec les describe et shoulbe.


 * No instance for `Show Tir' arising from a use of `shouldBe'
    * In a stmt of a 'do' block:
        envTirs envApres `shouldBe` [Tir (C 10 9)]
      In the second argument of `($)', namely
        `do let envAvant = ...
            let (envApres, _) = runEtat tire envAvant
            jMunitions (envJou envApres) `shouldBe` 0
            length (envTirs envApres) `shouldBe` 1
            ....'
      In a stmt of a 'do' block:
        it "tire si munition"
          $ do let envAvant = ...
               let (envApres, _) = runEtat tire envAvant
               jMunitions (envJou envApres) `shouldBe` 0
               length (envTirs envApres) `shouldBe` 1
               ....
   |        
98 |             envTirs envApres `shouldBe` [Tir (C 10 9)] --tir au dessus du j
   |                              
            
pour gloss sur haskell il me faut freeglut 3.0.0 MSVC Package ilstalle le pour mon projet


pourquoi tu a fait ca alors ?


donne moi des indications sur comment utiliser ka bibkiothèque gloss en haskell


fait moi un resumer du fonctionnement du systeme de graphisme avec gloss

fait moi une version plus detailler

explqiue moi la partie then items else itemsTouches dans aToucheAimant = ilExiste estAimant itemsTouches / vraisItemsTouches = if aToucheAimant then items else itemsTouches / vraisItemsRestants = if aToucheAimant then [] else itemsRestants

donne moi un tuto comment integrer gloss a un projet jeu haskell deja fait qui a un affichage ascii dans le terminal 

donne moi des indication sur comment faire la partie hasard ?

c'est quoi la monade maybe ?

explique moi a quoi ca sert le Data.map et le lookup

coment ajouter gloss au yaml ?

explique mi la partie 2 je ne connais rien a la bibliothèque gloss aucune
   des fonctions ou fonctionnalité donne moi un exemple concret et fonctionnel
   pour que je m'en inspire utilse pour l'exemple mon projet

ou et la fonction play ?

explique mi plus en detaile lapartie RENDER

ca je comprend pas dessine :: Envi -> Picture

toucheItems (C x y)(Bouclier(C x' y')) = (x==x' && y==y') comment faire pourque ce ne soit pas juste bouclier mais tous les éléments de Items

pourquoi ca ne fonctionne pas pertePVJo :: Joueuse->Joueuse 
pertePVJo (Joueuse co pv _ _) = Joueuse co (pv-1)

comment utiliser filter ?

j'ai un probleme avec env dans | otherwise = case filter (\i -> toucheItem co i) (envItem env) of
                  (Soin _     : _) -> SOIN
                  (Bouclier _ : _) -> BOUCLIER
                  (Munition _ : _) -> MUNITION
                  []               -> VIDE

les tires on 2 probleme il reste sur place une fois tirer il n'avance pas quand sa scroll et disparait si il touche le haut et quand un tir touche un obstacle rien ne ce passe

je ne comprend toujours pas quel interet dans le l'exemple que tu ma donner ?

explique moi en quelque ligne concretement a quoi ca sert

Mantenant je voudrait ajouter des graphisme avec gloss

on a pas besoins de faire coordVersPixel ?

pour dessineJoueuse :: Ecran -> Joueuse -> Picture comment recuperer les coordonner de joueur ? @Github/projet_haskell/src/Render.hs

ya rectangleSolid tailleCase tailleCase ?

comment faire du paterne matching

verifie chaque fichier pour voir si il manque quelquechose qui bloque la compilation

j'ai wsl on peut pas lance directement depuis wsl sans devoir tout installer ?

coment ajouter gloss au yaml ?

pour gloss sur haskell il me faut freeglut 3.0.0 MSVC Package ilstalle le pour mon projet

explique mi la partie 2 je ne connais rien a la bibliothèque gloss aucune des fonctions ou fonctionnalité donne moi un exemple concret et fonctionnel pour que je m'en inspire utilse pour l'exemple mon projet

explique mi plus en detaile lapartie RENDER



