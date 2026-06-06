module Lib where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)

-- Preliminaires
somme :: [Integer] -> Integer 
somme [] = 0
somme (h : t) = h + somme t

ilExiste :: (a -> Bool) -> [a] -> Bool
ilExiste _ [] = False
ilExiste f (h:t) = f h || ilExiste f t 

jsqZer :: Integer -> [Integer]
jsqZer 0 = [0]
jsqZer a = a : jsqZer (a-1)

depZer :: Integer -> [Integer]
depZer 0 = [0]
depZer a = depZer (a-1) ++ [a] 

zeros :: Integer -> [Integer]
zeros 0 = []
zeros n = [0] ++ zeros (n-1)

--Tyes de donnees
data Ecran = Ecran { 
                    ecrHt :: Integer, --Hauteur de l'ecran
                    ecrLg :: Integer  --Largeur de l'ecran
                   }

data Coord = C { 
                cx :: Integer, 
                cy :: Integer 
               } deriving (Eq, Ord, Show)

data Obstacle = Caillou Coord 

--notre type algebrique de donnees pour les bonus
data Item = Soin Coord| Bouclier Coord | Munition Coord | Aimant Coord


data Tir = Tir Coord deriving(Eq, Show)

data Joueuse = Joueuse {
                        jCoord     :: Coord,
                        jPv        :: Integer,
                        jBouclier  :: Bool, --true si le bouclier est actif
                        jMunitions :: Integer
                       }


--On enleve le statut gagne car on a pas de condition de victoire
data Statut = Initial | Perdu | EnCours 
              deriving (Show, Eq)


--l'environnement c'est la memoire globale de notre jeu
--elle contient absolument tout ce qu'il faut retenir a un instant t
data Envi = Envi {
                  envEcr :: Ecran,
                  envJou :: Joueuse,
                  envObs :: [Obstacle],
                  envSt :: Statut,
                  envItem :: [Item],
                  envScore :: Integer,
                  envTirs :: [Tir]
                 }

--les differents caracteres visibles a l'ecran
data Case = OBS | JOU | VIDE | SOIN | MUNITION | BOUCLIER | TIR | AIMANT | BROUILLARD
            deriving Eq

--etiquette identifiant le type d'un item
type Etiquette=String

--comment chaque Case doit s'fficher dans le terminal ASCII
instance Show Case where
    show OBS = "O"
    show JOU = "^"
    show VIDE = " "
    show SOIN = "+"
    show BOUCLIER = "@"
    show MUNITION = "!"
    show TIR = "|"
    show AIMANT = "A"
    show BROUILLARD = "."


--etat du jeu au tout premier tour 
envi :: Envi
envi = Envi (Ecran 30 60) 
               (Joueuse (C 15 29) 3 False 0) --joueur 3PV, 0 munitions
               [Caillou (C 15 5),Caillou (C 14 15),Caillou (C 10 20)] --3 cailloux au depart
               Initial
               [] --liste items vite au depart
               0  --score a 0
               [] --liste de tirs vide au depart


-- Determine le contenu exact d'une case a une coordonnee donnee
contenu :: Coord -> Envi -> Case
contenu co env
    |jCoord (envJou env)==co = JOU

    --gestion du brouillard: si la case est trop haute par rapport au joueur, on la cache
    |cy co < (cyJoueur-distanceVisibilite) = BROUILLARD

    |ilExiste (\(Caillou c)->c==co)(envObs env) = OBS

    |ilExiste (\(Tir c)->c==co)(envTirs env)=TIR

    |otherwise = case filter (\i->coordItem i==co) (envItem env) of
                  (Soin _     : _) -> SOIN
                  (Bouclier _ : _) -> BOUCLIER
                  (Munition _ : _) -> MUNITION
                  (Aimant _   : _) -> AIMANT
                  []               -> VIDE
    where 
        --on recupere la hauteur y du joueur pour calculer le brouillard
        cyJoueur = cy (jCoord (envJou env))
        score=envScore env

        --different niveaux de difficulte avec le brouillard selon le score
        distanceVisibilite
            |score<200 = 100 --pas de brouillard
            |score<400= 10   --brouillard a 10 cases du joueurs
            |score<600=7     -- a 7 cases
            |otherwise =4    



-- Affichage ligne par ligne de l'environnement
instance Show Envi where
   show env | envSt env /= Perdu = (foldr (\y acc -> foldr (ligne env y) ("\n" ++ acc) (depZer (ecrLg (envEcr env) - 1)))
                     "\n"
                     (depZer (ecrHt (envEcr env) - 1)) )
                ++ "PV: " ++ show (jPv (envJou env))
                ++ " | Bouclier: " ++ show (jBouclier (envJou env))
                ++ " | Munitions: " ++ show (jMunitions (envJou env))
                ++ " | Score: " ++ show (envScore env)
                ++ " | Statut: " ++ show (envSt env) ++ "\n"
            | otherwise = "Perdu!!! Score final: " ++ show (envScore env) ++ "\n"
             where ligne e y x acc = show (contenu (C x y) e) ++ acc


-- Monade d'etat
data Etat s a = Etat (s->(s,a))

instance Functor (Etat s) where
    -- fmap :: (a -> b) -> Etat s a -> Etat s b
    fmap f (Etat p1) = Etat (\x -> let (x', y) = p1 x in (x', f y))

instance Applicative (Etat s) where
    -- pure :: a -> Etat s a
    pure y = Etat (\x -> (x, y))
    -- (<*>) :: Etat s (a -> b) -> Etat s a -> Etat s b
    (<*>) (Etat pf) (Etat py) = Etat (\x ->
        let (x', f) = pf x
            (x'', y) = py x'
        in (x'', f y)
        )

instance Monad (Etat s) where
    -- return :: a -> Etat s a
    return = pure
    -- (>>=) :: Etat s a -> (a -> Etat s b) -> Etat s b
    (>>=) (Etat p1) f = Etat (\x -> 
        let (x', y) = p1 x
            (Etat p2) = f y 
        in p2 x'
      )

--alias pour que notre Etat soit de type Envi
type EtatJeu a = Etat Envi a

--fonction pour executer la monade
runEtat :: Etat s a -> s -> (s,a)
runEtat (Etat f) s = f s

--fonction pour extraire les coordonnee peu importe le type d'Item
coordItem :: Item ->Coord
coordItem (Soin c)     = c
coordItem (Bouclier c) = c
coordItem (Munition c) = c
coordItem (Aimant c)   = c


--Partie monade maybe
--identifier le type d'un item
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


--verifie si la case ciblee declenche un effet:
--y'a t il un objet a cette coordonnee?
--si oui, cet objet a t il un effet connu
effetA :: Coord -> [Item] -> Maybe (Envi -> Envi)
effetA coord items = do
    etiq <- Map.lookup coord itemsParCoord' --map.lookup sert a chercher une info dans un dico
    effet <- Map.lookup etiq effetsParEtiquette
    return effet
  where
    itemsParCoord' = itemsParCoord items

--appliquer l'effet d'une case sur l'envi actuel
--si effet trouvé (just f), on met a jour le jeu en lui appliquant f
--si case vide ou Nothing, pas de modification
appliqueItemM :: Coord -> Envi -> Envi
appliqueItemM coord env = case effetA coord (envItem env) of
    Just f  -> f env
    Nothing -> env

--ancienne methode d'application (gardee au cas ou)
--application des bonus quand le joueur les ramasse
appliqueItem :: Item -> Envi -> Envi
appliqueItem (Soin _) env = 
    let pvActuel = jPv (envJou env)
        nouveauPv = min 5 (pvActuel + 1) --5 PV max
    in env {envJou=(envJou env) {jPv=nouveauPv}}
appliqueItem (Bouclier _) env = env {envJou=(envJou env) {jBouclier=True}}
appliqueItem (Munition _) env = env {envJou=(envJou env) {jMunitions=jMunitions (envJou env) + 1 }}
appliqueItem (Aimant _) env = env {envScore=envScore env + 5}


-- Verifier collisions par coordonnees
toucheObs :: Coord -> Obstacle -> Bool
toucheObs (C x y)(Caillou(C x' y')) = (x==x' && y==y')

toucheItem :: Coord -> Item -> Bool
toucheItem (C x y) (Soin (C x' y'))     = (x==x' && y==y')
toucheItem (C x y) (Bouclier (C x' y')) = (x==x' && y==y')
toucheItem (C x y) (Munition (C x' y')) = (x==x' && y==y')
toucheItem (C x y) (Aimant (C x' y')) = (x==x' && y==y')

toucheTirObs :: Tir -> Obstacle -> Bool
toucheTirObs (Tir (C x y)) (Caillou (C x' y')) = (x==x' && y==y')


--perte d'un pv du joueur
pertePVJo :: Joueuse->Joueuse 
pertePVJo jou = jou {jPv = jPv jou -1}

--perte de PV dans l'environnement global
pertePVEnv :: Envi -> Envi
pertePVEnv env 
    --Le joueur a un bouclier => le bouclier se casse
    | jBouclier (envJou env)= env {envJou=(envJou env) {jBouclier=False }}
    
    --Pas de bouclier et plus de 1 PV => on perd 1 PV
    | jPv (envJou env)>1 = env{envJou=pertePVJo (envJou env)}
    
    --Pas de bouclier et 1 seul PV => perd le PV et la partie est terminee.
    | otherwise = env{envJou=pertePVJo (envJou env),envSt=Perdu}



data Direction = H | B | G | D | N 
    deriving Eq

--modifie l'etat du jeu pour deplacer le vaisseau (avec limite de l'ecran)
depJ :: Direction -> EtatJeu ()
depJ dir = Etat (\env -> 
    let jou = envJou env
        (C x y)=jCoord jou
        ecr=envEcr env
        newX=case dir of
            G->max (x-1) 0
            D->min (x+1) (ecrLg ecr-1)
            _->x
        newY=case dir of
            H->max (y-1) 0
            B->min (y+1) (ecrHt ecr-1)
            _->y
        newJ=jou {jCoord=C newX newY}
    in (env{envJou=newJ}, ()))

--tirer un missile 
tire :: EtatJeu ()
tire = Etat (\env ->
    let jou = envJou env
        (C x y)=jCoord jou
        m=jMunitions jou
    in if m>0
        --s'il reste des munitions, on en retire une et on ajoute un Tir au dessus du joueur
       then (env {envJou = jou {jMunitions=m-1},envTirs = Tir (C x (y-1)) : envTirs env }, ())
       else (env, ()) ) --sinon, rien

--fait descendre un object d'une case, donc y+1
descendItem :: Item -> Item
descendItem (Soin (C x y))     = Soin (C x (y+1))
descendItem (Bouclier (C x y)) = Bouclier (C x (y+1))
descendItem (Munition (C x y)) = Munition (C x (y+1))
descendItem (Aimant (C x y)) = Aimant (C x (y+1))

-- Scrolling
scroll :: EtatJeu ()
scroll = Etat (\env ->
    let obs=envObs env
        ecr=envEcr env
        items=envItem env     
        
        -- calcul pseudo-aleatoire base sur la position des cailloux et le score
        -- (utiliser le score permet de casser les boucles infinies)
        sommeCoords=sum [x*y | Caillou (C x y) <- obs]
        pseudoRand=(sommeCoords + envScore env + 7) `mod` ecrLg ecr

        --Pseudo random pour les items (different de celui des cailloux)
        sommeItems=sum [cx (coordItem i) * cy (coordItem i) | i <- items]
        pseudoRandI=(sommeItems + envScore env + 13) `mod` ecrLg ecr
        
        --Descend chaque obstacle et les items, et supprime ceux qui sortent de l'ecran (y>=ecrH)
        obsDescendus=[Caillou (C x (y+1)) | Caillou (C x y) <- obs, y<ecrHt ecr-1]
        itemsDescendus=[descendItem i | i <- items, cy (coordItem i) < ecrHt ecr-1]

        -- Ajout d'un nouveau caillou en haut y=0 a chaque tour
        newObs=Caillou (C pseudoRand 0) : obsDescendus

        -- Ajout d'un nouvel item en haut tous les 5 tours
        nouvelItem=case (pseudoRand + envScore env) `mod` 6 of
                     0 -> Soin (C pseudoRandI 0)
                     1 -> Bouclier (C pseudoRandI 0)
                     2 -> Aimant (C pseudoRandI 0)
                     _ -> Munition (C pseudoRandI 0) -- plus de chance d'avoir une munition
                     
        newItems=if pseudoRand `mod` 5==0
                 then nouvelItem : itemsDescendus
                 else itemsDescendus
                 
    in (env{envObs=newObs,envItem=newItems,envScore=envScore env + 1},()))

--verifie si l'item est un aimant
estAimant :: Item -> Bool
estAimant (Aimant _) = True
estAimant _ = False

collisions :: EtatJeu ()
collisions = Etat (\env ->
    let jou = envJou env
        obs = envObs env
        items = envItem env
        c = jCoord jou

        touche = ilExiste (\o -> toucheObs c o) obs
        envApresObs = if touche then pertePVEnv env else env
        obsRestants = if touche then filter (\o-> not (toucheObs c o)) obs else obs

        itemsTouches  = filter (\i->toucheItem c i) items
        itemsRestants = filter (\i->not (toucheItem c i)) items

        aToucheAimant = ilExiste estAimant itemsTouches
        
        vraisItemsTouches  = if aToucheAimant then items else itemsTouches
        vraisItemsRestants = if aToucheAimant then [] else itemsRestants

        
        envApresItems = foldr (\item->appliqueItemM (coordItem item)) envApresObs vraisItemsTouches

    in (envApresItems {envObs=obsRestants,envItem=vraisItemsRestants},()) )

--Fais monter les tirs vers le haut de l'ecran
avanceTirs :: EtatJeu ()
avanceTirs = Etat (\env ->
    let tirs = envTirs env
        tirsMontes = [Tir (C x (y-1)) | Tir (C x y) <- tirs, y>0]
    in (env{envTirs=tirsMontes},()))

--Verifie si un tir a detruit un caillou
collisionsTirs :: EtatJeu ()
collisionsTirs = Etat (\env ->
    let tirs=envTirs env
        obs=envObs env

        --Un tir touche un obstacle ?
        tirTouche t = ilExiste (\o->toucheTirObs t o) obs
        --Un obstacle est touche par un tir ?
        obsTouche o = ilExiste (\t->toucheTirObs t o) tirs

        tirsRestants = filter (\t-> not (tirTouche t)) tirs
        obsRestants  = filter (\o-> not (obsTouche o)) obs

        --Bonus de score : +10 par obstacle detruit
        nbDetruits   = length obs - length obsRestants 
        --fromIntegral convertit Int en un autre (ici Integer)
        nouveauScore = envScore env + fromIntegral nbDetruits * 10

    in (env {envTirs=tirsRestants, envObs=obsRestants, envScore=nouveauScore},()))

affiche :: EtatJeu String
affiche = Etat (\env -> (env, show env))

tour :: Char -> EtatJeu String
tour c = do
    let dir = case c of
            'z' -> H
            's' -> B
            'q' -> G
            'd' -> D
            _   -> N
    depJ dir
    if c == ' ' then tire else return ()
    collisionsTirs  
    avanceTirs       
    collisionsTirs
    collisions   
    scroll            
    collisionsTirs     
    collisions
    affiche


-- Partie impure
faitTour :: Char -> Envi -> IO Envi
faitTour c env = let Etat p = (tour c)  in 
                 let (env', str)=(p env) in
                 do putStrLn str
                    return env'


boucle :: Envi -> IO ()
boucle env = do 
    c <- getChar
    env' <- faitTour c env 
    boucle env'

