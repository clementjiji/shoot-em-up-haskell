module Gui (lancerJeu) where

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import Lib

-- ============================================================
-- Conversion plateau <-> ecran
-- ============================================================

-- Taille d'une case du plateau, en pixels
tailleCase :: Float
tailleCase = 16

-- Convertit une coord (x,y) du plateau vers (sx,sy) Gloss.
-- Plateau : origine en haut-gauche, y vers le bas.
-- Gloss   : origine au centre, y vers le haut.
versEcran :: Envi -> Integer -> Integer -> (Float, Float)
versEcran env x y =
    let l = fromIntegral (ecrLg (envEcr env))
        h = fromIntegral (ecrHt (envEcr env))
        sx = (fromIntegral x - l/2) * tailleCase
        sy = (h/2 - fromIntegral y) * tailleCase
    in (sx, sy)

-- Affiche un caractere (symbole) a la coord (x,y) du plateau
symbole :: Envi -> Color -> String -> Integer -> Integer -> Picture
symbole env c s x y =
    let (sx, sy) = versEcran env x y
        -- decalage pour centrer le texte dans la case
        -- (origine du text = coin bas-gauche du caractere)
        offX = -tailleCase * 0.3
        offY = -tailleCase * 0.3
    in translate (sx + offX) (sy + offY) $
       scale 0.1 0.1 $ color c $ text s

-- ============================================================
-- 1) RENDER : Envi -> Picture
-- ============================================================
-- ============================================================
-- 1) RENDER : Envi -> Picture
-- ============================================================

-- Dessine le contenu d'une case en reutilisant la fonction `contenu` de Lib
-- (qui gere deja le brouillard, les items, les obstacles, etc.)
dessineCase :: Envi -> Integer -> Integer -> Picture
dessineCase env x y = case contenu (C x y) env of
    JOU        -> symbole env white        "^" x y
    OBS        -> symbole env (greyN 0.7) "O" x y
    TIR        -> symbole env yellow      "|" x y
    SOIN       -> symbole env green        "+" x y
    BOUCLIER   -> symbole env cyan         "@" x y
    MUNITION   -> symbole env orange      "!" x y
    AIMANT     -> symbole env magenta     "A" x y
    BROUILLARD -> symbole env (greyN 0.3) "." x y
    VIDE       -> blank


--Fonction pour dessiner tout le jeu (cases + HUD) pour la séparer du menu
dessineJeu :: Envi -> Picture
dessineJeu env = pictures
    [ -- toutes les cases du plateau (le brouillard, le vaisseau, les obstacles,
      -- les tirs et les items sont dispatches par `contenu`)
      pictures [ dessineCase env x y
               | x <- [0 .. ecrLg (envEcr env) - 1]
               , y <- [0 .. ecrHt (envEcr env) - 1]
               ]

      -- HUD (PV, munitions, score) en bas de la fenetre
    , translate (-220) (hauteurHUD env) $ scale 0.12 0.12 $ color white $
        text ("PV:" ++ show (jPv (envJou env))
              ++ "  Bouclier: " ++ show (jBouclier (envJou env))
              ++ "  Munitions: " ++ show (jMunitions (envJou env))
              ++ "  Score: " ++ show (envScore env))
    ]
  where
    -- position verticale du HUD : juste en dessous du plateau
    hauteurHUD e = -(fromIntegral (ecrHt (envEcr e)) * tailleCase / 2 + 30)

dessine :: Envi -> Picture
dessine env = case envSt env of
    Initial -> pictures 
        [ color white  $ translate (-160) 100 $ scale 0.3 0.3 $ text "SHOOTER HASKELL"
        , color yellow $ translate (-120) 0   $ scale 0.15 0.15 $ text "Appuyez sur 'C' pour jouer"
        , color cyan   $ translate (-180) (-100) $ scale 0.1 0.1 $ text "Z/Q/S/D: Bouger | ESPACE: Tirer"
        ]
        
    EnCours -> dessineJeu env
    
    -- message de fin centre
    Perdu   -> pictures 
        [ dessineJeu env -- Affiche le fond de jeu figé
        , translate (-110) 0 $ scale 0.4 0.4 $ color red $ text "PERDU"
        ]
        

-- ============================================================
-- 2) EVENT : touches clavier
-- ============================================================

-- Reutilise ta fonction `tour` existante via runEtat
appliqueTour :: Char -> Envi -> Envi
appliqueTour c env = fst (runEtat (tour c) env)

reagit :: Event -> Envi -> Envi
reagit (EventKey (Char 'c') Down _ _) env 
    | envSt env == Initial = env { envSt = EnCours }
reagit _ env | envSt env /= EnCours = env  -- partie finie : on ignore les inputs
reagit (EventKey (Char 'z') Down _ _) env = appliqueTour 'z' env
reagit (EventKey (Char 'q') Down _ _) env = appliqueTour 'q' env
reagit (EventKey (Char 's') Down _ _) env = appliqueTour 's' env
reagit (EventKey (Char 'd') Down _ _) env = appliqueTour 'd' env
reagit (EventKey (SpecialKey KeySpace) Down _ _) env = appliqueTour ' ' env
reagit _ env = env

-- ============================================================
-- 3) UPDATE : a chaque tick (avancement automatique du monde)
-- ============================================================

avance :: Float -> Envi -> Envi
avance _ env
    | envSt env /= EnCours = env              -- partie finie : on fige
    | otherwise            = appliqueTour 'n' env  -- 'n' = pas d'input

-- ============================================================
-- 4) Lancement
-- ============================================================

fenetre :: Display
fenetre = InWindow "Shoot'em Up" (largeur, hauteur) (100, 100)
  where
    largeur = round (fromIntegral (ecrLg (envEcr envi)) * tailleCase)
    hauteur = round (fromIntegral (ecrHt (envEcr envi)) * tailleCase) + 80

lancerJeu :: IO ()
lancerJeu = play
    fenetre   -- fenetre
    black     -- couleur de fond
    7        -- ticks par seconde (vitesse du scrolling)
    envi      -- etat initial (defini dans Lib)
    dessine   -- comment dessiner
    reagit    -- reaction aux touches
    avance    -- mise a jour a chaque tick
