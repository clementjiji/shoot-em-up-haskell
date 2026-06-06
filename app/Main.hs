
module Main (main) where

import Gui (lancerJeu)

main :: IO ()
main = lancerJeu


{-module Main (main) where

import Lib
import System.IO

boucleJeu :: Envi -> IO ()
boucleJeu env = do
    let (env', affichage) = runEtat affiche env
    putStrLn "\ESC[2J\ESC[H"
    putStrLn affichage

    case envSt env' of
        Perdu   -> putStrLn "\nBOOM ! VOTRE VAISSEAU EST DETRUIT"
        Gagne   -> putStrLn "\nVICTOIRE !"
        EnCours -> do
            c <- getChar
            if c == 'p'
                then putStrLn "Fin."
                else do
                    let (env'', _) = runEtat (tour c) env'
                    boucleJeu env''

main :: IO ()
main = do
    hSetBuffering stdin NoBuffering
    hSetEcho stdin False

    putStrLn "Z,Q,S,D pour bouger. Espace pour tirer. P pour quitter. Appuyez sur une touche..."
    _ <- getChar

    boucleJeu envi-}