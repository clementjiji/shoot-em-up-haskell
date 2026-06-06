import Test.Hspec
import Lib

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
    --ex donne par l'ia
    describe "Preliminaires" $ do
        it "calcule correctement la somme d'une liste" $ do
            somme [1, 2, 3, 4] `shouldBe` 10
            somme [] `shouldBe` 0

        it "verifie si un element respecte une condition (ilExiste)" $ do
            ilExiste even [1, 3, 5] `shouldBe` False
            ilExiste even [1, 2, 5] `shouldBe` True

    --fait par nous
    describe "contenu" $ do
        let env=envi
        it "identifie la case du joueur" $ do
            let envJoueur=env {envJou=(envJou env) {jCoord=C 15 20 }}
            contenu (C 15 20) envJoueur `shouldBe` JOU

        it "identifie une case vide" $ do
            let envVide=env {envJou=(envJou env) {jCoord=C 15 20 }, envScore=0,envObs=[],envItem=[]}
            contenu (C 0 0) envVide `shouldBe` VIDE

    describe "gestion des items" $ do
        let env=envi
        it "soin" $ do
            let envAvant=env{envJou=(envJou env) {jPv=1}}
            let envApres=appliqueItem(Soin (C 0 0)) envAvant
            --verif
            jPv (envJou envApres) `shouldBe` 2

            let envAvant2=env{envJou=(envJou env) {jPv=5}}
            let envApres2=appliqueItem(Soin (C 0 0)) envAvant2
            --verif
            jPv (envJou envApres2) `shouldBe` 5

        it "bouclier s'active" $ do
            let envSansBouclier = env{envJou=(envJou env) {jBouclier=False}}
            let envApres=appliqueItem(Bouclier (C 0 0)) envSansBouclier
            --verif
            jBouclier (envJou envApres) `shouldBe` True


    describe "Detection des obstacles" $ do
        it "detecte collision entre coordonnee et caillou" $ do
            toucheObs (C 10 15) (Caillou (C 10 15)) `shouldBe` True

        it "ignore collision si coordonnees differentes" $ do
            toucheObs (C 10 15) (Caillou (C 10 16)) `shouldBe` False

    describe "PertePVEnv" $ do
        --envi de depart
        let env=envi 
        it "joueur a un bouclier et 3pv" $ do
            let envAvecBouclier = env{envJou=(envJou env) {jBouclier=True, jPv=3}}
            let envApresChoc = pertePVEnv envAvecBouclier
            --verif:
            jBouclier (envJou envApresChoc) `shouldBe` False
            jPv (envJou envApresChoc) `shouldBe` 3
            envSt envApresChoc `shouldBe` EnCours

        it "joueur n'a pas de bouclier et 3pv" $ do
            let envSansBouclier = env{envJou=(envJou env) {jBouclier=False, jPv=3}}
            let envApresChoc = pertePVEnv envSansBouclier
            --verif:
            jPv (envJou envApresChoc) `shouldBe` 2
            envSt envApresChoc `shouldBe` EnCours

        it "joueur n'a pas de bouclier et 1pv" $ do
            let envSansBouclier = env{envJou=(envJou env) {jBouclier=False, jPv=1}}
            let envApresChoc = pertePVEnv envSansBouclier
            --verif
            jPv (envJou envApresChoc) `shouldBe` 0
            envSt envApresChoc `shouldBe` Perdu
    
    describe "Déplacements" $ do
        let env=envi
        it "deplace le joueur a gauche" $ do
            let envAvant = env{envJou=(envJou env) {jCoord=C 5 15}}
            let (envApres, _)=runEtat (depJ G) envAvant
            --verif
            cx (jCoord (envJou envApres)) `shouldBe` 4

    describe "Tire" $ do
        let env=envi
        it "tire si munition" $ do
            let envAvant = env{envJou=(envJou env) {jMunitions=1, jCoord=C 10 10}, envTirs=[]}
            let (envApres,_)=runEtat tire envAvant
            --verif
            jMunitions (envJou envApres) `shouldBe` 0
            length (envTirs envApres) `shouldBe` 1
            envTirs envApres `shouldBe` [Tir (C 10 9)] --tir au dessus du j

        it "rien si pas de munitions" $ do
            let envAvant = env{envJou=(envJou env) {jMunitions=0, jCoord=C 10 10}, envTirs=[]}
            let (envApres,_)=runEtat tire envAvant
            --verif
            jMunitions (envJou envApres) `shouldBe` 0
            length (envTirs envApres) `shouldBe` 0

    describe "Defilement du jeu" $ do
        let env=envi
        it "fait descendre les obstacles existants d'une case" $ do
            let envAvant=env {envObs=[Caillou (C 10 10)]}
            let (envApres,_)=runEtat scroll envAvant
            --verif
            ilExiste (\(Caillou c) -> c == C 10 11) (envObs envApres) `shouldBe` True

    describe "Collision tirs et obstacles" $ do
        let env=envi
        it "un tir detruit un caillou et donne 10 points" $ do
            let envAvant=env {envTirs=[Tir (C 5 5)], envObs=[Caillou (C 5 5)], envScore=0 }
            let (envApres,_)=runEtat collisionsTirs envAvant   
            --verif:
            length (envTirs envApres) `shouldBe` 0 
            length (envObs envApres) `shouldBe` 0 
            envScore envApres `shouldBe` 10      
