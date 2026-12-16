{-# LANGUAGE CPP #-}

module Main (main) where

import Graphics.Gloss
import Graphics.Gloss.Juicy (fromDynamicImage)
import Codec.Picture (DynamicImage(..), readImage, dynamicMap, imageWidth, imageHeight, convertRGBA8, generateImage, pixelAt)
import Data.Maybe (fromMaybe)
import Game.Arena (arenaWidth)
import Graphics.Gloss.Interface.IO.Game
import Graphics.Gloss.Interface.Environment (getScreenSize)
import System.Random (newStdGen)
import Data.IORef
import Data.Time.Clock
import System.Exit (exitSuccess)
import Text.Printf (printf)

import Game.Render
import Game.Initialization (initialWorld)
import Game.Input
import Game.Update
import Game.World (World(..), GameStatus(..))

#ifdef AUDIO
import Game.Audio (initializeAudio, playSoundEvents, startLevelOneMusic)
#endif

-- Загружает пнг боковой панели и масштабирует его под область экрана
loadPanelImage :: FilePath -> Float -> Float -> IO Picture
loadPanelImage path targetWidth targetHeight = do
    loadedImage <- readImage path
    pure $
        case loadedImage of
            Left _ -> blank
            Right dynamicImage ->
                let sourceWidth = fromIntegral (dynamicMap imageWidth dynamicImage)
                    sourceHeight = fromIntegral (dynamicMap imageHeight dynamicImage)
                    imagePicture = fromMaybe blank (fromDynamicImage dynamicImage)
                in if sourceWidth <= 0 || sourceHeight <= 0
                    then blank
                    else scale (targetWidth / sourceWidth) (targetHeight / sourceHeight) imagePicture

-- Загружает пнг значок с логотипом игры с сохранением пропорций
loadIconImage :: FilePath -> Float -> IO Picture
loadIconImage path targetHeight = do
    loadedImage <- readImage path
    pure $
        case loadedImage of
            Left _ -> blank
            Right dynamicImage ->
                let sourceWidth = fromIntegral (dynamicMap imageWidth dynamicImage)
                    sourceHeight = fromIntegral (dynamicMap imageHeight dynamicImage)
                    imagePicture = fromMaybe blank (fromDynamicImage dynamicImage)
                    imageScale = targetHeight / sourceHeight
                in if sourceWidth <= 0 || sourceHeight <= 0
                    then blank
                    else scale imageScale imageScale imagePicture



-- Загружает последовательность пнг кадров с общей высотой.
loadNumberedImages :: (Int -> FilePath) -> [Int] -> Float -> IO [Picture]
loadNumberedImages pathFor indices targetHeight =
    mapM (\index -> loadIconImage (pathFor index) targetHeight) indices

-- Загружает пнг атлас hud и вырезает из него подписи и отдельные символы.
loadHudTypography :: IO (Picture, Picture, Picture, [Picture])
loadHudTypography = do
    loadedAtlas <- readImage "assets/ui/hudTypography.png"
    pure $
        case loadedAtlas of
            Left _ -> (blank, blank, blank, replicate 11 blank)
            Right dynamicImage ->
                let
                    atlas = convertRGBA8 dynamicImage
                    crop x y width height =
                        let
                            cropped =
                                generateImage
                                    (\px py -> pixelAt atlas (x + px) (y + py))
                                    width
                                    height
                        in
                            fromMaybe blank (fromDynamicImage (ImageRGBA8 cropped))
                in
                    ( crop 0 0 475 90
                    , crop 0 90 475 90
                    , crop 0 180 475 90
                    , [ crop (index * 55) 270 55 75
                      | index <- [0 .. 10 :: Int]
                      ]
                    )

main :: IO ()
main = do
    generator <- newStdGen
    loadedBackground <- readImage "assets/backgroundsLevel1/level1.png"
    let (backgroundImage, backgroundHeight) =
            case loadedBackground of
                Left _ -> (blank, 0)
                Right dynamicImage ->
                    let imageWidthPixels = fromIntegral (dynamicMap imageWidth dynamicImage)
                        imageHeightPixels = fromIntegral (dynamicMap imageHeight dynamicImage)
                        imageScale = arenaWidth / imageWidthPixels
                        imagePicture = fromMaybe blank (fromDynamicImage dynamicImage)
                    in (scale imageScale imageScale imagePicture,
                        imageHeightPixels * imageScale)
    (screenWidth, screenHeight) <- getScreenSize

    let viewportScale = fromIntegral screenHeight / 720
        viewportWidth = fromIntegral screenWidth / viewportScale
        viewportHeight = fromIntegral screenHeight / viewportScale
        sidePanelWidth = max 0 ((viewportWidth - (arenaWidth + 4)) / 2)

    leftPanelImage <- loadPanelImage "assets/ui/level1Left.png" sidePanelWidth viewportHeight
    rightPanelImage <- loadPanelImage "assets/ui/level1Right.png" sidePanelWidth viewportHeight
    emblemImage <- loadIconImage "assets/ui/Emblem.png" 80
    fullHeartImage <- loadIconImage "assets/ui/Elements_001.png" 19
    emptyHeartImage <- loadIconImage "assets/ui/Elements_002.png" 19
    worldElixirImage <- loadIconImage "assets/ui/vodka.png" 42
    hudElixirImage <- loadIconImage "assets/ui/Elements_004.png" 34.5
    weaponImage <- loadIconImage "assets/ui/Elements_005.png" 25
    trollTotemImage <- loadIconImage "assets/sprites/lasers/troll-laser.png" 58

    playerImages <- mapM
        (\index ->
            loadIconImage
                (printf "assets/sprites/character/characterlevel1_%03d.png" index)
                62.5
        )
        [1 .. 8 :: Int]

    bulletImages <- mapM
        (\path -> loadIconImage path 24)
        [ "assets/sprites/bullets/bullet_character.png"
        , "assets/sprites/bullets/bullet_green.png"
        , "assets/sprites/bullets/bullet_purple.png"
        , "assets/sprites/bullets/bullet_orange.png"
        , "assets/sprites/bullets/bullet_yellow.png"
        , "assets/sprites/bullets/bullet_red.png"
        ]

    -- Финальные спрайты пяти мобов первого уровня
    -- Все кадры одного крипа нормализуются к одинаковой высоте
    firebirdImages <- loadNumberedImages
        (\index -> printf "assets/sprites/mobs/mobs_%03d.png" index)
        [1 .. 4 :: Int]
        45
    kikimoraImages <- loadNumberedImages
        (\index -> printf "assets/sprites/mobs/mobs_%03d.png" index)
        [5 .. 8 :: Int]
        45
    leshachokImages <- loadNumberedImages
        (\index -> printf "assets/sprites/mobs/mobs_%03d.png" index)
        [9 :: Int]
        31.5
    domovoyImages <- loadNumberedImages
        (\index -> printf "assets/sprites/mobs/mobs_%03d.png" index)
        [10 :: Int]
        36
    upyrImages <- loadNumberedImages
        (\index -> printf "assets/sprites/mobs/mobs_%03d.png" index)
        [11 .. 14 :: Int]
        58
    let mobImages =
            [ firebirdImages
            , kikimoraImages
            , leshachokImages
            , domovoyImages
            , upyrImages
            ]

    -- Шесть кадров анимации атак для каждого цвета снарядов мобов
    greenAttackImages <- loadNumberedImages
        (\index -> printf "assets/sprites/animation/attack_green_%03d.png" index)
        [1 .. 6 :: Int]
        24
    purpleAttackImages <- loadNumberedImages
        (\index -> printf "assets/sprites/animation/attack_purple_%03d.png" index)
        [1 .. 6 :: Int]
        24
    orangeAttackImages <- loadNumberedImages
        (\index -> printf "assets/sprites/animation/attack_orange_%03d.png" index)
        [1 .. 6 :: Int]
        24
    yellowAttackImages <- loadNumberedImages
        (\index -> printf "assets/sprites/animation/attack_yellow_%03d.png" index)
        [1 .. 6 :: Int]
        24
    redAttackImages <- loadNumberedImages
        (\index -> printf "assets/sprites/animation/attack_red_%03d.png" index)
        [1 .. 6 :: Int]
        24
    let attackImages =
            [ greenAttackImages
            , purpleAttackImages
            , orangeAttackImages
            , yellowAttackImages
            , redAttackImages
            ]

    -- Общая 15-кадровая анимация уничтожения моба
    deathImages <- loadNumberedImages
        (\index -> printf "assets/sprites/animation/death_%03d.png" index)
        [1 .. 15 :: Int]
        100

    (hudPlayerLabel, hudMotivationLabel, hudWeaponLabel, hudGlyphs) <- loadHudTypography

#ifdef AUDIO
    audioManager <- initializeAudio
#endif

    lastFrame <- newIORef Nothing
    fpsValue <- newIORef (0 :: Float)

    playIO
        FullScreen
        (makeColor 0.055 0.035 0.09 1)
        144
        (initialWorld generator)

        (\world -> do
            now <- getCurrentTime
            previous <- readIORef lastFrame
            oldFPS <- readIORef fpsValue

            case previous of
                Nothing -> return ()
                Just previousTime -> do
                    let elapsed =
                            realToFrac (diffUTCTime now previousTime)
                        instantFPS =
                            if elapsed <= 0 then oldFPS
                            else 1 / elapsed
                        newFPS =
                            if oldFPS == 0 then instantFPS
                            else oldFPS * 0.8 + instantFPS * 0.2

                    writeIORef fpsValue newFPS

            writeIORef lastFrame (Just now)

            currentFPS <- readIORef fpsValue
            return $ scale viewportScale viewportScale $ pictures
                [ drawWorld backgroundImage backgroundHeight leftPanelImage rightPanelImage emblemImage fullHeartImage emptyHeartImage hudElixirImage worldElixirImage weaponImage trollTotemImage playerImages bulletImages mobImages attackImages deathImages hudPlayerLabel hudMotivationLabel hudWeaponLabel hudGlyphs viewportWidth viewportHeight world
                , translate (viewportWidth / 2 - 72) (negate (viewportHeight / 2) + 12) $
                    color (makeColor 0.94 0.91 0.84 0.82) $
                        scale 0.12 0.12 $
                            text (printf "%.2ffps" currentFPS)
                ]
        )

        (\event world ->
            case event of
                EventKey (SpecialKey KeyEsc) Down _ _ ->
                    exitSuccess

                EventKey (SpecialKey KeyEnter) Down _ _
                    | gameStatus world == MainMenu -> do
#ifdef AUDIO
                        startLevelOneMusic audioManager
#endif
                        return world
                            { gameStatus = Playing
                            , pressedKeys = []
                            }

                _ ->
                    return (handleInput event world)
        )

        (\dt world -> do
            let updatedWorld = updateWorld dt world
#ifdef AUDIO
            playSoundEvents audioManager (soundEvents updatedWorld)
#endif
            return $ updatedWorld { soundEvents = [] }
        )
