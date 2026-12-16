module Game.Audio
    ( AudioManager
    , initializeAudio
    , playSoundEvents
    , startLevelOneMusic
    ) where

import Control.Exception (SomeException, try)
import qualified SDL
import qualified SDL.Mixer as Mix

import Game.World (SoundEvent(..))

-- Загруженные звуковые эффекты и фоновая музыка первого уровня.
data AudioManager = AudioManager
    { playerShotSound :: Maybe Mix.Chunk
    , enemyAttackSound :: Maybe Mix.Chunk
    , enemyDeathSound :: Maybe Mix.Chunk
    , vodkaPickupSound :: Maybe Mix.Chunk
    , levelOneMusic :: Maybe Mix.Chunk
    }

-- Инициализируем SDL2_mixer и загружаем аудиофайлы.
-- Ошибка загрузки музыки не отключает звуковые эффекты.
initializeAudio :: IO (Maybe AudioManager)
initializeAudio = do
    result <- try initializeAudioResources
        :: IO (Either SomeException AudioManager)

    case result of
        Left problem -> do
            putStrLn ("Звук отключён: " ++ show problem)
            pure Nothing
        Right manager ->
            pure (Just manager)

initializeAudioResources :: IO AudioManager
initializeAudioResources = do
    SDL.initialize [SDL.InitAudio]
    Mix.initialize [Mix.InitMP3]
    Mix.openAudio
        (Mix.Audio 44100 Mix.FormatS16_Sys Mix.Stereo)
        2048
    Mix.setChannels 32
    -- Канал 0 закрепляем за музыкой, чтобы SFX не прерывали её.
    _ <- Mix.reserveChannels 1

    -- Фиксированные настройки звука (пока нет отдельных настроек)
    playerShot <- loadSound "assets/sfx/player_shoot.mp3" 4
    enemyAttack <- loadSound "assets/sfx/enemy_attack.mp3" 4
    enemyDeath <- loadSound "assets/sfx/enemy_death.mp3" 4
    vodkaPickup <- loadSound "assets/sfx/vodka_pickup.mp3" 30

    -- Фиксированная настройка музыки
    backgroundMusic <- loadMusic "assets/music/level1.wav" 7

    pure AudioManager
        { playerShotSound = playerShot
        , enemyAttackSound = enemyAttack
        , enemyDeathSound = enemyDeath
        , vodkaPickupSound = vodkaPickup
        , levelOneMusic = backgroundMusic
        }

-- Громкость SDL_mixer задаётся от 0 (без звука) до 128 (максимум).
-- Если отдельный файл не загрузился, остальные эффекты продолжают работать.
loadSound :: FilePath -> Mix.Volume -> IO (Maybe Mix.Chunk)
loadSound path volume = do
    result <- try (Mix.load path)
        :: IO (Either SomeException Mix.Chunk)

    case result of
        Left problem -> do
            putStrLn ("Не удалось загрузить звук " ++ path ++ ": " ++ show problem)
            pure Nothing
        Right chunk -> do
            Mix.setVolume volume chunk
            pure (Just chunk)

-- Загружаем музыку заранее, но не запускаем ее до нажатия Enter.
loadMusic :: FilePath -> Mix.Volume -> IO (Maybe Mix.Chunk)
loadMusic path volume = do
    loadResult <- try (Mix.load path)
        :: IO (Either SomeException Mix.Chunk)

    case loadResult of
        Left problem -> do
            putStrLn ("Не удалось загрузить музыку " ++ path ++ ": " ++ show problem)
            pure Nothing
        Right music -> do
            Mix.setVolume volume music
            pure (Just music)

-- Музыка запускается только при переходе из главного меню в игру.
startLevelOneMusic :: Maybe AudioManager -> IO ()
startLevelOneMusic Nothing = pure ()
startLevelOneMusic (Just manager) =
    case levelOneMusic manager of
        Nothing -> pure ()
        Just music -> do
            _ <- Mix.playOn 0 Mix.Forever music
            pure ()

playSoundEvents :: Maybe AudioManager -> [SoundEvent] -> IO ()
playSoundEvents Nothing _ = pure ()
playSoundEvents (Just manager) events =
    mapM_ (playEvent manager) events

playEvent :: AudioManager -> SoundEvent -> IO ()
playEvent manager event =
    case event of
        PlayerShotSound ->
            playMaybe (playerShotSound manager)
        EnemyAttackSound ->
            playMaybe (enemyAttackSound manager)
        EnemyDeathSound ->
            playMaybe (enemyDeathSound manager)
        VodkaPickupSound ->
            playMaybe (vodkaPickupSound manager)

playMaybe :: Maybe Mix.Chunk -> IO ()
playMaybe = maybe (pure ()) Mix.play
