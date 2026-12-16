
module Game.Render (drawWorld) where

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game (Key(..))
import qualified Graphics.Gloss.Interface.Pure.Game as GlossGame
import Game.World
import Game.Arena (arenaWidth, arenaHeight, arenaLeft, arenaRight, arenaTop, arenaBottom)
import Game.Background (drawLevelOneBackground)
import Game.BackgroundEffects (drawLevelOneBackgroundEffects)
import Game.Combat.Lasers
import Game.EnemySystem.Lifecycle (enemyDeathAnimationDuration)
import Game.EnemySystem.Types (EnemyKind(..), EnemyMovement(..))
import Game.Items.Types
import Game.Player.Types

drawWorld :: Picture -> Float -> Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> [Picture] -> [Picture] -> [[Picture]] -> [[Picture]] -> [Picture] -> Picture -> Picture -> Picture -> [Picture] -> Float -> Float -> World -> Picture
drawWorld backgroundImage backgroundHeight leftPanelImage rightPanelImage emblemImage fullHeartImage emptyHeartImage hudElixirImage worldElixirImage weaponImage trollTotemImage playerImages bulletImages mobImages attackImages deathImages hudPlayerLabel hudMotivationLabel hudWeaponLabel hudGlyphs viewportWidth viewportHeight world =
    if gameStatus world == MainMenu
        then drawMainMenu emblemImage viewportWidth viewportHeight
        else pictures
        [ drawAnimatedBackground backgroundImage backgroundHeight world
        , drawLasers world
        , drawHazards trollTotemImage world
        , drawProjectiles bulletImages world
        , drawItems worldElixirImage world
        , drawEnemies mobImages attackImages deathImages world
        , drawPlayer playerImages world
        , drawOuterArenaPanels leftPanelImage rightPanelImage viewportWidth viewportHeight
        , drawHudEmblem emblemImage viewportWidth viewportHeight
        , drawArenaFrame
        , drawHUD fullHeartImage emptyHeartImage hudElixirImage weaponImage hudPlayerLabel hudMotivationLabel hudWeaponLabel hudGlyphs viewportWidth viewportHeight world
        , drawEndScreen world
        ]


-- Главное меню: эмблема проекта и тонкая подсказка запуска
drawMainMenu :: Picture -> Float -> Float -> Picture
drawMainMenu emblemImage viewportWidth viewportHeight =
    pictures
        [ color (makeColor 0.035 0.022 0.065 1) $
            rectangleSolid viewportWidth viewportHeight
        , translate 0 75 $
            scale emblemScale emblemScale emblemImage
        , translate (negate (promptWidth / 2)) (-132) $
            color (makeColor 0.78 0.70 0.88 1) $
                scale promptScale promptScale $
                    text prompt
        ]
  where
    prompt = "PRESS ENTER TO PLAY"
    promptScale = 0.18
    promptWidth = fromIntegral (length prompt) * 78 * promptScale
    emblemScale = 4.5

-- hud правой панели: подписи выровнены по общей координате X
drawHUD :: Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> Picture -> [Picture] -> Float -> Float -> World -> Picture
drawHUD fullHeartImage emptyHeartImage elixirImage weaponImage playerLabelImage motivationLabelImage weaponLabelImage glyphImages viewportWidth viewportHeight world =
    pictures
        [ drawHudShelf playerShelfLeft playerShelfRight playerShelfY
        , drawHudShelf motivationShelfLeft motivationShelfRight motivationShelfY
        , drawHudShelf weaponShelfLeft weaponShelfRight weaponShelfY
        , drawHudLabel playerLabelImage healthY (15 + labelShift) (makeColor 0.88 0.16 0.23 1)
        , drawHudLabel motivationLabelImage motivationY (15 + labelShift) (makeColor 0.88 0.82 0.75 1)
        , drawHudLabel weaponLabelImage weaponY (15 + labelShift) (makeColor 0.88 0.82 0.75 1)
        , pictures
            [ translate (heartsStartX + fromIntegral index * heartSpacing) healthY $
                scale 1.5 1.5 (if index < currentHP then fullHeartImage else emptyHeartImage)
            | index <- [0 .. 5 :: Int]
            ]
        , translate motivationIconX motivationY (scale 1.25 1.25 elixirImage)
        , drawGlyphValue (motivationValuesX - valueShiftLeft) (motivationY + motivationValueLift) motivationValue
        , translate weaponIconX (weaponY - weaponIconDrop) (scale 1.5 1.5 weaponImage)
        , drawGlyphValue (weaponValuesX - valueShiftLeft) (weaponY + weaponValueLift) weaponValue
        ]
  where
    rightPanelLeft = arenaRight + 2
    labelX = rightPanelLeft + 50
    labelScale = 40 / 90
    labelHalfWidth = 475 * labelScale / 2
    heartsStartX = rightPanelLeft + 155
    heartSpacing = 27
    verticalShift = (viewportHeight / 2 - 238) / 2
    healthY = 238 - verticalShift
    motivationY = 166 - verticalShift
    weaponY = 94 - verticalShift

    labelShift = labelHalfWidth * 0.25
    commonLabelCenterX = labelX + 52.78 + 15 + labelShift

    motivationShift = (rightPanelLeft + 204 - (labelX + 52.78 + 15)) * 0.25
    motivationIconX = rightPanelLeft + 204 + motivationShift
    motivationValuesX = rightPanelLeft + 238 + motivationShift

    weaponShift = (commonLabelCenterX - (rightPanelLeft + 204)) * 0.15
    weaponIconX = rightPanelLeft + 204 + weaponShift
    weaponValuesX = rightPanelLeft + 238 + weaponShift
    weaponIconDrop = 72 * 0.05

    valueShiftLeft = 5
    motivationValueLift = 3
    weaponValueLift = 2

    motivationValue = show (elixirsCollected world)
    weaponValue = show currentWeaponLevel ++ "/3"
    glyphAdvance = 21.45
    glyphHalfWidth = 55 * 0.39 / 2
    heartsEndX = heartsStartX + 5 * heartSpacing + 19 * 1.5 / 2
    motivationEndX =
        max (motivationIconX + 34.5 * 1.25 / 2)
            (motivationValuesX + fromIntegral (length motivationValue - 1) * glyphAdvance + glyphHalfWidth)
    weaponEndX =
        max (weaponIconX + 25 * 1.5 / 2)
            (weaponValuesX + fromIntegral (length weaponValue - 1) * glyphAdvance + glyphHalfWidth)

    -- Единый зазор 3 px от нижней границы каждого элемента
    shelfGap = 3
    playerShelfY = healthY - (19 * 1.5 / 2 + shelfGap)

    motivationShelfY = motivationY - 34.5 * 1.25 / 2 + 5
    weaponShelfY = weaponY - weaponIconDrop - 25 * 1.5 / 2 + 5

    playerShelfLeft = commonLabelCenterX - labelHalfWidth
    motivationShelfLeft = playerShelfLeft
    weaponShelfLeft = playerShelfLeft
    playerShelfRight = heartsEndX + 3
    motivationShelfRight = playerShelfRight
    weaponShelfRight = playerShelfRight

    currentHP = max 0 (min 6 (playerHP (playerHealth (player world))))
    currentWeaponLevel =
        max 1 (min 3 (weaponLevel (playerWeapon (player world))))

    drawHudLabel image y horizontalShift labelColor =
        translate (labelX + 52.78 + horizontalShift) (y - 4) $
            color labelColor $
                scale labelScale labelScale image

    drawHudShelf x1 x2 y =
        let
            tipLength = 5
            halfThickness = 0.65
            leftBody = min (x1 + tipLength) x2
            rightBody = max (x2 - tipLength) x1
        in
            color (makeColor 0.48 0.47 0.52 0.82) $
                polygon
                    [ (x1, y)
                    , (leftBody, y + halfThickness)
                    , (rightBody, y + halfThickness)
                    , (x2, y)
                    , (rightBody, y - halfThickness)
                    , (leftBody, y - halfThickness)
                    ]

    drawGlyphValue x y value =
        pictures
            [ translate (x + fromIntegral index * glyphAdvance) (y - 4) $
                color (makeColor 0.94 0.83 0.59 1) $
                    scale 0.39 0.39 glyph
            | (index, character) <- zip [0 ..] value
            , Just glyph <- [glyphFor character]
            ]

    glyphFor character =
        lookup character (zip "0123456789/" glyphImages)

-- Фоновый слой целиком пульсирует, исходный пнг и привязанные к нему
-- эффекты проходят через одну и ту же трансформацию.
-- Период удара получен из анализа WAV: 151.43 BPM (0.39623 с).
-- Фаза первого устойчивого максимума onset-envelope: 0.376 с.
drawAnimatedBackground :: Picture -> Float -> World -> Picture
drawAnimatedBackground backgroundImage backgroundHeight world =
    let
        elapsed = levelElapsed world
        beatPeriod = 60 / 151.43
        beatOrigin = 0.376
        beatPosition = (elapsed - beatOrigin) / beatPeriod

        (beatPulse, barPulse) =
            if beatPosition < 0 then
                (0, 0)
            else
                let
                    beatIndex = floor beatPosition :: Int
                    beatPhase = beatPosition - fromIntegral beatIndex
                    pulse = exp (negate (18 * beatPhase))
                    strongBeat = if beatIndex `mod` 4 == 0 then pulse else 0
                in
                    (pulse, strongBeat)

        breathing = sin (2 * pi * elapsed / 7.5)
        scaleAmount =
            1
                + 0.0012 * breathing
                + 0.0018 * beatPulse
                + 0.0015 * barPulse

        backgroundLayer =
            pictures
                [ drawLevelOneBackground
                    backgroundImage
                    backgroundHeight
                    (backgroundOffset world)
                , drawLevelOneBackgroundEffects
                    backgroundHeight
                    (backgroundOffset world)
                    elapsed
                ]
    in
        scale scaleAmount scaleAmount backgroundLayer

-- Все активные магические источники.
drawHazards :: Picture -> World -> Picture
drawHazards trollTotemImage world =
    pictures
        [ drawHazard trollTotemImage hazard
        | hazard <- activeHazards world
        ]

-- Тотем — только PNG. Появляется из микроскопического размера,
-- плавно вырастая до полного; при Despawn так же плавно сжимается.
drawHazard :: Picture -> Hazard -> Picture
drawHazard trollTotemImage hazard =
    let
        appearanceProgress =
            min 1 (max 0 (hazardAge hazard / 0.9))

        appearanceEased =
            appearanceProgress * appearanceProgress
                * (3 - 2 * appearanceProgress)

        despawnProgress =
            case hazardDespawnElapsed hazard of
                Nothing -> 0
                Just value -> min 1 (max 0 (value / 0.7))

        despawnEased =
            despawnProgress * despawnProgress
                * (3 - 2 * despawnProgress)

        appearanceScale = 0.02 + 0.98 * appearanceEased
        despawnScale = 1 - 0.98 * despawnEased
        finalScale = appearanceScale * despawnScale
        alpha = appearanceEased * (1 - despawnEased)
    in
        translate (hazardX hazard) (hazardY hazard) $
            color (withAlpha alpha white) $
                scale finalScale finalScale trollTotemImage

-- Игрок
drawPlayer :: [Picture] -> World -> Picture
drawPlayer playerFrames world =
    let
        position = playerPosition (player world)
        health = playerHealth (player world)
        keys = pressedKeys world
        elapsed = levelElapsed world
        leftHeld =
            GlossGame.Char 'a' `elem` keys
                || GlossGame.Char 'ф' `elem` keys
        rightHeld =
            GlossGame.Char 'd' `elem` keys
                || GlossGame.Char 'в' `elem` keys
        -- Наклоняем спрайт только при однозначном горизонтальном движении.
        -- Одновременное нажатие влево и вправо означает нейтральную позу.
        movingLeft = gameStatus world == Playing && leftHeld && not rightHeld
        movingRight = gameStatus world == Playing && rightHeld && not leftHeld
        shooting = GlossGame.Char '/' `elem` keys

        -- Цикл живости из четырёх кадров работает и в покое,
        -- и при стрельбе на месте; скорость анимации увеличена на 10%.
        -- Поворотные позы имеют приоритет только при однозначном движении.
        frameIndex
            | movingLeft = 6
            | movingRight = 7
            | gameStatus world /= Playing = 0
            | otherwise =
                (floor (elapsed / 0.081) :: Int) `mod` 4

        selectedFrame =
            case drop frameIndex playerFrames of
                frame : _ -> frame
                [] -> blank

        invulnerability = playerInvulnerability health
        -- Во время неуязвимости мигание вдвое быстрее прежнего.
        -- Маркер хитбокса синхронно исчезает и появляется вместе со спрайтом.
        blinkVisible =
            invulnerability <= 0
                || even (floor (invulnerability * 20) :: Int)
        sprite = if blinkVisible then selectedFrame else blank

        -- Физический радиус столкновения: 3.5.
        -- Белая заливка занимает около 81% площади хитбокса;
        -- контур яркий бирюзовый, с тёмной подложкой для контраста.
        hitboxMarker =
            if blinkVisible then
                pictures
                    [ color (makeColor 0.12 0.92 1 0.16) $
                        circleSolid 4.8
                    , color (makeColor 0.025 0.035 0.075 1) $
                        thickCircle 3.75 2
                    , color (makeColor 0.12 0.95 1 1) $
                        thickCircle 3.5 1.25
                    , color white $
                        circleSolid 3.15
                    ]
            else
                blank
    in
        translate (playerX position) (playerY position) $
            pictures [sprite, hitboxMarker]

-- Снаряды: все летящие пули используют собственные статичные PNG.
drawProjectiles :: [Picture] -> World -> Picture
drawProjectiles bulletImages world =
    pictures
        [ translate (projectileX projectile) (projectileY projectile)
            (scale factor factor (imageFor projectile))
        | projectile <- projectiles world
        , let factor = bulletScale (projectileSize projectile)
        ]
  where
    imageFor projectile =
        case projectileSkin projectile of
            CharacterBullet -> safePicture 0
            GreenBullet -> safePicture 1
            PurpleBullet -> safePicture 2
            OrangeBullet -> safePicture 3
            YellowBullet -> safePicture 4
            RedBullet -> safePicture 5

    safePicture index =
        case drop index bulletImages of
            picture : _ -> picture
            [] -> blank

    bulletScale size =
        case size of
            Small -> 0.46
            MediumSmall -> 0.72
            Medium -> 1.08
            Large -> 2.25

-- Предметы на арене
drawItems :: Picture -> World -> Picture
drawItems elixirImage world =
    pictures (map drawItem (droppedItems world))
  where
    drawItem item =
        let
            bob = sin (itemAge item * 4) * 3
        in
            translate (itemX item) (itemY item + bob) $
                case itemKind item of
                    Elixir -> elixirImage

-- Все активные лазеры
drawLasers :: World -> Picture
drawLasers world =
    pictures (map drawLaser (lasers world))

drawLaser :: Laser -> Picture
drawLaser laser
    | not (laserIsAlive laser) = blank

    | laserIsWarning laser =
        drawBeam
            (activeLaserLength laser)
            2
            0.35

    | laserIsGrowing laser =
        drawBeam
            (currentLaserLength laser)
            (currentLaserVisualWidth laser)
            0.85

    | laserIsActive laser =
        pictures
            [ drawBeam
                (currentLaserLength laser)
                (currentLaserVisualWidth laser * 2)
                0.3

            , drawBeam
                (currentLaserLength laser)
                (currentLaserVisualWidth laser)
                1
            ]

    | laserIsFading laser =
        drawBeam
            (currentLaserLength laser)
            (currentLaserVisualWidth laser)
            (currentLaserAlpha laser)

    | otherwise = blank

    where
        angle = currentLaserAngle laser

        drawBeam beamLength beamWidth alpha =
            translate
                (activeLaserX laser)
                (activeLaserY laser)
                $ rotate (-angle * 180 / pi)
                $ translate (beamLength / 2) 0
                $ color
                    (withAlpha alpha (activeLaserColor laser))
                $ rectangleSolid beamLength beamWidth

-- Все противники используют финальные PNG-спрайты.
drawEnemies :: [[Picture]] -> [[Picture]] -> [Picture] -> World -> Picture
drawEnemies mobImages attackImages deathImages world =
    pictures
        [ drawEnemy (levelElapsed world) mobImages attackImages deathImages enemy
        | enemy <- enemies world
        ]

drawEnemy :: Float -> [[Picture]] -> [[Picture]] -> [Picture] -> Enemy -> Picture
drawEnemy elapsed mobImages attackImages deathImages enemy
    | enemyHP enemy > 0 && isFirebirdScheduled (enemyMovement enemy) = blank
    | enemyHP enemy <= 0 = drawDeath
    | otherwise =
        translate (enemyX enemy) (enemyY enemy) $
            pictures
                [ sprite
                , drawAttackEffect attackFrames spriteHeight enemy
                ]
  where
    (frames, spriteHeight) = enemySpriteSet (enemyKind enemy)
    frameIndex =
        if null frames then 0
        else mod (floor (elapsed * 8)) (length frames)

    spriteScale =
        case enemyKind enemy of
            Firebird -> 0.75
            Kikimora -> 1
            Leshachok -> 1.5
            Domovoy -> 1.75
            Upyr -> 1

    sprite = scale spriteScale spriteScale (safePicture frames frameIndex)
    attackFrames = safeList attackImages (attackImageIndex (enemyKind enemy))

    -- Анимация атаки
    drawAttackEffect framesHeight enemyHeight currentEnemy =
        let
            remaining = enemyAttackAnimationTimer currentEnemy
            duration =
                if enemyKind currentEnemy == Firebird
                    then 0.15
                    else 0.30
        in
            if enemyHP currentEnemy <= 0 || remaining <= 0 || null framesHeight
                then blank
                else
                    let
                        elapsed = duration - min duration remaining
                        index =
                            min 5
                                (max 0 (floor (elapsed * 6 / duration)))
                        effectSize = enemyHeight * 1.125
                        factor = effectSize / 24
                    in
                        scale factor factor (safePicture framesHeight index)

    attackImageIndex kind =
        case kind of
            Leshachok -> 0
            Kikimora -> 1
            Firebird -> 2
            Domovoy -> 3
            Upyr -> 4

    drawDeath =
        let
            progress =
                max 0 (min 1
                    (1 - enemyDeathTimer enemy / enemyDeathAnimationDuration))
            frameIndex = min 14 (floor (progress * 15))
        in
            translate (enemyX enemy) (enemyY enemy) $
                safePicture deathImages frameIndex

    enemySpriteSet kind =
        case kind of
            Firebird -> (safeList mobImages 0, 50)
            Kikimora -> (safeList mobImages 1, 70)
            Leshachok -> (safeList mobImages 2, 80)
            Domovoy -> (safeList mobImages 3, 90)
            Upyr -> (safeList mobImages 4, 55)

    safeList values index =
        case drop index values of
            value : _ -> value
            [] -> []

    safePicture values index =
        case drop index values of
            picture : _ -> picture
            [] -> blank

isFirebirdScheduled :: EnemyMovement -> Bool
isFirebirdScheduled (FirebirdScheduled _ _) = True
isFirebirdScheduled _ = False

-- Экран победы или поражения
drawEndScreen :: World -> Picture
drawEndScreen world =
    case gameStatus world of
        MainMenu -> blank
        Playing -> blank

        Victory ->
            pictures
                [ color (makeColor 0 0 0 0.85) $
                    rectangleSolid 600 700

                , translate (-115) 35 $
                    color (makeColor 1 0.85 0.3 1) $
                        scale 0.4 0.4 $
                            text "VICTORY"

                , translate (-105) (-35) $
                    color white $
                        scale 0.16 0.16 $
                            text "ENEMIES DEFEATED"

                , translate (-95) (-100) $
                    color white $
                        scale 0.15 0.15 $
                            text "PRESS R TO RESTART"
                ]

        GameOver ->
            pictures
                [ color (makeColor 0 0 0 0.85) $
                    rectangleSolid arenaWidth arenaHeight

                , translate (-145) 35 $
                    color (makeColor 1 0.2 0.2 1) $
                        scale 0.4 0.4 $
                            text "GAME OVER"

                , translate (-110) (-35) $
                    color white $
                        scale 0.16 0.16 $
                            text "YOU WERE DEFEATED"

                , translate (-95) (-100) $
                    color white $
                        scale 0.15 0.15 $
                            text "PRESS R TO RESTART"
                ]

-- Боковые панели: статические PNG, загружаются один раз при старте.
drawOuterArenaPanels :: Picture -> Picture -> Float -> Float -> Picture
drawOuterArenaPanels leftPanelImage rightPanelImage viewportWidth viewportHeight =
    pictures [leftPanel, rightPanel, topPanel, bottomPanel]
    where
        frameThickness = 4
        halfThickness = frameThickness / 2
        frameLeft = arenaLeft - halfThickness
        frameRight = arenaRight + halfThickness
        frameTop = arenaTop + halfThickness
        frameBottom = arenaBottom - halfThickness
        viewportLeft = negate (viewportWidth / 2)
        viewportRight = viewportWidth / 2
        viewportTop = viewportHeight / 2
        viewportBottom = negate (viewportHeight / 2)
        leftWidth = max 0 (frameLeft - viewportLeft)
        rightWidth = max 0 (viewportRight - frameRight)
        topHeight = max 0 (viewportTop - frameTop)
        bottomHeight = max 0 (frameBottom - viewportBottom)
        purple = makeColor 0.102 0.071 0.157 1
        leftPanel = translate (viewportLeft + leftWidth / 2) 0 leftPanelImage
        rightPanel = translate (frameRight + rightWidth / 2) 0 rightPanelImage
        topPanel = translate 0 (frameTop + topHeight / 2)
            $ color purple $ rectangleSolid (frameRight - frameLeft) topHeight
        bottomPanel = translate 0 (viewportBottom + bottomHeight / 2)
            $ color purple $ rectangleSolid (frameRight - frameLeft) bottomHeight

-- Эмблема SLAVIC PROJECT: отдельный PNG в нижней части правой панели.
-- Отрисовывается независимо от HUD, не меняя координаты его элементов.
drawHudEmblem :: Picture -> Float -> Float -> Picture
drawHudEmblem emblemImage viewportWidth viewportHeight =
    translate emblemX emblemY $
        scale 3 3 emblemImage
  where
    -- Крупная эмблема в нижнем правом углу правой панели.
    -- Отступ от правого и нижнего края — около 10 логических пикселей.
    emblemX = viewportWidth / 2 - 160
    emblemY = negate (viewportHeight / 2) + 160

-- Простая непрерывная коричнево-золотистая рамка арены.
drawArenaFrame :: Picture
drawArenaFrame =
    let
        thickness = 4
        innerThickness = 2

        left = arenaLeft - thickness / 2
        right = arenaRight + thickness / 2
        top = arenaTop + thickness / 2
        bottom = arenaBottom - thickness / 2

        frameWidth = arenaWidth + thickness
        frameHeight = arenaHeight + thickness

        horizontalBars y =
            translate 0 y $
                rectangleSolid frameWidth thickness

        verticalBars x =
            translate x 0 $
                rectangleSolid thickness frameHeight

        frame =
            pictures
                [ horizontalBars top
                , horizontalBars bottom
                , verticalBars left
                , verticalBars right
                ]

        gold =
            pictures
                [ translate 0 top $
                    rectangleSolid frameWidth innerThickness
                , translate 0 bottom $
                    rectangleSolid frameWidth innerThickness
                , translate left 0 $
                    rectangleSolid innerThickness frameHeight
                , translate right 0 $
                    rectangleSolid innerThickness frameHeight
                ]

    in
        pictures
            [ color (makeColor 0.34 0.19 0.08 1) frame
            , color (makeColor 0.78 0.55 0.25 1) gold
            ]