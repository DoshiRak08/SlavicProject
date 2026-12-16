module Game.BackgroundEffects
    ( drawLevelOneBackgroundEffects
    ) where

import Graphics.Gloss hiding (Point)
import Game.Arena (arenaWidth, arenaHeight)

-- Все координаты ниже заданы в пикселях оригинала 948x8103. Все было измерено с помощью приложухи GIMP.
type PixelPoint = (Float, Float)

drawLevelOneBackgroundEffects :: Float -> Float -> Float -> Picture
drawLevelOneBackgroundEffects imageHeight scrollOffset elapsed =
    pictures
        [ villageEffects
        , forestAtmosphere
        , transitionLights
        , existingEyeGlows
        , witchClearingEffects
        ]
  where
    sourceWidth = 948
    pixelsToWorld = arenaWidth / sourceWidth

    -- пнг имеет начало координат в левом верхнем углу:
    -- X растёт вправо, Y растёт вниз.
    screenPoint :: PixelPoint -> (Float, Float)
    screenPoint (px, py) =
        ( (px - sourceWidth / 2) * pixelsToWorld
        , -arenaHeight / 2 + imageHeight
            - py * pixelsToWorld - scrollOffset
        )

    -- Не передаём рендереру эффекты, находящиеся далеко за пределами видимой арены. Координаты привязаны ко всему длинному пнг, поэтому без отсечения одновременно рисовались эффекты всех зон.
    place :: PixelPoint -> Picture -> Picture
    place p pic =
        let
            (x, y) = screenPoint p
            visibilityMargin = 100
        in
            if y < negate (arenaHeight / 2) - visibilityMargin
                || y > arenaHeight / 2 + visibilityMargin
                then blank
                else translate x y pic

    -- Дымовые частицы рождаются непосредственно в точках выхода труб.
    chimneySmoke :: PixelPoint -> Float -> Picture
    chimneySmoke origin phase =
        pictures
            [ puff 0.0 0.0 0.52 13
            , puff 0.35 3.0 0.48 16
            , puff 0.8 6.0 0.40 19
            , puff 1.3 9.0 0.34 22
            , puff 1.9 12.0 0.27 25
            , puff 2.6 15.0 0.19 28
            , puff 3.3 18.0 0.12 31
            ]
      where
        puff delay drift alpha radius =
            let cycleLength = 3.8
                t = elapsed * 0.72 + phase + delay
                cycleT = t - fromIntegral (floor (t / cycleLength) :: Int) * cycleLength
                rise = cycleT * 17.0
                fade = max 0 (1 - cycleT / cycleLength)
                sway = sin (t * 1.15) * drift
                puffSize = radius * (0.72 + cycleT * 0.22)
            in place (fst origin + sway, snd origin - rise) $
                pictures
                    [ color (makeColor 0.42 0.44 0.47 (alpha * fade * 0.34)) $
                        circleSolid (puffSize * pixelsToWorld * 1.55)
                    , color (makeColor 0.55 0.57 0.60 (alpha * fade)) $
                        circleSolid (puffSize * pixelsToWorld)
                    ]

    villageEffects =
        pictures
            [ chimneySmoke (51.3, 7428.1) 0.2
            , chimneySmoke (877.0, 7014.6) 1.8
            , chimneySmoke (560.1, 42.6) 2.7
            , beeSwarm (708.1, (7568.7 + 7682.2) / 2) 0.2
            , beeSwarm (710.8, (7064.6 + 7180.0) / 2) 1.6
            , beeSwarm (891.9, (7343.0 + 7448.4) / 2) 3.0
            , beeSwarm (50.0, (7736.2 + 7882.2) / 2) 4.2
            , beeSwarm (223.0, 6591.7) 0.3
            , beeSwarm (289.2, 6595.7) 2.1
            , beeSwarm (260.8, 6657.9) 3.8
            ]

    beeSwarm :: PixelPoint -> Float -> Picture
    beeSwarm (x, y) phase =
        pictures
            [ bee (x + sin (t * 1.05) * 27.0) (y + cos (t * 1.4) * 17.0) 0.2
            , bee (x + sin (t * 0.82 + 2.1) * 34.0) (y + cos (t * 1.2 + 1.4) * 22.0) 1.8
            , bee (x + sin (t * 1.3 + 4.0) * 21.0) (y + cos (t * 1.05 + 2.7) * 14.0) 3.4
            ]
      where
        t = elapsed * 0.72 + phase

    bee :: Float -> Float -> Float -> Picture
    bee x y phase =
        let wingBeat = abs (sin (elapsed * 19 + phase))
        in place (x, y) $
            pictures
                [ color (makeColor 1 0.92 0.62 (0.34 + wingBeat * 0.42)) $
                    translate 0 (5.0 + wingBeat * 2.0) $
                        scale 1.5 (0.75 + wingBeat * 0.55) $
                            circleSolid (5.0 * pixelsToWorld)
                , color (makeColor 0.12 0.085 0.025 1) $
                    scale (5.0 * pixelsToWorld) (2.8 * pixelsToWorld) $
                        circleSolid 1
                , color (makeColor 1 0.68 0.08 1) $
                    translate (-2.0 * pixelsToWorld) 0 $
                        circleSolid (3.4 * pixelsToWorld)
                , color (makeColor 1 0.96 0.72 0.9) $
                    translate (4.0 * pixelsToWorld) 0 $
                        circleSolid (1.3 * pixelsToWorld)
                ]

    forestAtmosphere =
        pictures
            [ fogBand 0 4200 0.018
            , fogBand 1 4850 0.022
            , fogBand 2 5550 0.018
            , forestMote (250, 4200) 0.4
            , forestMote (700, 4650) 2.0
            , forestMote (180, 5200) 3.1
            , forestMote (760, 5700) 4.2
            , forestMote (470, 6100) 5.1
            ]
      where
        fogBand phase y alpha =
            let drift = sin (elapsed * 0.12 + fromIntegral phase) * 8
                pulse = 0.65 + 0.35 * sin (elapsed * 0.28 + fromIntegral phase)
            in place (474 + drift, fromIntegral y) $
                color (makeColor 0.58 0.68 0.72 (alpha * pulse)) $
                    scale 58 3.0 $ circleSolid 1

    forestMote :: PixelPoint -> Float -> Picture
    forestMote (x, y) phase =
        let t = elapsed * 0.2 + phase
            px = x + sin t * 3.0
            py = y + cos (t * 0.7) * 4.0
            alpha = 0.06 + 0.10 * (0.5 + 0.5 * sin (t * 1.7))
        in place (px, py) $
            color (makeColor 0.62 0.82 0.92 alpha) $ circleSolid 1.0

    -- Светлячки подсвечиваются строго в присланных координатах.
    firefly :: PixelPoint -> Float -> Color -> Picture
    firefly point phase tint =
        let t = elapsed * 1.7 + phase
            pulse = (0.5 + 0.5 * sin t) ^ (5 :: Int)
            alpha = 0.16 + 0.78 * pulse
        in place point $
            pictures
                [ color (withAlpha (alpha * 0.20) tint) $
                    circleSolid (34 * pixelsToWorld)
                , color (withAlpha (alpha * 0.38) tint) $
                    circleSolid (19 * pixelsToWorld)
                , color (withAlpha alpha tint) $
                    circleSolid (5.0 * pixelsToWorld)
                , color (withAlpha (min 1 (alpha * 1.25)) white) $
                    circleSolid (1.8 * pixelsToWorld)
                ]

    transitionLights =
        pictures
            [ firefly (166.5, 3843.8) 0.2 blue
            , firefly (32.5, 3683.3) 1.8 blue
            , firefly (145.2, 3679.3) 3.4 blue
            , firefly (181.7, 3664.1) 4.9 blue
            , firefly (231.3, 3252.7) 2.6 blue
            , firefly (616.5, 3382.0) 0.9 violet
            , firefly (584.2, 3306.6) 3.1 violet
            , firefly (30.1, 3085.0) 1.4 violet
            , firefly (735.1, 3068.9) 4.2 violet
            , firefly (301.1, 2943.0) 5.3 violet
            ]
      where
        blue = makeColor 0.12 0.62 1 1
        violet = makeColor 0.72 0.25 1 1

    -- По одной цветной подсветке на каждую указанную точку.
    existingEyeGlows =
        pictures
            [ eyeGroup (makeColor 0.38 0.78 0.46 1) greenEyePoints 0.4
            , eyeGroup (makeColor 0.82 0.30 0.30 1) redEyePoints 1.7
            , eyeGroup (makeColor 0.62 0.43 0.82 1) purpleEyePoints 2.9
            ]

    greenEyePoints =
        [ (44.0, 2933.6), (120.4, 2027.5), (189.3, 1769.9)
        , (816.8, 1735.7), (175.3, 951.2), (83.0, 272.0)
        , (114.9, 82.6), (302.9, 114.0), (897.7, 301.1)
        ]

    redEyePoints =
        [ (79.1, 2462.9), (863.0, 3025.9), (897.3, 2223.4)
        , (308.3, 1805.4), (42.7, 1533.6), (914.9, 1427.6)
        , (771.8, 923.4), (886.2, 868.1), (154.1, 215.9)
        , (732.6, 62.9), (889.7, 175.6)
        ]

    purpleEyePoints =
        [ (85.7, 2716.4), (903.9, 2423.6), (89.0, 2068.1)
        , (83.8, 1894.0), (13.9, 1200.8), (81.8, 882.3)
        , (41.2, 781.2), (236.0, 60.7), (792.8, 119.1)
        , (927.8, 1140.0), (709.8, 1827.0)
        ]

    eyeGroup :: Color -> [PixelPoint] -> Float -> Picture
    eyeGroup tint points phase =
        pictures
            [ eyeGlow point tint (phase + fromIntegral i * 1.37)
            | (i, point) <- zip [0 :: Int ..] points
            ]

    eyeGlow :: PixelPoint -> Color -> Float -> Picture
    eyeGlow point tint phase =
        let
            -- Один отчётливый всплеск на каждый удар музыки.
            beatPeriod = 60 / 151.43
            beatPosition = (elapsed - 0.376) / beatPeriod
            beatPhase = beatPosition - fromIntegral (floor beatPosition :: Int)
            beatPulse =
                if beatPosition < 0
                    then 0
                    else exp (negate (6.0 * beatPhase))

            -- Пульсация теперь меняет и яркость, и размер свечения.
            phaseFactor = 0.90 + 0.10 * (0.5 + 0.5 * sin phase)
            pulse = beatPulse * phaseFactor
            intensity = 0.10 + 0.88 * pulse
            glowScale = 0.82 + 0.48 * pulse
            blink =
                if sin (elapsed * 0.19 + phase * 1.7) > 0.996
                    then 0.18
                    else 1
        in
            place point $
                pictures
                    [ -- Широкое, но очень прозрачное пятно: без видимой границы-кольца.
                      color (withAlpha (intensity * 0.24 * blink) tint) $
                        scale (10.0 * glowScale * pixelsToWorld)
                              (5.8 * glowScale * pixelsToWorld) $
                            circleSolid 1
                    , -- Основное цветное свечение поверх исходного глаза.
                      color (withAlpha (intensity * 0.62 * blink) tint) $
                        scale (4.8 * glowScale * pixelsToWorld)
                              (2.8 * glowScale * pixelsToWorld) $
                            circleSolid 1
                    , -- Яркость центральной части меняется вместе с каждым ударом.
                      color (withAlpha (intensity * 0.78 * blink) tint) $
                        scale (2.3 * glowScale * pixelsToWorld)
                              (1.5 * glowScale * pixelsToWorld) $
                            circleSolid 1
                    ]

    witchClearingEffects =
        pictures
            [ pentagramAuras
            , windowGlow ( (376.1 + 406.3) / 2, (268.2 + 303.5) / 2 ) 0.4
            , windowGlow ( (558.8 + 589.0) / 2, (268.6 + 304.0) / 2 ) 2.5
            , witchMotes
            ]

    -- Четыре отдельных источника свечения точно в отмеченных точках звезды.
    pentagramAuras =
        pictures
            [ pentagramPoint (267.0, 719.5) 0.2
            , pentagramPoint (226.9, 482.2) 1.3
            , pentagramPoint (692.3, 721.7) 2.6
            , pentagramPoint (728.9, 482.6) 3.8
            ]

    pentagramPoint :: PixelPoint -> Float -> Picture
    pentagramPoint point phase =
        let
            pulse = 0.5 + 0.5 * sin (elapsed * 1.1 + phase)
            beat = (max 0 (cos (2 * pi * (elapsed - 0.376) / (60 / 151.43))) ** 6)
            alpha = 0.62 + 0.12 * pulse + 0.10 * beat
            auraColor = makeColor 0.62 0.34 0.82 1
        in
            place point $
                pictures
                    [ -- Все слои одного оттенка и с низкой непрозрачностью:
                      -- они смешиваются в мягкую ауру, а не в три цветных кольца.
                      color (withAlpha (alpha * 0.045) auraColor) $
                        circleSolid (92 * pixelsToWorld)
                    , color (withAlpha (alpha * 0.075) auraColor) $
                        circleSolid (68 * pixelsToWorld)
                    , color (withAlpha (alpha * 0.11) auraColor) $
                        circleSolid (44 * pixelsToWorld)
                    , color (withAlpha (alpha * 0.15) auraColor) $
                        circleSolid (24 * pixelsToWorld)
                    , color (withAlpha (alpha * 0.18) auraColor) $
                        circleSolid (9 * pixelsToWorld)
                    ]

    windowGlow :: PixelPoint -> Float -> Picture
    windowGlow point phase =
        let pulse = 0.5 + 0.5 * sin (elapsed * 1.35 + phase)
            beat = (max 0 (cos (2 * pi * (elapsed - 0.376) / (60 / 151.43)))) ** 8
            alpha = 0.48 + 0.28 * pulse + 0.20 * beat
            windowWidth = 30.2 * pixelsToWorld
            windowHeight = 35.3 * pixelsToWorld
        in place point $
            pictures
                [ color (makeColor 0.48 0.10 1 (alpha * 0.20)) $
                    scale 2.8 2.8 $ rectangleSolid windowWidth windowHeight
                , color (makeColor 0.62 0.16 1 (alpha * 0.34)) $
                    scale 1.9 1.9 $ rectangleSolid windowWidth windowHeight
                , color (makeColor 0.76 0.28 1 (alpha * 0.72)) $
                    scale 1.22 1.22 $ rectangleSolid windowWidth windowHeight
                , color (makeColor 0.94 0.76 1 alpha) $
                    rectangleSolid windowWidth windowHeight
                ]

    witchMotes =
        pictures
            [ mote (32, 105) 0.2, mote (207, 105) 1.1
            , mote (28, 190) 2.2, mote (211, 190) 3.4
            , mote (42, 225) 4.5, mote (196, 232) 5.6
            , mote (77, 255) 1.7, mote (162, 260) 3.0
            ]

    mote :: PixelPoint -> Float -> Picture
    mote (x, y) phase =
        let t = elapsed * 0.45 + phase
            px = x + sin t * 2.5
            py = y + cos (t * 0.8) * 3.5
            alpha = 0.05 + 0.13 * (0.5 + 0.5 * sin (t * 1.8))
        in place (px, py) $
            color (makeColor 0.72 0.38 1 alpha) $ circleSolid 1.1
