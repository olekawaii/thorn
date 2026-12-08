{-# Language MultiWayIf, LambdaCase #-}

module Parse where

import System.Exit (die, exitFailure)
import System.Environment (getArgs)
import Control.Applicative (liftA2)
import Data.Bifunctor (first, second, bimap)
import Data.Maybe (fromMaybe)

getVideo :: IO (Int, Int, [[[Character]]], GraphicalOptions)
getVideo = getContents >>= \case
    "" -> exitFailure
    s  -> case parse (words s) of
        Nothing -> die "error: unsupported input type"
        Just x  -> pure x

data GraphicalOptions = GraphicalOptions String String Int

defaultGraphicalOptions = 
    GraphicalOptions "unifont" "gruvbox_material_dark_hard" 5

data ValidVideoType = ListFrame 
                    | Frame 
                    | Video 
                    | WithGraphics ValidVideoType

parseType :: [String] -> Maybe (ValidVideoType, [String])
parseType ("list" : "frame" : xs) = pure (ListFrame, xs)
parseType ("frame" : xs)          = pure (Frame, xs)
parseType ("video" : xs)          = pure (Video, xs)
parseType ("with_graphics" : xs)  = first WithGraphics <$> parseType xs
parseType _                       = Nothing

parseValue :: ValidVideoType -> [String] -> (Int, Int, [[[Character]]], GraphicalOptions)
parseValue tp xs = case tp of
    ListFrame -> (x, y, chars, defaultGraphicalOptions)
        where (x, y, chars) = changeFormat 
                            . map convertNewFrame 
                            . fst 
                            . parseNewVideo 
                            $ xs
    Frame -> (x, y, chars, defaultGraphicalOptions) 
        where (x, y, chars) = changeFormat 
                            . pure 
                            . convertNewFrame 
                            . fst 
                            . parseNewFrame 
                            $ xs
    Video -> (x, y, chars, defaultGraphicalOptions) 
        where (x, y, chars) = parseNewNewVideo xs
    WithGraphics t -> (x, y, chars, options)
        where (options, xs')   = parseGraphicalOptions xs
              (x, y, chars, _) = parseValue t xs'

parse :: [String] -> Maybe (Int, Int, [[[Character]]], GraphicalOptions)
parse ("the" : xs) = parseType xs >>= pure . uncurry parseValue

parseNat :: [String] -> (Int, [String])
parseNat ("one"  : xs) = (1, xs)
parseNat ("succ" : xs) = let (n, xs') = parseNat xs in (n + 1, xs')

parseGraphicalOptions :: [String] -> (GraphicalOptions, [String])
parseGraphicalOptions 
    ("with_graphics" : "graphical_options" : font : theme : "fps" : xs) = 
    let (n, xs') = parseNat xs in (GraphicalOptions font theme n, xs')

parseNewNewVideo :: [String] -> (Int, Int, [[[Character]]])
parseNewNewVideo s = let (out, _) = parseListGrid s in
    changeFormat $ map numberLines out
    where
      numberChars :: [Character] -> [(Int, Character)]
      numberChars x = zip [1 ..] x

      numberLines :: [[Character]] -> [((Int, Int), Character)]
      numberLines xs =
          concat
          $ map (\(n, xs) -> map ((\(n2, c) -> ((n2, n), c))) (numberChars xs))
          $ zip [1 ..] xs

parseListGrid :: [String] -> ([[[Character]]], [String])
parseListGrid ("nil" : xs) = ([], xs)
parseListGrid ("cons": xs) = first (out :) (parseListGrid leftover)
    where (out, leftover) = parseGrid xs

parseGrid :: [String] -> ([[Character]], [String])
parseGrid ("nil" : xs) = ([], xs)
parseGrid ("cons": xs) = first (out :) (parseGrid leftover)
    where (out, leftover) = parseNewRow xs

parseNewRow :: [String] -> ([Character], [String])
parseNewRow ("nil" : xs) = ([], xs)
parseNewRow ("cons": xs) = first (out :) (parseNewRow leftover)
    where (out, leftover) = parseChar xs

dimensions :: [Map Coordinate Character] -> (Int, Int, Int, Int)
dimensions gif = case concatMap (map fst . filter (isSpace . snd)) gif of
    [] -> (0, 0, 0, 0)
    g  -> getDimensions g
      where
        getDimensions :: [Coordinate] -> (Int, Int, Int, Int)
        getDimensions x =
            (minimum xCoords, maximum xCoords, 
             minimum yCoords, maximum yCoords)
            where 
                xCoords = map fst x
                yCoords = map snd x

-- check that it's not 0
changeFormat :: [Map Coordinate Character] -> (Int, Int, [[[Character]]])
changeFormat x = let (x_min, x_max, y_min, y_max) = dimensions x in
  let
    chart = liftA2 (flip (,))  [y_max, y_max -1 .. y_min] [x_min..x_max]
    convertFrame :: Map Coordinate Character -> [[Character]]
    convertFrame a =  chunksOf (x_max - x_min + 1) $ map lookupChar chart
      where
        lookupChar want = fromMaybe Space $ lookup want a
  in
  (x_max - x_min + 1, y_max - y_min + 1, map convertFrame x)

cons = (:)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n x  = uncurry ((. chunksOf n) . cons) $ splitAt n x

type Map a b       = [(a,b)]

data OutputType = Single | Looping deriving Show

type Coordinate    = (Int,Int)

data Character = Space | Character Char Color deriving Eq

isSpace Space = False
isSpace _     = True

data Color = Black | Red | Green | Yellow | Blue | Magenta | Cyan | White
  deriving (Show, Eq)

type Frame = (Column, Column)

type Column = [Horizontal]

type Horizontal = ([Character], [Character])

type Video = [Frame]

parseGridCell :: [String] -> (Character, [String])
parseGridCell ("cell_space"   : xs          ) = (Space, xs)
parseGridCell ("cell_hole"    : xs          ) = (Space, xs)
parseGridCell ("cell_recolor" : _color : xs ) = (Space, xs)
parseGridCell ("cell_drill"   : xs          ) = (Space, xs)
parseGridCell ("cell_full"    : xs          ) = parseChar xs

parseRow :: [String] -> ([Character], [String])
parseRow ("nil" : xs) = ([], xs)
parseRow ("cons" : xs) = let (char, other) = parseGridCell xs in
    first (char :) (parseRow other)

parseHorizontal :: [String] -> (Horizontal, [String])
parseHorizontal (xs) =
    let
        (b, other)  = parseRow xs
    in
        (([], b), other)

parseColumn :: [String] -> (Column, [String])
parseColumn ("nil" : xs) = ([], xs)
parseColumn ("cons" : xs) = let (hor, other) = parseHorizontal xs in
    first (hor :) (parseColumn other)

parseNewFrame :: [String] -> (Frame, [String])
parseNewFrame ("frame" : xs) =
    let
        (b, other)  = parseColumn xs
    in
        (([], b), other)

parseNewVideo :: [String] -> (Video, [String])
parseNewVideo ("nil" : xs) = ([], xs)
parseNewVideo ("cons" : xs) = let (frame, other) = parseNewFrame xs in
    first (frame :) (parseNewVideo other)

convertNewFrame :: Frame -> Map Coordinate Character
convertNewFrame (a, b) =
    filter (\(a, b) -> case b of
        Space -> False
        _ -> True) $
    (concatMap
      (\(y, (left, right)) -> map (\(a, b) -> ((a, y), b)) (zip [0, -1 ..] left <> zip [1..] right)) $
      zip [-1, -2 ..] a) ++
    (concatMap
      (\(y, (left, right)) -> map (\(a, b) -> ((a, y), b)) (zip [0, -1 ..] left <> zip [1..] right)) $
      zip [0..] b)

parseVisibleCharacter :: [String] -> (Char, [String])
parseVisibleCharacter xs = case xs of
   ("space_char"            : xs')  -> (' ', xs')
   ("exclamation_mark"      : xs')  -> ('!', xs')
   ("quotation_mark"        : xs')  -> ('"', xs')
   ("number_sign"           : xs')  -> ('#', xs')
   ("dollar_sign"           : xs')  -> ('$', xs')
   ("percent_sign"          : xs')  -> ('%', xs')
   ("ampersand"             : xs')  -> ('&', xs')
   ("apostrophe"            : xs')  -> ('\'', xs')
   ("left_paranthesis"      : xs')  -> ('(', xs')
   ("right_paranthesis"     : xs')  -> (')', xs')
   ("asterisk"              : xs')  -> ('*', xs')
   ("plus_sign"             : xs')  -> ('+', xs')
   ("comma"                 : xs')  -> (',', xs')
   ("hyphen_minus"          : xs')  -> ('-', xs')
   ("full_stop"             : xs')  -> ('.', xs')
   ("solidus"               : xs')  -> ('/', xs')
   ("digit_zero"            : xs')  -> ('0', xs')
   ("digit_one"             : xs')  -> ('1', xs')
   ("digit_two"             : xs')  -> ('2', xs')
   ("digit_three"           : xs')  -> ('3', xs')
   ("digit_four"            : xs')  -> ('4', xs')
   ("digit_five"            : xs')  -> ('5', xs')
   ("digit_six"             : xs')  -> ('6', xs')
   ("digit_seven"           : xs')  -> ('7', xs')
   ("digit_eight"           : xs')  -> ('8', xs')
   ("digit_nine"            : xs')  -> ('9', xs')
   ("colon"                 : xs')  -> (':', xs')
   ("semicolon"             : xs')  -> (';', xs')
   ("less_than_sign"        : xs')  -> ('<', xs')
   ("equals_sign"           : xs')  -> ('=', xs')
   ("greater_than_sign"     : xs')  -> ('>', xs')
   ("question_mark"         : xs')  -> ('?', xs')
   ("commercial_at"         : xs')  -> ('@', xs')
   ("capital" : "alpha_a"   : xs')  -> ('A', xs')
   ("capital" : "alpha_b"   : xs')  -> ('B', xs')
   ("capital" : "alpha_c"   : xs')  -> ('C', xs')
   ("capital" : "alpha_d"   : xs')  -> ('D', xs')
   ("capital" : "alpha_e"   : xs')  -> ('E', xs')
   ("capital" : "alpha_f"   : xs')  -> ('F', xs')
   ("capital" : "alpha_g"   : xs')  -> ('G', xs')
   ("capital" : "alpha_h"   : xs')  -> ('H', xs')
   ("capital" : "alpha_i"   : xs')  -> ('I', xs')
   ("capital" : "alpha_j"   : xs')  -> ('J', xs')
   ("capital" : "alpha_k"   : xs')  -> ('K', xs')
   ("capital" : "alpha_l"   : xs')  -> ('L', xs')
   ("capital" : "alpha_m"   : xs')  -> ('M', xs')
   ("capital" : "alpha_n"   : xs')  -> ('N', xs')
   ("capital" : "alpha_o"   : xs')  -> ('O', xs')
   ("capital" : "alpha_p"   : xs')  -> ('P', xs')
   ("capital" : "alpha_q"   : xs')  -> ('Q', xs')
   ("capital" : "alpha_r"   : xs')  -> ('R', xs')
   ("capital" : "alpha_s"   : xs')  -> ('S', xs')
   ("capital" : "alpha_t"   : xs')  -> ('T', xs')
   ("capital" : "alpha_u"   : xs')  -> ('U', xs')
   ("capital" : "alpha_v"   : xs')  -> ('V', xs')
   ("capital" : "alpha_w"   : xs')  -> ('W', xs')
   ("capital" : "alpha_x"   : xs')  -> ('X', xs')
   ("capital" : "alpha_y"   : xs')  -> ('Y', xs')
   ("capital" : "alpha_z"   : xs')  -> ('Z', xs')
   ("left_square_bracket"   : xs')  -> ('[', xs')
   ("reverse_solidus"       : xs')  -> ('\\', xs')
   ("right_square_bracket"  : xs')  -> (']', xs')
   ("circumflex_accent"     : xs')  -> ('^', xs')
   ("low_line"              : xs')  -> ('_', xs')
   ("grave_accent"          : xs')  -> ('`', xs')
   ("small" : "alpha_a"     : xs')  -> ('a', xs')
   ("small" : "alpha_b"     : xs')  -> ('b', xs')
   ("small" : "alpha_c"     : xs')  -> ('c', xs')
   ("small" : "alpha_d"     : xs')  -> ('d', xs')
   ("small" : "alpha_e"     : xs')  -> ('e', xs')
   ("small" : "alpha_f"     : xs')  -> ('f', xs')
   ("small" : "alpha_g"     : xs')  -> ('g', xs')
   ("small" : "alpha_h"     : xs')  -> ('h', xs')
   ("small" : "alpha_i"     : xs')  -> ('i', xs')
   ("small" : "alpha_j"     : xs')  -> ('j', xs')
   ("small" : "alpha_k"     : xs')  -> ('k', xs')
   ("small" : "alpha_l"     : xs')  -> ('l', xs')
   ("small" : "alpha_m"     : xs')  -> ('m', xs')
   ("small" : "alpha_n"     : xs')  -> ('n', xs')
   ("small" : "alpha_o"     : xs')  -> ('o', xs')
   ("small" : "alpha_p"     : xs')  -> ('p', xs')
   ("small" : "alpha_q"     : xs')  -> ('q', xs')
   ("small" : "alpha_r"     : xs')  -> ('r', xs')
   ("small" : "alpha_s"     : xs')  -> ('s', xs')
   ("small" : "alpha_t"     : xs')  -> ('t', xs')
   ("small" : "alpha_u"     : xs')  -> ('u', xs')
   ("small" : "alpha_v"     : xs')  -> ('v', xs')
   ("small" : "alpha_w"     : xs')  -> ('w', xs')
   ("small" : "alpha_x"     : xs')  -> ('x', xs')
   ("small" : "alpha_y"     : xs')  -> ('y', xs')
   ("small" : "alpha_z"     : xs')  -> ('z', xs')
   ("left_curly_brace"      : xs')  -> ('{', xs')
   ("vertical_line"         : xs')  -> ('|', xs')
   ("right_curly_brace"     : xs')  -> ('}', xs')
   ("tilde"                 : xs')  -> ('~', xs')
   (x: xs) ->  error x

parseChar :: [String] -> (Character, [String])
parseChar xs = (Character vis color, xs')
    where
        (vis, col : xs') = parseVisibleCharacter xs
        color = case col of
            "black"    -> Black
            "red"      -> Red
            "green"    -> Green
            "yellow"   -> Yellow
            "blue"     -> Blue
            "magenta"  -> Magenta
            "cyan"     -> Cyan
            "white"    -> White
