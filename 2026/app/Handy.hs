{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Handy where

import qualified Data.ByteString.Char8      as Char8 (pack)
import qualified Data.ByteString.Lazy.Char8 as LChar8 (unpack)
import qualified Data.Map.Strict            as Map
import           Data.MemoTrie              (HasTrie (..), (:->:))
import qualified Data.Set                   as Set
import           Network.HTTP.Client        (httpLbs, newManager, parseRequest,
                                             requestHeaders, responseBody,
                                             responseStatus)
import           Network.HTTP.Client.TLS    (tlsManagerSettings)
import           Network.HTTP.Types.Header  (hCookie)
import           Network.HTTP.Types.Status  (statusCode)
import           Prelude                    hiding (Day, Year, some)
import           System.Console.Pretty      (Color (..), Pretty (..))
import           System.Directory           (createDirectory,
                                             doesDirectoryExist, doesFileExist)
import           System.IO                  (IOMode (ReadMode), hGetContents,
                                             openFile)
import           Text.Megaparsec            (MonadParsec, ParsecT, getSourcePos,
                                             runParserT, some, sourceColumn,
                                             sourceLine, unPos)
import           Text.Megaparsec.Char       (char, digitChar)
import           Text.Megaparsec.Error      (errorBundlePretty)

-- Most practically useful Parser in any context
type Parser m a = ParsecT Void String m a

-- And a simpler version using Identity
type Parser' a = Parser Identity a

-- Useful as a constraint
type MonadParser = MonadParsec Void String

-- Run parser or die! Big-boy version
parse :: forall m a. Monad m => Parser m a -> String -> m a
parse parser input = do
    result <- runParserT parser "(input)" input
    case result of
        Left err -> error $ color Red     "\nA terrible parsing error occured:\n"
                         <> color Magenta (errorBundlePretty err)
        Right a  -> return a

-- Run parser or die! Identity version
-- TODO make friendlier error messages
parse' :: Parser' a -> String -> a
parse' parser input =
    case runIdentity (runParserT parser "(input)" input) of
        Left err -> error $ color Red     "\nA terrible parsing error occured:\n"
                         <> color Magenta (errorBundlePretty err)
        Right a  -> a

--
-- Small handy parser combinators
--

-- Returns zero-indexed position of the parser (must run BEFORE consuming)
sourcexy :: MonadParser m => m XY
sourcexy = (\p -> (unPos (sourceColumn p) - 1, unPos (sourceLine p) - 1)) <$> getSourcePos

sourcex :: MonadParser m => m Int
sourcex = (\p -> unPos (sourceColumn p) - 1) <$> getSourcePos

num :: MonadParser m => m Int
num = read <$> some digitChar

negativenum :: MonadParser m => m Int
negativenum = (char '-') *> ((*(-1)) <$> num)

printXY :: Char -> (a -> Char) -> Map XY a -> String
printXY def f m =
    let (minx,miny) = (minimum $ fst <$> Map.keys m, minimum $ snd <$> Map.keys m)
        (maxx,maxy) = (maximum $ fst <$> Map.keys m, maximum $ snd <$> Map.keys m)
        cell xy = maybe def f (Map.lookup xy m)
     in unlines [ [ cell (x, y) | x <- [minx .. maxx] ] | y <- [miny..maxy] ]

-- Get the puzzle input, either from disk, or from http first time
--
type Year = Int
type Day = Int
data PuzzleType = Main | Example Int

puzzle :: PuzzleType -> Year -> Day -> IO String
puzzle which year day = do
    -- Create directory and download file if it doesn't already exist
    void $ do
        doesDirectoryExist local_path >>= \exists -> unless exists (createDirectory local_path)
        doesFileExist (local_path <> local_file) >>= \exists -> unless exists downloadFile

    -- Return the contents
    openFile (local_path <> local_file) ReadMode >>= hGetContents

    where
        local_path = "data/"
        local_file = case which of
            Example n -> "input_" <> show year <> "_" <> show day <> "_example_" <> show n
            Main      -> "input_" <> show year <> "_" <> show day
        download_url = "https://adventofcode.com/" <> show year <> "/day/" <> show day <> "/input"
        downloadFile :: IO ()
        downloadFile = do
            -- putStrLn $ "Downloading input for year " <> show year <> " day " <> show day <> " (will be cached)"
            cookie <- readFile "cookie.txt"
            req <- parseRequest download_url
            let req0 = req{requestHeaders = [(hCookie, Char8.pack cookie)]}
            manager <- newManager tlsManagerSettings
            resp <- httpLbs req0 manager
            if statusCode (responseStatus resp) /= 200
            then do
                let body :: String = LChar8.unpack $ responseBody resp
                error $ "Failed to download input for year " <> show year <> " day " <> show day <> " => " <> body
            else do
                let body :: String = LChar8.unpack $ responseBody resp
                writeFile (local_path <> local_file) body
                pure ()

--
-- Handy functions
--
type XY = (Int, Int)

subtractXY :: XY -> XY -> XY
subtractXY (x1,y1) (x2,y2) = ((abs $ x1-x2), (abs $ y1-y2))

addXY :: XY -> XY -> XY
addXY (x1,y1) (x2,y2) = (x1+x2,y1+y2)

multXY :: XY -> XY -> XY
multXY (x1,y1) (x2,y2) = (x1*x2,y1*y2)

divXY :: XY -> XY -> XY
divXY (x1,y1) (x2,y2) = (x1 `div` x2, y1 `div` y2)

negXY :: XY -> XY
negXY (x,y) = (x*(-1),y*(-1))

manhattan :: XY -> XY -> Int
manhattan (x1,y1) (x2,y2) = abs (x1 - x2) + abs (y1 - y2)

-- get the orthoganal directions around a point
compass :: XY -> [XY]
compass (x,y) = [(x,y-1), (x+1,y), (x,y+1), (x-1,y)]

-- chunk list by some predicate on neighbouring elements
chunkBy :: (a -> a -> Bool) -> [a] -> [[a]]
chunkBy _ []       = []
chunkBy _ [a]      = [[a]]
chunkBy p (a:b:xs) | p a b     = let (chunk:chunks) = chunkBy p (b:xs)
                                  in (a:chunk):chunks -- Probably terribly inefficient and not tail recursive but i don't care (yet)
                   | otherwise = [a] : chunkBy p (b:xs)

divisors :: Int -> [Int]
divisors n = [x | x <- [1..(n-1)], n `rem` x == 0]

allEqual :: (Eq a) => [a] -> Bool
allEqual xs = length (group xs) <= 1

-- count frequency of list elements
freqs :: Ord a => [a] -> [(a, Int)]
freqs = sortOn (Down . snd) . Map.toList . Map.fromListWith (+) . fmap (,1)

-- all combinations of the input (repeating too)
-- if you want from 1.. onwards too:
-- [1..3] >>= combinations ["tom","was","here"]
combinations :: [a] -> Int -> [[a]]
combinations input len = replicateM len input

-- pair up all elements with all other elements lazily (and asymmetrically)
pairup :: [a] -> [(a,a)]
pairup input = [(a,b) | (a:bs) <- tails input, b <- bs]

--
-- Some extra HasTrie instances
-- One for Set:
instance (Ord a, HasTrie a) => HasTrie (Set.Set a) where
    newtype (Set.Set a) :->: b = SetTrie ([a] :->: b)
    trie f = SetTrie (trie (f . Set.fromList))
    untrie (SetTrie t) = untrie t . Set.toAscList
    enumerate (SetTrie t) = [(Set.fromList k, v) | (k, v) <- enumerate t]

-- One for Map:
instance (Ord k, HasTrie k, HasTrie v) => HasTrie (Map.Map k v) where
    newtype (Map.Map k v) :->: b = MapTrie ([(k, v)] :->: b)
    trie f = MapTrie (trie (f . Map.fromList))
    untrie (MapTrie t) = untrie t . Map.toAscList
    enumerate (MapTrie t) = [(Map.fromList k, v) | (k, v) <- enumerate t]
