{-# LANGUAGE MultiWayIf #-}
module Main (main) where

import Definitions
import CommandLineParsing

import System.Exit
import System.Environment
import System.Posix.User ( getEffectiveUserName )
import Data.Time.Format.ISO8601
import Text.Read (readMaybe)
import Prettyprinter
import Prettyprinter.Render.Terminal

import Control.Spoon
import Control.Monad
import Data.List ( sortOn, transpose)
import Numeric.Natural
import Data.Time.LocalTime
import Data.Time

version :: String
version = "0.1"

now :: IO LocalTime
now = utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime

getReservationsFName :: IO FilePath
getReservationsFName = do
  mFname  <- lookupEnv "BOOK_RESERVATIONS_FILE"
  case mFname of
    Nothing ->
      abort $ "Could not find the path for the reservations file. " ++
              "Make sure the BOOK_RESERVATIONS_FILE environment " ++
              "variable is set correctly."
    Just fname -> return fname

getMReservations :: IO (Maybe [Reservation])
getMReservations = do
  fname <- getReservationsFName
  mcontents <- spoon <$> readFile fname
  case mcontents of
    Nothing ->
      abort $ "Error opening reservations file \"" ++
              fname ++ "\". Please check the file name contained" ++
              " in the BOOK_RESERVATIONS_FILE environment variable"
    Just contents -> return $ readMaybe contents

getReservations :: IO [Reservation]
getReservations = do
  mrs <- getMReservations
  case mrs of
    Nothing -> do
      abort $ "There was an error parsing the reservations file. " ++
              "The file might have been corrupted."
    Just rs0 -> do
      now0 <- now
      let rs = filter (\r -> not (tsIntervalBefore (getInterval r) now0)) rs0
      setReservations rs
      return rs

setReservations :: [Reservation] -> IO ()
setReservations rs = do
  fname <- getReservationsFName
  writeFile fname (show rs)

pad :: Int -> String -> String
pad n s = take n (s ++ replicate n ' ')

reservationStyle :: Reservation -> IO AnsiStyle
reservationStyle r = do
  usrName <- getEffectiveUserName
  now0 <- now
  return $ if
    | tsIntervalIncludes (getInterval r) now0 -> color Red <> bold
    | usrName == getUser r                    -> color Blue
    | otherwise                               -> mempty

printReservations :: [Reservation] -> IO ()
printReservations rs = do
  case rs of
    [] -> info "No reservations found."
    _  -> do
      lcs <- sequence $ mempty : mempty : map reservationStyle rs
      -- Workaround for bug in prettyprint that does not send reset codes
      zipWithM_ printStyleLn lcs alignedLines
  where
    n = length rs
    col1 = "#" : "----" : (show <$> [1..n])
    col2 = "Username" : "--------" : (getUser <$> rs)
    col3 = "Start" : "-----" : (iso8601Show . tsiStart . getInterval <$> rs)
    col4 = "End" : "---" : (iso8601Show . tsiEnd . getInterval <$> rs)
    table = [col1, col2, col3, col4]
    tablet = transpose table
    widthFor col = 3 + maximum (map length col)
    colWidths = map widthFor table
    alignedLines = map (concat . zipWith pad colWidths) tablet

runNew :: ReservationInterval -> IO ()
runNew ri = do
  rs <- getReservations
  tsi <- toTSInterval ri

  when (any (tsIntervalOverlaps tsi . getInterval) rs) $ do
    abort ("The requested interval (" ++
          show (tsiStart tsi) ++ " - " ++ show (tsiEnd tsi) ++
          ") overlaps with an existing reservation.")

  unless (tsIntervalIsCrescent tsi) $ do
    abort ("The requested interval (" ++
           show (tsiStart tsi) ++ " - " ++ show (tsiEnd tsi) ++
           " must have a non-negative duration.")

  effectiveUser <- getEffectiveUserName
  setReservations $ sortOn (tsiStart . getInterval) (Reservation effectiveUser tsi : rs)
  info "Reservation succefully created."

runRemove :: Natural -> IO ()
runRemove n0 = do
  let n = fromIntegral n0
  rs <- getReservations
  usr <- getEffectiveUserName

  when (n > length rs) $ do
    abort ("Invalid reservation number (" ++ show n ++ ").")

  unless (usr == getUser (rs !! (n - 1))) $ do
    abort "Only the owner of a reservation can remove it."

  let (xs, ys) = splitAt (n - 1) rs
  setReservations (xs <> tail ys)
  info "Reservation removed."


runBanner :: IO ()
runBanner = do
  putStrLn $
    "\n\n----------------------------------------------------\n" ++
    "----------------------------------------------------\n" ++
    "This is a shared machine. Some of its users need to " ++
    "take precise performance measurements for their research. " ++
    "For this reason a non-enforcing cooperative booking system is " ++
    "in place. Run: \n\n" ++
    "$ book --help\n\n" ++
    "for information on the active/scheduled reservations as well as " ++
    "information on how to create or remove your own reservations." ++
    "\n" ++
    "\n>>>> PLEASE: be considerate of your colleagues. <<<<<\n" ++
    "\n" ++
    "----------------------------------------------------\n" ++
    "----------------------------------------------------"
  rs <- getReservations
  now0 <- now

  case filter (\r -> tsIntervalIncludes (getInterval r) now0) rs of
    []    -> return ()
    (x:_) -> do
      st <- reservationStyle x

      printStyleLn st ">>>>ATTENTION!<<<<"

      printStyleLn
        (color Red) $
        "This machine is currently reserved for exclusive use! " ++
        "Information about the reservation is below. " ++
        "If you are not the owner of the reservation, " ++
        "please disconnect to avoid interfering with someone " ++
        "else's work!\n"

      printStyleLn st $
        "Reserved by: " ++ getUser x ++
        "\nReservation start: " ++ (iso8601Show . tsiStart . getInterval $ x) ++
        "\nReservation ends:  " ++ (iso8601Show . tsiEnd . getInterval $ x)

runList :: IO ()
runList = printReservations =<< getReservations

runVersion :: IO ()
runVersion = putStrLn $ "book: a non-enforcing reservation program version " ++ version ++ "."


run :: Operation -> IO ()
run (OpNew ri)   = runNew ri
run (OpRemove n) = runRemove n
run OpList       = runList
run OpBanner     = runBanner
run OpVersion    = runVersion

printStyleLn :: AnsiStyle -> String -> IO ()
printStyleLn s = putDoc . annotate s . pretty . (++ "\n")

info :: String -> IO ()
info = printStyleLn (color Blue)

abort :: String -> IO a
abort s = do
  printStyleLn (color Red <> bold) s
  exitFailure

main :: IO ()
main = do
  moperation <- getOperation
  maybe
    (abort "There was an error during the execution. Aborting.")
    run
    moperation
