module CommandLineParsing (getOperation) where

import Definitions
import Data.Time.Format.ISO8601
import Control.Spoon
import Options.Applicative


getOperation :: IO (Maybe Operation)
getOperation =
  spoon <$> showHelpOnErrorExecParser (info (helper <*> parseOperation)
              (fullDesc  <>
               progDesc bookProgDesc <>
               header bookHeader))

newOp :: String -> String -> Parser a -> Mod CommandFields a
newOp name desc parser  =
  command
    name $
    info (helper <*> parser) (fullDesc <> progDesc desc)

-- Parse date/time ISO 8601:2004(E) sec. 4.3.2 extended format)
-- The format is defined by the type LocalTime in TSInterval
parseTSInterval :: Parser TSInterval
parseTSInterval =
  TSInterval <$>
    option (maybeReader iso8601ParseM)
      (    long "start"
      <> short 's'
      <> metavar "YYYY-MM-DDTHH:MM:SS"
      <> help "Start time of the reservation (ISO 8601:2004(E) sec. 4.3.2 extended format). Ex.: \"2023-05-20T18:42:30\"")
    <*> option (maybeReader iso8601ParseM)
      (  long "end"
      <> short 'e'
      <> metavar "YYYY-MM-DDTHH:MM:SS"
      <> help "End time of the reservation  (ISO 8601:2004(E) sec. 4.3.2 extended format). Ex.: \"2023-05-20T22:42:30\"")

parseReservationInterval :: Parser ReservationInterval
parseReservationInterval =
  subparser (
      newOp
        "tonight"
        "Interval for tonight. The night starts at 20h00 and ends at 07h00 the following day. If used after midnight, assumes that the user wants to reserve the following night."
        (pure Tonight)
   <> newOp
        "weekend"
         "Interval for the weekend. The weekend reservation starts on Friday, at 20h00 ant ends at 07h00 on the following Monday. If run after Monday midnight, creates a reservation for the next weekend."
         (pure Weekend))
  <|> (RSInterval <$> parseTSInterval)

parseNewOp :: Parser Operation
parseNewOp = OpNew <$> parseReservationInterval

parseRemoveOp :: Parser Operation
parseRemoveOp =
  OpRemove <$>
    argument auto
      (  help "Removes the reservation number n. Run command 'list' to see current reservations."
      <> metavar "n")

parseListOp :: Parser Operation
parseListOp =  pure OpList

parseBannerOp :: Parser Operation
parseBannerOp = pure OpBanner

parseVersionOp :: Parser Operation
parseVersionOp = pure OpVersion

parseOperation :: Parser Operation
parseOperation = subparser $
     newOp
       "new"
       "Creates a new reservation."
       parseNewOp
  <> newOp
       "remove"
       "Removes an existing reservation."
       parseRemoveOp
  <> newOp
       "list"
       "List current reservations."
       parseListOp
  <> newOp
       "banner"
       "Prints a banner useful to inform users (during login)  about current reservations."
       parseBannerOp
  <> newOp
       "version"
       "Prints program version and exits."
       parseVersionOp

bookHeader :: String
bookHeader = "Book: a non-enforcing booking system."

bookProgDesc :: String
bookProgDesc =
  "Use \"book\" command to reserve the machine for exclusive use. " ++
  "Please note that this program does not enforce the bookings, it is up " ++
  "to the machine users to behave themselves and respect other users' bookings."

showHelpOnErrorExecParser :: ParserInfo a -> IO a
showHelpOnErrorExecParser = customExecParser (prefs showHelpOnError)
