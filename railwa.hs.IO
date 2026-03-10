import System.IO
import System.Directory
import Data.List
import Control.Monad
import Text.Read (readMaybe)

--------------------------------------------------
-- DATA TYPES
--------------------------------------------------

data Train = Train
  {
    trainId :: Int,
    trainName :: String,
    source :: String,
    destination :: String,
    totalSeats :: Int,
    seatsAvailable :: Int
  } deriving (Show, Read)

data Passenger = Passenger
  {
    passengerName :: String,
    passengerAge :: Int
  } deriving (Show, Read)

data Ticket = Ticket
  {
    ticketId :: Int,
    passenger :: Passenger,
    trainBooked :: Train
  } deriving (Show, Read)

--------------------------------------------------
-- FILE PATHS
--------------------------------------------------

trainFile :: FilePath
trainFile = "trains.db"

ticketFile :: FilePath
ticketFile = "tickets.db"

--------------------------------------------------
-- FILE UTILITIES
--------------------------------------------------

loadData :: Read a => FilePath -> IO [a]
loadData file = do
  exists <- doesFileExist file
  if not exists
     then return []
     else do
       content <- readFile file
       return (read content)

saveData :: Show a => FilePath -> [a] -> IO ()
saveData file content =
  writeFile file (show content)

--------------------------------------------------
-- TRAIN MANAGEMENT
--------------------------------------------------

addTrain :: IO ()
addTrain = do
  trains <- loadData trainFile

  putStrLn "Enter Train ID:"
  tid <- readLn

  putStrLn "Enter Train Name:"
  tname <- getLine

  putStrLn "Enter Source Station:"
  src <- getLine

  putStrLn "Enter Destination Station:"
  dst <- getLine

  putStrLn "Enter Total Seats:"
  seats <- readLn

  let newTrain =
        Train tid tname src dst seats seats

  saveData trainFile (trains ++ [newTrain])

  putStrLn "Train added successfully."

--------------------------------------------------

viewTrains :: IO ()
viewTrains = do
  trains <- loadData trainFile

  putStrLn "\n--- Train List ---"

  if null trains
     then putStrLn "No trains available."
     else mapM_ printTrain trains

printTrain :: Train -> IO ()
printTrain t = do
  putStrLn $
    "ID: " ++ show (trainId t)
    ++ " | Name: " ++ trainName t
    ++ " | From: " ++ source t
    ++ " | To: " ++ destination t
    ++ " | Seats Available: " ++ show (seatsAvailable t)

--------------------------------------------------
-- SEARCH TRAINS
--------------------------------------------------

searchTrain :: IO ()
searchTrain = do
  trains <- loadData trainFile

  putStrLn "Enter Source:"
  src <- getLine

  putStrLn "Enter Destination:"
  dst <- getLine

  let results =
        filter (\t -> source t == src && destination t == dst) trains

  if null results
     then putStrLn "No trains found."
     else mapM_ printTrain results

--------------------------------------------------
-- BOOK TICKET
--------------------------------------------------

bookTicket :: IO ()
bookTicket = do
  trains <- loadData trainFile
  tickets <- loadData ticketFile

  putStrLn "Enter Train ID:"
  tid <- readLn

  case find (\t -> trainId t == tid) trains of

    Nothing ->
      putStrLn "Train not found."

    Just train ->

      if seatsAvailable train <= 0
         then putStrLn "No seats available."
         else do

           putStrLn "Passenger Name:"
           pname <- getLine

           putStrLn "Passenger Age:"
           page <- readLn

           let passengerObj =
                 Passenger pname page

           let newTicketId =
                 if null tickets
                    then 1
                    else ticketId (last tickets) + 1

           let ticket =
                 Ticket newTicketId passengerObj train

           let updatedTrain =
                 train { seatsAvailable = seatsAvailable train - 1 }

           let updatedTrains =
                 map
                   (\t -> if trainId t == tid then updatedTrain else t)
                   trains

           saveData ticketFile (tickets ++ [ticket])
           saveData trainFile updatedTrains

           putStrLn $
             "Ticket booked successfully. Ticket ID: "
             ++ show newTicketId

--------------------------------------------------
-- CANCEL TICKET
--------------------------------------------------

cancelTicket :: IO ()
cancelTicket = do
  tickets <- loadData ticketFile
  trains <- loadData trainFile

  putStrLn "Enter Ticket ID to cancel:"
  tid <- readLn

  case find (\t -> ticketId t == tid) tickets of

    Nothing ->
      putStrLn "Ticket not found."

    Just tk -> do

      let bookedTrainData = trainBooked tk

      let updatedTickets =
            filter (\t -> ticketId t /= tid) tickets

      let updatedTrains =
            map
              (\tr ->
                if trainId tr == trainId bookedTrainData
                   then tr { seatsAvailable = seatsAvailable tr + 1 }
                   else tr)
              trains

      saveData ticketFile updatedTickets
      saveData trainFile updatedTrains

      putStrLn "Ticket cancelled successfully."

--------------------------------------------------
-- VIEW TICKETS
--------------------------------------------------

viewTickets :: IO ()
viewTickets = do
  tickets <- loadData ticketFile

  putStrLn "\n--- Booked Tickets ---"

  if null tickets
     then putStrLn "No tickets booked."
     else mapM_ printTicket tickets

printTicket :: Ticket -> IO ()
printTicket t = do
  putStrLn $
    "Ticket ID: " ++ show (ticketId t)
    ++ " | Passenger: " ++ passengerName (passenger t)
    ++ " | Train: " ++ trainName (trainBooked t)
    ++ " | Route: "
    ++ source (trainBooked t)
    ++ " -> "
    ++ destination (trainBooked t)

--------------------------------------------------
-- MENU SYSTEM
--------------------------------------------------

menu :: IO ()
menu = do

  putStrLn "\n===== Railway Reservation System ====="
  putStrLn "1. Add Train"
  putStrLn "2. View Trains"
  putStrLn "3. Search Train"
  putStrLn "4. Book Ticket"
  putStrLn "5. Cancel Ticket"
  putStrLn "6. View Tickets"
  putStrLn "7. Exit"

  putStrLn "Enter choice:"
  choice <- getLine

  case choice of

    "1" -> do
      addTrain
      menu

    "2" -> do
      viewTrains
      menu

    "3" -> do
      searchTrain
      menu

    "4" -> do
      bookTicket
      menu

    "5" -> do
      cancelTicket
      menu

    "6" -> do
      viewTickets
      menu

    "7" ->
      putStrLn "Thank you for using Railway Reservation System."

    _ -> do
      putStrLn "Invalid choice."
      menu

--------------------------------------------------
-- MAIN
--------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  putStrLn "Welcome to Railway Reservation System"
  menu