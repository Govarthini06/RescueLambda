import Data.List
import Data.Ord

data Location = Location Double Double deriving (Show)

data Resource = Resource
  { resourceId :: Int
  , resourceType :: String
  , location :: Location
  , workload :: Int
  } deriving (Show)

data Request = Request
  { requestId :: Int
  , requestType :: String
  , priority :: Int
  , reqLocation :: Location
  } deriving (Show)

distance :: Location -> Location -> Double
distance (Location x1 y1) (Location x2 y2) =
    sqrt ((x2-x1)^2 + (y2-y1)^2)

scoreResource :: Request -> Resource -> Double
scoreResource req res =
    let dist = distance (reqLocation req) (location res)
        pr = fromIntegral (priority req) * 10
        load = fromIntegral (workload res) * 5
    in pr - dist - load

assignResource :: Request -> [Resource] -> Resource
assignResource req resources =
    maximumBy (comparing (scoreResource req)) resources

allocate :: [Request] -> [Resource] -> IO ()
allocate [] _ = return ()
allocate (req:rest) resources = do
    let best = assignResource req resources

    putStrLn ("\nEmergency Request " ++ show (requestId req) ++
              " (" ++ requestType req ++ ")" ++
              " → Assigned Resource " ++ show (resourceId best) ++
              " [" ++ resourceType best ++ "]")

    allocate rest resources


-- Read resources from user
readResources :: Int -> IO [Resource]
readResources 0 = return []
readResources n = do

    putStrLn "\nEnter Resource Type (Ambulance / RescueTeam / FoodTruck):"
    rtype <- getLine

    putStrLn "Enter X Coordinate (example: 0 - 20):"
    x <- readLn

    putStrLn "Enter Y Coordinate (example: 0 - 20):"
    y <- readLn

    putStrLn "Enter Current Workload (0 = free, 1 = busy, 2 = very busy):"
    w <- readLn

    rest <- readResources (n-1)

    return (Resource n rtype (Location x y) w : rest)


-- Read requests
readRequests :: Int -> IO [Request]
readRequests 0 = return []
readRequests n = do

    putStrLn "\nEnter Request Type (Medical / Rescue / Food):"
    rtype <- getLine

    putStrLn "Enter Emergency Priority (1 = Low, 3 = Medium, 5 = Critical):"
    p <- readLn

    putStrLn "Enter Disaster X Coordinate (example: 0 - 20):"
    x <- readLn

    putStrLn "Enter Disaster Y Coordinate (example: 0 - 20):"
    y <- readLn

    rest <- readRequests (n-1)

    return (Request n rtype p (Location x y) : rest)


main :: IO ()
main = do

    putStrLn "===== RescueLambda Disaster Allocation System ====="

    putStrLn "\nEnter Number of Rescue Resources (example: 2 / 3 / 4):"
    rnum <- readLn

    resources <- readResources rnum

    putStrLn "\nEnter Number of Emergency Requests (example: 1 / 2 / 3):"
    qnum <- readLn

    requests <- readRequests qnum

    putStrLn "\n--------- Allocation Results ---------"

    allocate requests resources
