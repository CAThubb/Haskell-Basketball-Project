import System.IO
import Data.List (sortBy)
import Data.Ord (comparing)
import System.Random
import Data.Map as Map


--define datatype
data Team = Team {name :: String, country :: String, teamRating :: Int} deriving (Show, Read)
data Competition = Competition {teamName :: String, games:: Int, wins :: Int, losses :: Int, points :: Int} deriving (Show, Read)



-- Initialize an empty competition results map
type CompetitionResults = Map.Map String Competition

-- Initialize an empty competition results map
emptyCompetitionResults :: [Team] -> CompetitionResults
emptyCompetitionResults teams = fromList [(name team, Competition (name team) 0 0 0 0) | team <- teams]

-- Update competition results based on the winner
updateCompetitionResults :: CompetitionResults -> String -> Bool -> CompetitionResults
updateCompetitionResults results teamName hasWon = adjust updateResults teamName results
  where
    updateResults (Competition name games wins losses points) =
      Competition name (games + 1) (if hasWon then wins + 1 else wins) (if hasWon then losses else losses + 1) (if hasWon then points + 30 else points)

-- Function to append competitions to a file
appendCompetitionsToFile :: FilePath -> [Competition] -> IO ()
appendCompetitionsToFile filepath competitions = do
    let competitionStrings = Prelude.map show competitions
    appendFile filepath (unlines competitionStrings)

-- Function to extract values from a map
mapToList :: CompetitionResults -> [Competition]
mapToList results = Map.elems results




-- reading teams from file
readTeamFromFile :: FilePath -> IO [Team]
readTeamFromFile filepath = do
    content <- readFile filepath
    let records = lines content
    return [read record :: Team | record <- records]


-- reading competitions from file
readCompetitionFromFile :: FilePath -> IO [Competition]
readCompetitionFromFile filepath = do
    content <- readFile filepath
    let records = lines content
    return [read record :: Competition | record <- records]


-- write to file competitions.txt
-- Function to write competitions to a file
writeCompetitionsToFile :: FilePath -> [Competition] -> IO ()
writeCompetitionsToFile filepath competitions = do
    let competitionStrings = Prelude.map show competitions
    writeFile filepath (unlines competitionStrings)


-- printing list
printListLn :: Show any => [any] -> IO ()
printListLn [] = return ()
printListLn (item : rest) = do
    putStrLn $ show item
    printListLn rest


-- Function to check if a team name exists in the list
teamExists :: String -> [Team] -> Bool
teamExists teamName teams = any (\team -> name team == teamName) teams


-- Function to simulate a competition and determine the winner
simulateCompetition :: Team -> Team -> CompetitionResults -> IO CompetitionResults
simulateCompetition team1 team2 results = do
    randomResult <- (randomRIO (1, 2) :: IO Int)
    let hasTeam1Won = randomResult == 1
    if hasTeam1Won
        then do
            putStrLn (name team1 ++ " wins the competition! + 30 points")
        else do
            putStrLn (name team2 ++ " wins the competition! + 30 points")
    let updatedResults = updateCompetitionResults results (name team1) hasTeam1Won
    return updatedResults   
        
main = do
    let originalFilePath = "app/teams.txt"
    let secondFilePath = "app/competitions.txt"
    teams <- readTeamFromFile originalFilePath
    competetions <- readCompetitionFromFile secondFilePath
    let results = emptyCompetitionResults teams
    putStrLn "Choose an option:"
    putStrLn "1: Look at teams ranking"
    putStrLn "2: Look at competitins"
    putStrLn "3: Make a competetion!"
    putStrLn "4: Quit"
    putStrLn "Enter your choice:"
    option <- getLine
    case (read option :: Int) of
        1 -> do
            putStrLn "Here is the list of competitions"
            let sortedTeams = sortBy (flip $ comparing teamRating) teams
            printListLn sortedTeams
        2 -> do
            putStrLn "Here is the list of competitions"
            printListLn competetions
        3 -> do
            putStrLn "Enter first team name: "
            teamOneName <- getLine
            putStrLn "Enter second team name: "
            teamTwoName <- getLine
            
            if teamExists teamOneName teams && teamExists teamTwoName teams
        		then do
            		let team1 = head [team | team <- teams, name team == teamOneName]
            		let team2 = head [team | team <- teams, name team == teamTwoName]
            		putStrLn "Both teams exist in the list."
            		updatedResults <- simulateCompetition team1 team2 results
            		let updatedCompetitionList = mapToList updatedResults
            		appendCompetitionsToFile secondFilePath updatedCompetitionList
        	else putStrLn "At least one of the teams does not exist in the list."
        4 -> do
            putStrLn "Exit :>"

