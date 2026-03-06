module Main where

import Data.List (intercalate, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Time (Day, UTCTime, defaultTimeLocale, formatTime, getCurrentTime, utctDay)
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (getArgs)
import Text.Read (readMaybe)

data Priority = Low | Normal | High | Critical
  deriving (Eq, Ord, Read, Show, Enum, Bounded)

data Task = Task
  { taskId :: Int,
    title :: String,
    priority :: Priority,
    createdAt :: UTCTime,
    dueDate :: Maybe Day,
    doneAt :: Maybe UTCTime
  }
  deriving (Read, Show)

data DB = DB
  { tasks :: [Task]
  }
  deriving (Read, Show)

emptyDB :: DB
emptyDB = DB []

main :: IO ()
main = do
  args <- getArgs
  dbPath <- getDBPath
  db <- loadDB dbPath
  case args of
    [] -> renderHelp
    "help" : _ -> renderHelp
    "add" : rest -> cmdAdd dbPath db rest
    "list" : rest -> cmdList db rest
    "done" : rest -> cmdDone dbPath db rest
    "remove" : rest -> cmdRemove dbPath db rest
    "today" : _ -> cmdToday db
    "stats" : _ -> cmdStats db
    _ -> do
      putStrLn (color Red "Comando desconhecido.")
      renderHelp

cmdAdd :: FilePath -> DB -> [String] -> IO ()
cmdAdd dbPath db args =
  case parseAddArgs args of
    Left err -> putStrLn (color Red err)
    Right (p, maybeDue, taskTitle) -> do
      now <- getCurrentTime
      let newTask =
            Task
              { taskId = nextTaskId (tasks db),
                title = taskTitle,
                priority = p,
                createdAt = now,
                dueDate = maybeDue,
                doneAt = Nothing
              }
          newDB = db {tasks = tasks db ++ [newTask]}
      saveDB dbPath newDB
      putStrLn (color Green ("Tarefa criada (#" ++ show (taskId newTask) ++ "): " ++ title newTask))

cmdList :: DB -> [String] -> IO ()
cmdList db args = do
  let mode = if null args then "open" else head args
      selected =
        case mode of
          "all" -> tasks db
          "done" -> filter isDone (tasks db)
          _ -> filter (not . isDone) (tasks db)
      ordered = sortOn sortKey selected
  if null ordered
    then putStrLn (color Yellow "Nenhuma tarefa nesse filtro.")
    else mapM_ printTask ordered
  where
    sortKey t = (Down (priorityScore (priority t)), dueDate t, taskId t)

cmdDone :: FilePath -> DB -> [String] -> IO ()
cmdDone dbPath db args =
  case args of
    idText : _ ->
      case readMaybe idText of
        Nothing -> putStrLn (color Red "Use: dayflow done <id>")
        Just wantedId -> do
          now <- getCurrentTime
          let result = markDone wantedId now (tasks db)
          case result of
            NotFound -> putStrLn (color Red "ID nao encontrado.")
            AlreadyDone updated -> do
              saveDB dbPath db {tasks = updated}
              putStrLn (color Yellow "Essa tarefa ja estava concluida.")
            MarkedDone updated -> do
              saveDB dbPath db {tasks = updated}
              putStrLn (color Green "Tarefa concluida. Bom trabalho.")
    _ -> putStrLn (color Red "Use: dayflow done <id>")

cmdRemove :: FilePath -> DB -> [String] -> IO ()
cmdRemove dbPath db args =
  case args of
    idText : _ ->
      case readMaybe idText of
        Nothing -> putStrLn (color Red "Use: dayflow remove <id>")
        Just wantedId -> do
          let oldCount = length (tasks db)
              kept = filter ((/= wantedId) . taskId) (tasks db)
          if length kept == oldCount
            then putStrLn (color Red "ID nao encontrado.")
            else do
              saveDB dbPath db {tasks = kept}
              putStrLn (color Green "Tarefa removida.")
    _ -> putStrLn (color Red "Use: dayflow remove <id>")

cmdToday :: DB -> IO ()
cmdToday db = do
  now <- getCurrentTime
  let today = utctDay now
      openTasks = filter (not . isDone) (tasks db)
      top = take 5 (sortOn todaySortKey openTasks)
      overdue = filter (isOverdue today) openTasks
      doneTodayCount = length (filter (doneOn today) (tasks db))
      streak = computeStreak today (tasks db)

  putStrLn (color Cyan "\n=== DAYFLOW | BRIEFING DE HOJE ===")
  putStrLn ("Pendentes: " ++ show (length openTasks) ++ " | Concluidas hoje: " ++ show doneTodayCount)
  putStrLn ("Overdue: " ++ show (length overdue) ++ " | Streak: " ++ show streak ++ " dia(s)")
  putStrLn ""

  if null top
    then putStrLn (color Yellow "Sem tarefas pendentes. Hora de planejar a proxima meta.")
    else do
      putStrLn (color Magenta "Top 5 prioridades:")
      mapM_ printTask top

  putStrLn ""
  putStrLn (motivation streak)
  where
    todaySortKey t = (Down (priorityScore (priority t)), dueDate t, taskId t)

cmdStats :: DB -> IO ()
cmdStats db = do
  let allTasks = tasks db
      total = length allTasks
      doneN = length (filter isDone allTasks)
      openN = total - doneN
      rate :: Double
      rate = if total == 0 then 0 else fromIntegral doneN * 100 / fromIntegral total
      criticalOpen = length (filter (\t -> priority t == Critical && not (isDone t)) allTasks)
  putStrLn (color Cyan "\n=== DAYFLOW | ESTATISTICAS ===")
  putStrLn ("Total: " ++ show total)
  putStrLn ("Abertas: " ++ show openN)
  putStrLn ("Concluidas: " ++ show doneN)
  putStrLn ("Taxa de conclusao: " ++ showFixed1 rate ++ "%")
  putStrLn ("Criticas pendentes: " ++ show criticalOpen)

parseAddArgs :: [String] -> Either String (Priority, Maybe Day, String)
parseAddArgs args =
  case args of
    [] -> Left "Use: dayflow add <prioridade: 1-4> [--due AAAA-MM-DD] <titulo>"
    pText : rest ->
      case parsePriority pText of
        Nothing -> Left "Prioridade invalida. Use 1(Low), 2(Normal), 3(High), 4(Critical)."
        Just p ->
          let (maybeDue, titleParts) = parseDue rest
           in if null titleParts
                then Left "Titulo da tarefa nao pode ficar vazio."
                else Right (p, maybeDue, intercalate " " titleParts)

parseDue :: [String] -> (Maybe Day, [String])
parseDue ("--due" : dateText : rest) = (readMaybe dateText, rest)
parseDue xs = (Nothing, xs)

parsePriority :: String -> Maybe Priority
parsePriority "1" = Just Low
parsePriority "2" = Just Normal
parsePriority "3" = Just High
parsePriority "4" = Just Critical
parsePriority _ = Nothing

priorityScore :: Priority -> Int
priorityScore Low = 1
priorityScore Normal = 2
priorityScore High = 3
priorityScore Critical = 4

nextTaskId :: [Task] -> Int
nextTaskId [] = 1
nextTaskId ts = maximum (map taskId ts) + 1

data DoneResult = NotFound | AlreadyDone [Task] | MarkedDone [Task]

markDone :: Int -> UTCTime -> [Task] -> DoneResult
markDone wantedId now ts =
  case break ((== wantedId) . taskId) ts of
    (_, []) -> NotFound
    (before, t : after)
      | isDone t -> AlreadyDone (before ++ (t : after))
      | otherwise -> MarkedDone (before ++ (t {doneAt = Just now} : after))

isDone :: Task -> Bool
isDone = maybe False (const True) . doneAt

doneOn :: Day -> Task -> Bool
doneOn day t = maybe False ((== day) . utctDay) (doneAt t)

isOverdue :: Day -> Task -> Bool
isOverdue today t =
  case dueDate t of
    Nothing -> False
    Just d -> d < today

computeStreak :: Day -> [Task] -> Int
computeStreak today ts = countBackward today
  where
    doneDays = uniqueDays (map utctDay (foldr collectDone [] ts))
    collectDone t acc = case doneAt t of
      Nothing -> acc
      Just dt -> dt : acc

    countBackward day =
      if day `elem` doneDays
        then 1 + countBackward (pred day)
        else 0

uniqueDays :: [Day] -> [Day]
uniqueDays = foldr addUnique []
  where
    addUnique x acc = if x `elem` acc then acc else x : acc

printTask :: Task -> IO ()
printTask t = do
  putStrLn $
    "["
      ++ show (taskId t)
      ++ "] "
      ++ badge (priority t)
      ++ " "
      ++ title t
      ++ dueSuffix (dueDate t)
      ++ statusSuffix (doneAt t)

badge :: Priority -> String
badge Low = color Blue "LOW"
badge Normal = color Green "NORMAL"
badge High = color Yellow "HIGH"
badge Critical = color Red "CRITICAL"

dueSuffix :: Maybe Day -> String
dueSuffix Nothing = ""
dueSuffix (Just d) = " | due " ++ formatDay d

statusSuffix :: Maybe UTCTime -> String
statusSuffix Nothing = ""
statusSuffix (Just ts) = " | done " ++ formatTime defaultTimeLocale "%Y-%m-%d" ts

formatDay :: Day -> String
formatDay = formatTime defaultTimeLocale "%Y-%m-%d"

motivation :: Int -> String
motivation streak
  | streak >= 10 = color Green "Modo lenda: 10+ dias de consistencia."
  | streak >= 5 = color Cyan "Voce esta em alta. Mantem o ritmo."
  | streak >= 1 = color Yellow "Streak ativo. Fecha mais uma hoje."
  | otherwise = color Magenta "Hoje eh um otimo dia para reiniciar sua sequencia."

showFixed1 :: Double -> String
showFixed1 x =
  let scaled = (fromIntegral (round (x * 10)) :: Double) / 10
   in show scaled

data AnsiColor = Red | Green | Yellow | Blue | Magenta | Cyan

color :: AnsiColor -> String -> String
color c s = code c ++ s ++ "\ESC[0m"
  where
    code Red = "\ESC[31m"
    code Green = "\ESC[32m"
    code Yellow = "\ESC[33m"
    code Blue = "\ESC[34m"
    code Magenta = "\ESC[35m"
    code Cyan = "\ESC[36m"

getDBPath :: IO FilePath
getDBPath = do
  home <- getHomeDirectory
  pure (home ++ "\\.dayflow.db")

loadDB :: FilePath -> IO DB
loadDB path = do
  exists <- doesFileExist path
  if not exists
    then pure emptyDB
    else do
      content <- readFile path
      pure $ fromMaybe emptyDB (readMaybe content)

saveDB :: FilePath -> DB -> IO ()
saveDB path db = writeFile path (show db)

renderHelp :: IO ()
renderHelp = do
  putStrLn (color Cyan "\nDAYFLOW - seu cockpit de produtividade no terminal")
  putStrLn ""
  putStrLn "Comandos:"
  putStrLn "  dayflow add <1-4> [--due AAAA-MM-DD] <titulo>"
  putStrLn "  dayflow list [open|done|all]"
  putStrLn "  dayflow done <id>"
  putStrLn "  dayflow remove <id>"
  putStrLn "  dayflow today"
  putStrLn "  dayflow stats"
  putStrLn "  dayflow help"
  putStrLn ""
  putStrLn "Prioridades: 1=Low, 2=Normal, 3=High, 4=Critical"
