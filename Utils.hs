module Utils where

import Types
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

-- | Print with colors (ANSI codes)
data Color = Red | Green | Yellow | Blue | Cyan | Reset

colorCode :: Color -> String
colorCode Red    = "\ESC[31m"
colorCode Green  = "\ESC[32m"
colorCode Yellow = "\ESC[33m"
colorCode Blue   = "\ESC[34m"
colorCode Cyan   = "\ESC[36m"
colorCode Reset  = "\ESC[0m"

colorPrint :: Color -> String -> IO ()
colorPrint color text = putStrLn $ colorCode color ++ text ++ colorCode Reset

-- | Display functions with formatting
printHeader :: String -> IO ()
printHeader title = do
  let line = replicate 80 '='
  putStrLn ""
  putStrLn line
  putStrLn $ "  " ++ title
  putStrLn line

printSubHeader :: String -> IO ()
printSubHeader title = do
  putStrLn ""
  colorPrint Cyan $ "--- " ++ title ++ " ---"
  putStrLn ""

printSuccess :: String -> IO ()
printSuccess = colorPrint Green

printError :: String -> IO ()
printError = colorPrint Red

printWarning :: String -> IO ()
printWarning = colorPrint Yellow

-- | Input helpers with validation
prompt :: String -> IO String
prompt msg = do
  putStr $ msg ++ ": "
  hFlush stdout
  getLine

promptInt :: String -> IO (Maybe Int)
promptInt msg = do
  input <- prompt msg
  return $ readMaybe input

promptDouble :: String -> IO (Maybe Double)
promptDouble msg = do
  input <- prompt msg
  return $ readMaybe input

promptWithDefault :: String -> String -> IO String
promptWithDefault msg def = do
  putStr $ msg ++ " [" ++ def ++ "]: "
  hFlush stdout
  input <- getLine
  return $ if null input then def else input

-- | Menu helper
printMenu :: [(String, String)] -> IO ()
printMenu options = do
  mapM_ (\(key, desc) -> putStrLn $ "  " ++ key ++ ") " ++ desc) options
  putStrLn ""

-- | Wait for user to press enter
waitForEnter :: IO ()
waitForEnter = do
  putStrLn ""
  putStr "Press ENTER to continue..."
  hFlush stdout
  _ <- getLine
  return ()

-- | Clear screen (works on most terminals)
clearScreen :: IO ()
clearScreen = putStr "\ESC[2J\ESC[H"

-- | Parse ProductId from string
parseProductId :: String -> Maybe ProductId
parseProductId s = 
  case s of
    'P':rest -> ProductId <$> readMaybe rest
    _ -> ProductId <$> readMaybe s

-- | Format currency
formatCurrency :: Double -> String
formatCurrency x = "$" ++ show (roundTo 2 x)
  where
    roundTo n f = fromIntegral (round $ f * (10^n)) / (10^n)

-- | Pretty print OpResult
printOpResult :: OpResult String -> IO ()
printOpResult (Success msg) = printSuccess $ "✓ " ++ msg
printOpResult (Failure msg) = printError $ "✗ " ++ msg