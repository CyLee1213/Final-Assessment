{-# LANGUAGE DeriveGeneric #-}

module Types where

import Data.Time (UTCTime)
import GHC.Generics (Generic)

-- | Newtype wrapper for Product IDs
newtype ProductId = ProductId Int
  deriving (Eq, Ord, Generic)

instance Show ProductId where
  show (ProductId n) = "P" ++ show n

-- | Product data type with all relevant fields
data Product = Product
  { productId     :: ProductId
  , name          :: String
  , pricePerUnit  :: Double
  , stockQuantity :: Int
  , category      :: String
  } deriving (Eq, Generic)

instance Show Product where
  show p = name p ++ " (ID: " ++ show (productId p) ++ ")"

-- | Sale record
data Sale = Sale
  { saleId       :: Int
  , soldProduct  :: ProductId
  , quantitySold :: Int
  , saleTime     :: UTCTime
  , revenue      :: Double
  } deriving (Eq, Show, Generic)

-- | Application state containing all data
data AppState = AppState
  { products     :: [Product]
  , sales        :: [Sale]
  , nextProdId   :: Int
  , nextSaleId   :: Int
  } deriving (Show, Generic)

-- | Result type for operations that can fail
data OpResult a 
  = Success a
  | Failure String
  deriving (Show, Eq)

instance Functor OpResult where
  fmap f (Success a) = Success (f a)
  fmap _ (Failure s) = Failure s

instance Applicative OpResult where
  pure = Success
  (Success f) <*> (Success a) = Success (f a)
  (Failure s) <*> _ = Failure s
  _ <*> (Failure s) = Failure s

instance Monad OpResult where
  (Success a) >>= f = f a
  (Failure s) >>= _ = Failure s

-- | Type class for displayable entities
class Display a where
  display :: a -> String
  displayHeader :: a -> String
  displayList :: [a] -> String
  displayList [] = "No items to display"
  displayList xs = displayHeader (head xs) ++ "\n" ++ 
                   replicate 80 '-' ++ "\n" ++
                   unlines (map display xs)

instance Display Product where
  displayHeader _ = padRight 6 "ID" ++ padRight 25 "Name" ++ 
                    padRight 12 "Price" ++ padRight 10 "Stock" ++ 
                    padRight 15 "Category"
    where padRight n s = take n (s ++ repeat ' ')
  
  display p = padRight 6 (show $ productId p) ++ 
              padRight 25 (take 24 $ name p) ++
              padRight 12 ("$" ++ show (pricePerUnit p)) ++ 
              padRight 10 (show $ stockQuantity p) ++ 
              padRight 15 (category p)
    where padRight n s = take n (s ++ repeat ' ')

instance Display Sale where
  displayHeader _ = padRight 8 "Sale ID" ++ padRight 8 "Prod ID" ++ 
                    padRight 10 "Quantity" ++ padRight 12 "Revenue" ++ 
                    padRight 25 "Time"
    where padRight n s = take n (s ++ repeat ' ')
  
  display s = padRight 8 (show $ saleId s) ++ 
              padRight 8 (show $ soldProduct s) ++
              padRight 10 (show $ quantitySold s) ++ 
              padRight 12 ("$" ++ show (revenue s)) ++ 
              padRight 25 (take 24 $ show $ saleTime s)
    where padRight n s = take n (s ++ repeat ' ')

-- | Initial empty state
emptyState :: AppState
emptyState = AppState [] [] 1 1