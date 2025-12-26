module Sales where

import Types
import Inventory (findProduct, decreaseStock)
import Data.Time (UTCTime)

-- | Register a new sale
registerSale :: ProductId -> Int -> UTCTime -> AppState -> OpResult (Sale, AppState)
registerSale pid qty time state = do
  -- Find the product
  prod <- case findProduct pid state of
    Nothing -> Failure $ "Product " ++ show pid ++ " not found"
    Just p -> Success p
  
  -- Check stock
  if stockQuantity prod < qty
    then Failure $ "Insufficient stock. Available: " ++ show (stockQuantity prod)
    else do
      -- Calculate revenue
      let rev = fromIntegral qty * pricePerUnit prod
      
      -- Create sale record
      let newSale = Sale
            { saleId = nextSaleId state
            , soldProduct = pid
            , quantitySold = qty
            , saleTime = time
            , revenue = rev
            }
      
      -- Decrease stock
      stateAfterStock <- decreaseStock pid qty state
      
      -- Add sale to state
      let finalState = stateAfterStock
            { sales = newSale : sales stateAfterStock
            , nextSaleId = nextSaleId stateAfterStock + 1
            }
      
      Success (newSale, finalState)

-- | Get all sales
getAllSales :: AppState -> [Sale]
getAllSales = sales

-- | Get sales for a specific product
getSalesByProduct :: ProductId -> AppState -> [Sale]
getSalesByProduct pid state = 
  filter (\s -> soldProduct s == pid) (sales state)

-- | Get recent sales (last n sales)
getRecentSales :: Int -> AppState -> [Sale]
getRecentSales n state = take n (sales state)

-- | Calculate total quantity sold for a product
totalQuantitySold :: ProductId -> AppState -> Int
totalQuantitySold pid state = 
  sum $ map quantitySold $ getSalesByProduct pid state

-- | Calculate total revenue for a specific product
totalRevenueByProduct :: ProductId -> AppState -> Double
totalRevenueByProduct pid state =
  sum $ map revenue $ getSalesByProduct pid state

-- | Get number of sales for a product
salesCountByProduct :: ProductId -> AppState -> Int
salesCountByProduct pid state =
  length $ getSalesByProduct pid state

-- | Check if any sales exist for a product
hasSales :: ProductId -> AppState -> Bool
hasSales pid state = not $ null $ getSalesByProduct pid state