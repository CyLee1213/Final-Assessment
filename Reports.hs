module Reports where

import Types
import Inventory (getLowStockProducts, findProduct)
import Data.List (sortBy)
import Data.Ord (comparing, Down(..))

-- | Calculate total revenue from all sales
calculateTotalRevenue :: AppState -> Double
calculateTotalRevenue state = sum $ map revenue (sales state)

-- | Calculate total inventory value (price * quantity for all products)
calculateInventoryValue :: AppState -> Double
calculateInventoryValue state = 
  sum $ map (\p -> pricePerUnit p * fromIntegral (stockQuantity p)) (products state)

-- | Generate low stock report
lowStockReport :: Int -> AppState -> [(Product, Int)]
lowStockReport threshold state = 
  let lowStock = getLowStockProducts threshold state
  in map (\p -> (p, stockQuantity p)) lowStock

-- | Get top selling products by quantity
topSellingByQuantity :: Int -> AppState -> [(ProductId, Int, String)]
topSellingByQuantity n state =
  let salesByProduct = foldr accum [] (sales state)
      accum sale acc = 
        case lookup (soldProduct sale) acc of
          Nothing -> (soldProduct sale, quantitySold sale) : acc
          Just qty -> (soldProduct sale, qty + quantitySold sale) : 
                     filter (\(pid, _) -> pid /= soldProduct sale) acc
      sorted = sortBy (comparing (Down . snd)) salesByProduct
      withNames = map (\(pid, qty) -> 
        case findProduct pid state of
          Nothing -> (pid, qty, "Unknown")
          Just p -> (pid, qty, name p)
        ) (take n sorted)
  in withNames

-- | Get top selling products by revenue
topSellingByRevenue :: Int -> AppState -> [(ProductId, Double, String)]
topSellingByRevenue n state =
  let salesByProduct = foldr accum [] (sales state)
      accum sale acc = 
        case lookup (soldProduct sale) acc of
          Nothing -> (soldProduct sale, revenue sale) : acc
          Just rev -> (soldProduct sale, rev + revenue sale) : 
                     filter (\(pid, _) -> pid /= soldProduct sale) acc
      sorted = sortBy (comparing (Down . snd)) salesByProduct
      withNames = map (\(pid, rev) -> 
        case findProduct pid state of
          Nothing -> (pid, rev, "Unknown")
          Just p -> (pid, rev, name p)
        ) (take n sorted)
  in withNames

-- | Calculate average sale value
averageSaleValue :: AppState -> Double
averageSaleValue state =
  let salesList = sales state
      totalRev = sum $ map revenue salesList
      count = length salesList
  in if count == 0 then 0.0 else totalRev / fromIntegral count

-- | Inventory statistics data type
data InventoryStats = InventoryStats
  { totalProducts :: Int
  , totalStock :: Int
  , avgPrice :: Double
  , inventoryValue :: Double
  } deriving (Show)

-- | Get inventory statistics
getInventoryStats :: AppState -> InventoryStats
getInventoryStats state =
  let prods = products state
      count = length prods
      stock = sum $ map stockQuantity prods
      avgP = if count == 0 then 0.0 
             else sum (map pricePerUnit prods) / fromIntegral count
      invVal = calculateInventoryValue state
  in InventoryStats count stock avgP invVal

-- | Sales statistics data type
data SalesStats = SalesStats
  { totalSales :: Int
  , totalRevenue :: Double
  , totalItemsSold :: Int
  , avgSaleValue :: Double
  } deriving (Show)

-- | Get sales statistics
getSalesStats :: AppState -> SalesStats
getSalesStats state =
  let salesList = sales state
      count = length salesList
      rev = sum $ map revenue salesList
      items = sum $ map quantitySold salesList
      avgVal = if count == 0 then 0.0 else rev / fromIntegral count
  in SalesStats count rev items avgVal

-- | Get products that have never been sold
unsoldProducts :: AppState -> [Product]
unsoldProducts state =
  let soldProductIds = map soldProduct (sales state)
      allProds = products state
  in filter (\p -> productId p `notElem` soldProductIds) allProds

-- | Calculate inventory turnover rate
inventoryTurnoverRate :: AppState -> Double
inventoryTurnoverRate state =
  let totalSold = sum $ map quantitySold (sales state)
      avgInventory = fromIntegral (sum $ map stockQuantity (products state)) / 
                     fromIntegral (max 1 (length $ products state))
  in if avgInventory == 0 then 0.0 
     else fromIntegral totalSold / avgInventory

-- | Get category-wise sales breakdown
categoryRevenue :: AppState -> [(String, Double)]
categoryRevenue state =
  let prods = products state
      salesList = sales state
      revenueByCategory cat = 
        sum [revenue s | s <- salesList, 
             Just p <- [findProduct (soldProduct s) state],
             category p == cat]
      categories = foldr (\p acc -> if category p `elem` acc 
                                    then acc 
                                    else category p : acc) [] prods
  in map (\cat -> (cat, revenueByCategory cat)) categories