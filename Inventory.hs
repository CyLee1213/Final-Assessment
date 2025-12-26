module Inventory where

import Types
import Data.List (find, deleteBy)

-- | Add a new product to inventory
addProduct :: String -> Double -> Int -> String -> AppState -> OpResult (Product, AppState)
addProduct pName price stock cat state
  | null pName = Failure "Product name cannot be empty"
  | price <= 0 = Failure "Price must be positive"
  | stock < 0  = Failure "Stock cannot be negative"
  | otherwise  = 
      let newProd = Product 
            { productId = ProductId (nextProdId state)
            , name = pName
            , pricePerUnit = price
            , stockQuantity = stock
            , category = cat
            }
          newState = state 
            { products = newProd : products state
            , nextProdId = nextProdId state + 1
            }
      in Success (newProd, newState)

-- | Find a product by ID
findProduct :: ProductId -> AppState -> Maybe Product
findProduct pid state = find (\p -> productId p == pid) (products state)

-- | Update product information
updateProduct :: ProductId -> (Product -> Product) -> AppState -> OpResult AppState
updateProduct pid updateFn state =
  case findProduct pid state of
    Nothing -> Failure $ "Product " ++ show pid ++ " not found"
    Just prod -> 
      let updatedProd = updateFn prod
          updatedProds = map (\p -> if productId p == pid then updatedProd else p) 
                            (products state)
      in Success $ state { products = updatedProds }

-- | Update stock quantity
updateStock :: ProductId -> Int -> AppState -> OpResult AppState
updateStock pid newStock state
  | newStock < 0 = Failure "Stock cannot be negative"
  | otherwise = updateProduct pid (\p -> p { stockQuantity = newStock }) state

-- | Update price
updatePrice :: ProductId -> Double -> AppState -> OpResult AppState
updatePrice pid newPrice state
  | newPrice <= 0 = Failure "Price must be positive"
  | otherwise = updateProduct pid (\p -> p { pricePerUnit = newPrice }) state

-- | Update product name
updateName :: ProductId -> String -> AppState -> OpResult AppState
updateName pid newName state
  | null newName = Failure "Name cannot be empty"
  | otherwise = updateProduct pid (\p -> p { name = newName }) state

-- | Delete a product from inventory
deleteProduct :: ProductId -> AppState -> OpResult AppState
deleteProduct pid state =
  case findProduct pid state of
    Nothing -> Failure $ "Product " ++ show pid ++ " not found"
    Just prod ->
      let newProds = deleteBy (\p1 p2 -> productId p1 == productId p2) prod (products state)
      in Success $ state { products = newProds }

-- | Get all products
getAllProducts :: AppState -> [Product]
getAllProducts = products

-- | Get products by category
getProductsByCategory :: String -> AppState -> [Product]
getProductsByCategory cat state = 
  filter (\p -> category p == cat) (products state)

-- | Get low stock products (below threshold)
getLowStockProducts :: Int -> AppState -> [Product]
getLowStockProducts threshold state = 
  filter (\p -> stockQuantity p <= threshold) (products state)

-- | Check if product has sufficient stock
hasSufficientStock :: ProductId -> Int -> AppState -> Bool
hasSufficientStock pid qty state =
  case findProduct pid state of
    Nothing -> False
    Just prod -> stockQuantity prod >= qty

-- | Decrease stock (used when making sales)
decreaseStock :: ProductId -> Int -> AppState -> OpResult AppState
decreaseStock pid qty state =
  case findProduct pid state of
    Nothing -> Failure $ "Product " ++ show pid ++ " not found"
    Just prod ->
      if stockQuantity prod < qty
        then Failure $ "Insufficient stock. Available: " ++ show (stockQuantity prod)
        else updateStock pid (stockQuantity prod - qty) state