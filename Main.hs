module Main where

import Types
import Inventory
import Sales
import Reports
import Utils
import Data.Time (getCurrentTime)
import Data.List (sortBy)
import Data.Ord (comparing)
import Control.Monad (when)
import Text.Read (readMaybe)

main :: IO ()
main = do
  clearScreen
  printHeader "INVENTORY & SALES MANAGEMENT SYSTEM"
  putStrLn "  Welcome! Loading sample data..."
  putStrLn ""
  let initialState = loadSampleData emptyState
  mainMenu initialState

-- | Main menu loop
mainMenu :: AppState -> IO ()
mainMenu state = do
  clearScreen
  printHeader "MAIN MENU"
  printMenu
    [ ("1", "Inventory Management")
    , ("2", "Sales Management")
    , ("3", "Reports & Analytics")
    , ("4", "View All Products")
    , ("5", "View All Sales")
    , ("0", "Exit")
    ]
  
  choice <- prompt "Select option"
  case choice of
    "1" -> inventoryMenu state >>= mainMenu
    "2" -> salesMenu state >>= mainMenu
    "3" -> reportsMenu state >>= mainMenu
    "4" -> viewAllProducts state >> waitForEnter >> mainMenu state
    "5" -> viewAllSales state >> waitForEnter >> mainMenu state
    "0" -> do
      printSuccess "Thank you for using the Inventory Management System!"
      putStrLn ""
    _ -> do
      printError "Invalid option. Please try again."
      waitForEnter
      mainMenu state

-- | Inventory Management submenu
inventoryMenu :: AppState -> IO AppState
inventoryMenu state = do
  clearScreen
  printHeader "INVENTORY MANAGEMENT"
  printMenu
    [ ("1", "Add New Product")
    , ("2", "Update Product")
    , ("3", "Delete Product")
    , ("4", "View Products by Category")
    , ("5", "Search Product")
    , ("0", "Back to Main Menu")
    ]
  
  choice <- prompt "Select option"
  case choice of
    "1" -> addProductFlow state >>= inventoryMenu
    "2" -> updateProductFlow state >>= inventoryMenu
    "3" -> deleteProductFlow state >>= inventoryMenu
    "4" -> viewByCategory state >> waitForEnter >> inventoryMenu state
    "5" -> searchProductFlow state >> waitForEnter >> inventoryMenu state
    "0" -> return state
    _ -> do
      printError "Invalid option."
      waitForEnter
      inventoryMenu state

-- | Sales Management submenu
salesMenu :: AppState -> IO AppState
salesMenu state = do
  clearScreen
  printHeader "SALES MANAGEMENT"
  printMenu
    [ ("1", "Register New Sale")
    , ("2", "View Recent Sales")
    , ("3", "View Sales by Product")
    , ("0", "Back to Main Menu")
    ]
  
  choice <- prompt "Select option"
  case choice of
    "1" -> registerSaleFlow state >>= salesMenu
    "2" -> viewRecentSalesFlow state >> waitForEnter >> salesMenu state
    "3" -> viewSalesByProductFlow state >> waitForEnter >> salesMenu state
    "0" -> return state
    _ -> do
      printError "Invalid option."
      waitForEnter
      salesMenu state

-- | Reports & Analytics submenu
reportsMenu :: AppState -> IO AppState
reportsMenu state = do
  clearScreen
  printHeader "REPORTS & ANALYTICS"
  printMenu
    [ ("1", "Sales Statistics")
    , ("2", "Inventory Statistics")
    , ("3", "Low Stock Alert")
    , ("4", "Top Selling Products")
    , ("5", "Revenue Analysis")
    , ("0", "Back to Main Menu")
    ]
  
  choice <- prompt "Select option"
  case choice of
    "1" -> showSalesStats state >> waitForEnter >> reportsMenu state
    "2" -> showInventoryStats state >> waitForEnter >> reportsMenu state
    "3" -> showLowStock state >> waitForEnter >> reportsMenu state
    "4" -> showTopSelling state >> waitForEnter >> reportsMenu state
    "5" -> showRevenueAnalysis state >> waitForEnter >> reportsMenu state
    "0" -> return state
    _ -> do
      printError "Invalid option."
      waitForEnter
      reportsMenu state

-- | Add Product Flow
addProductFlow :: AppState -> IO AppState
addProductFlow state = do
  printSubHeader "Add New Product"
  
  pName <- prompt "Product name"
  priceInput <- promptDouble "Price per unit"
  stockInput <- promptInt "Initial stock quantity"
  cat <- promptWithDefault "Category" "General"
  
  case (priceInput, stockInput) of
    (Just price, Just stock) ->
      case addProduct pName price stock cat state of
        Success (prod, newState) -> do
          printSuccess $ "Product added successfully: " ++ name prod
          return newState
        Failure msg -> do
          printError msg
          waitForEnter
          return state
    _ -> do
      printError "Invalid input. Please enter valid numbers."
      waitForEnter
      return state

-- | Update Product Flow
updateProductFlow :: AppState -> IO AppState
updateProductFlow state = do
  printSubHeader "Update Product"
  
  when (null $ products state) $ do
    printWarning "No products in inventory."
    waitForEnter
  
  pidStr <- prompt "Enter Product ID (e.g., P1)"
  case parseProductId pidStr of
    Nothing -> do
      printError "Invalid Product ID format."
      waitForEnter
      return state
    Just pid -> 
      case findProduct pid state of
        Nothing -> do
          printError $ "Product " ++ show pid ++ " not found."
          waitForEnter
          return state
        Just prod -> do
          putStrLn $ "\nCurrent: " ++ display prod
          putStrLn ""
          printMenu
            [ ("1", "Update Name")
            , ("2", "Update Price")
            , ("3", "Update Stock")
            , ("0", "Cancel")
            ]
          
          choice <- prompt "Select what to update"
          case choice of
            "1" -> do
              newName <- prompt "New name"
              case updateName pid newName state of
                Success newState -> do
                  printSuccess "Name updated successfully."
                  return newState
                Failure msg -> do
                  printError msg
                  waitForEnter
                  return state
            "2" -> do
              newPriceInput <- promptDouble "New price"
              case newPriceInput of
                Just newPrice ->
                  case updatePrice pid newPrice state of
                    Success newState -> do
                      printSuccess "Price updated successfully."
                      return newState
                    Failure msg -> do
                      printError msg
                      waitForEnter
                      return state
                Nothing -> do
                  printError "Invalid price."
                  waitForEnter
                  return state
            "3" -> do
              newStockInput <- promptInt "New stock quantity"
              case newStockInput of
                Just newStock ->
                  case updateStock pid newStock state of
                    Success newState -> do
                      printSuccess "Stock updated successfully."
                      return newState
                    Failure msg -> do
                      printError msg
                      waitForEnter
                      return state
                Nothing -> do
                  printError "Invalid stock quantity."
                  waitForEnter
                  return state
            _ -> return state

-- | Delete Product Flow
deleteProductFlow :: AppState -> IO AppState
deleteProductFlow state = do
  printSubHeader "Delete Product"
  
  pidStr <- prompt "Enter Product ID to delete (e.g., P1)"
  case parseProductId pidStr of
    Nothing -> do
      printError "Invalid Product ID format."
      waitForEnter
      return state
    Just pid ->
      case findProduct pid state of
        Nothing -> do
          printError $ "Product " ++ show pid ++ " not found."
          waitForEnter
          return state
        Just prod -> do
          putStrLn $ "\n" ++ display prod
          confirm <- prompt "\nAre you sure you want to delete this product? (yes/no)"
          if confirm `elem` ["yes", "y", "Y", "YES"]
            then case deleteProduct pid state of
              Success newState -> do
                printSuccess "Product deleted successfully."
                return newState
              Failure msg -> do
                printError msg
                waitForEnter
                return state
            else do
              printWarning "Deletion cancelled."
              waitForEnter
              return state

-- | Register Sale Flow
registerSaleFlow :: AppState -> IO AppState
registerSaleFlow state = do
  printSubHeader "Register New Sale"
  
  pidStr <- prompt "Enter Product ID (e.g., P1)"
  case parseProductId pidStr of
    Nothing -> do
      printError "Invalid Product ID format."
      waitForEnter
      return state
    Just pid ->
      case findProduct pid state of
        Nothing -> do
          printError $ "Product " ++ show pid ++ " not found."
          waitForEnter
          return state
        Just prod -> do
          putStrLn $ "\nProduct: " ++ name prod
          putStrLn $ "Price: " ++ formatCurrency (pricePerUnit prod)
          putStrLn $ "Available Stock: " ++ show (stockQuantity prod)
          putStrLn ""
          
          qtyInput <- promptInt "Quantity to sell"
          case qtyInput of
            Nothing -> do
              printError "Invalid quantity."
              waitForEnter
              return state
            Just qty -> do
              currentTime <- getCurrentTime
              case registerSale pid qty currentTime state of
                Success (sale, newState) -> do
                  printSuccess "Sale registered successfully!"
                  putStrLn $ "Revenue: " ++ formatCurrency (revenue sale)
                  putStrLn $ "Remaining Stock: " ++ 
                    show (stockQuantity prod - qty)
                  return newState
                Failure msg -> do
                  printError msg
                  waitForEnter
                  return state

-- | View functions
viewAllProducts :: AppState -> IO ()
viewAllProducts state = do
  printSubHeader "All Products"
  let prods = sortBy (comparing productId) (products state)
  if null prods
    then printWarning "No products in inventory."
    else putStrLn $ displayList prods

viewAllSales :: AppState -> IO ()
viewAllSales state = do
  printSubHeader "All Sales"
  let salesList = reverse $ sales state
  if null salesList
    then printWarning "No sales recorded."
    else putStrLn $ displayList salesList

viewByCategory :: AppState -> IO ()
viewByCategory state = do
  printSubHeader "View by Category"
  
  -- Get all unique categories
  let allProds = products state
      categories = foldr (\p acc -> if category p `elem` acc 
                                    then acc 
                                    else category p : acc) [] allProds
  
  -- Display available categories
  if null categories
    then do
      printWarning "No products in inventory."
      return ()
    else do
      putStrLn "Available categories:"
      mapM_ (\(idx, cat) -> putStrLn $ "  " ++ show idx ++ ") " ++ cat) 
            (zip [1..] categories)
      putStrLn ""
      
      cat <- prompt "Enter category name (or category number)"
      
      -- Try to parse as number first, otherwise use as category name
      let selectedCat = case readMaybe cat :: Maybe Int of
            Just idx | idx > 0 && idx <= length categories -> 
              categories !! (idx - 1)
            _ -> cat
      
      let prods = getProductsByCategory selectedCat state
      if null prods
        then printWarning $ "No products found in category: " ++ selectedCat
        else putStrLn $ displayList prods

searchProductFlow :: AppState -> IO ()
searchProductFlow state = do
  printSubHeader "Search Product"
  pidStr <- prompt "Enter Product ID (e.g., P1)"
  case parseProductId pidStr of
    Nothing -> printError "Invalid Product ID format."
    Just pid ->
      case findProduct pid state of
        Nothing -> printError $ "Product " ++ show pid ++ " not found."
        Just prod -> do
          putStrLn ""
          putStrLn $ displayList [prod]
          let qtySold = totalQuantitySold pid state
          putStrLn ""
          printSuccess $ "Total Quantity Sold: " ++ show qtySold

viewRecentSalesFlow :: AppState -> IO ()
viewRecentSalesFlow state = do
  printSubHeader "Recent Sales"
  nInput <- promptInt "How many recent sales to show?"
  case nInput of
    Nothing -> printError "Invalid number."
    Just n -> do
      let recentSales = getRecentSales n state
      if null recentSales
        then printWarning "No sales to display."
        else putStrLn $ displayList recentSales

viewSalesByProductFlow :: AppState -> IO ()
viewSalesByProductFlow state = do
  printSubHeader "Sales by Product"
  pidStr <- prompt "Enter Product ID (e.g., P1)"
  case parseProductId pidStr of
    Nothing -> printError "Invalid Product ID format."
    Just pid -> do
      let prodSales = getSalesByProduct pid state
      if null prodSales
        then printWarning $ "No sales for product " ++ show pid
        else putStrLn $ displayList prodSales

-- | Report display functions
showSalesStats :: AppState -> IO ()
showSalesStats state = do
  printSubHeader "Sales Statistics"
  let stats = getSalesStats state
  putStrLn $ "Total Sales: " ++ show (totalSales stats)
  putStrLn $ "Total Revenue: " ++ formatCurrency (totalRevenue stats)
  putStrLn $ "Total Items Sold: " ++ show (totalItemsSold stats)
  putStrLn $ "Average Sale Value: " ++ formatCurrency (avgSaleValue stats)

showInventoryStats :: AppState -> IO ()
showInventoryStats state = do
  printSubHeader "Inventory Statistics"
  let stats = getInventoryStats state
  putStrLn $ "Total Products: " ++ show (totalProducts stats)
  putStrLn $ "Total Stock Units: " ++ show (totalStock stats)
  putStrLn $ "Average Product Price: " ++ formatCurrency (avgPrice stats)
  putStrLn $ "Total Inventory Value: " ++ formatCurrency (inventoryValue stats)

showLowStock :: AppState -> IO ()
showLowStock state = do
  printSubHeader "Low Stock Alert"
  thresholdInput <- promptInt "Enter threshold (default 10)"
  let threshold = maybe 10 id thresholdInput
  let lowStock = getLowStockProducts threshold state
  if null lowStock
    then printSuccess "No products below threshold!"
    else do
      printWarning $ show (length lowStock) ++ " products need restocking:"
      putStrLn $ displayList lowStock

showTopSelling :: AppState -> IO ()
showTopSelling state = do
  printSubHeader "Top Selling Products"
  nInput <- promptInt "Show top N products (default 5)"
  let n = maybe 5 id nInput
  
  putStrLn "\nBy Quantity Sold:"
  let topQty = topSellingByQuantity n state
  mapM_ (\(pid, qty, pname) -> 
    putStrLn $ "  " ++ show pid ++ " - " ++ pname ++ 
               ": " ++ show qty ++ " units") topQty
  
  putStrLn "\nBy Revenue:"
  let topRev = topSellingByRevenue n state
  mapM_ (\(pid, rev, pname) -> 
    putStrLn $ "  " ++ show pid ++ " - " ++ pname ++ 
               ": " ++ formatCurrency rev) topRev

showRevenueAnalysis :: AppState -> IO ()
showRevenueAnalysis state = do
  printSubHeader "Revenue Analysis"
  let totalRev = calculateTotalRevenue state
      avgSale = averageSaleValue state
      invValue = calculateInventoryValue state
  
  putStrLn $ "Total Revenue Generated: " ++ formatCurrency totalRev
  putStrLn $ "Average Sale Value: " ++ formatCurrency avgSale
  putStrLn $ "Current Inventory Value: " ++ formatCurrency invValue
  putStrLn $ "Potential Total Value: " ++ 
             formatCurrency (totalRev + invValue)

-- | Load sample data for demonstration
loadSampleData :: AppState -> AppState
loadSampleData state =
  let Success (_, s1) = addProduct "Laptop" 999.99 15 "Electronics" state
      Success (_, s2) = addProduct "Mouse" 29.99 50 "Electronics" s1
      Success (_, s3) = addProduct "Keyboard" 79.99 30 "Electronics" s2
      Success (_, s4) = addProduct "Monitor" 299.99 20 "Electronics" s3
      Success (_, s5) = addProduct "Notebook" 4.99 100 "Stationery" s4
      Success (_, s6) = addProduct "Pen Set" 12.99 75 "Stationery" s5
  in s6