module Main where

import System.IO
import Text.Read (readMaybe)
import DataAnalysis (averageAge, averageBalance, averageRisk, averageRiskFloat, topNCustomersByBalance)
import UserManagement (Customer(..), displayCustomers, getAllCustomers)
import RiskManagement (highRiskCustomers)

-- Function to display the main menu
mainMenu :: IO ()
mainMenu = putStrLn $ unlines [
  "FinTech Customer Management System",
  "1. List all customers",
  "2. Customer data analysis",
  "3. Risk Management",
  "4. Exit"
 ]

customerDataAnalysisMenu :: IO ()
customerDataAnalysisMenu = putStrLn $ unlines [
  "Customer data analysis options:",
  "1. Customers average age",
  "2. Customers average balance",
  "3. Customer average risk in float",
  "4. List top N customers by balance",
  "5. Return to main menu"
  ]

handleUserInput :: [Customer] -> IO ()
handleUserInput customers = do
  mainMenu
  choice <- getLine
  let choiceInt = readMaybe choice :: Maybe Int
  case choiceInt of
   Just choice -> case choice of
      1 -> displayCustomers
      2 -> customerDataAnalysisMenu >> handleCustomerDataAnalysisInput customers
      3 -> highRiskCustomersMenu >> handleRiskManagementInput customers
      4 -> putStrLn "Exiting..."
      _ -> putStrLn "Invalid option. Please enter a number between 1 and 4."
   Nothing -> putStrLn "Invalid input. Please enter a number."


handleCustomerDataAnalysisInput :: [Customer] -> IO ()
handleCustomerDataAnalysisInput customers = do
  subChoice <- getLine
  case subChoice of
    "1" -> print (averageAge customers)
    "2" -> print (averageBalance customers)
    "3" -> print (averageRiskFloat customers)
    "4" -> do
      putStrLn "Enter the number of top customers to display:"
      n <- getLine
      print (topNCustomersByBalance (read n) customers)
    "5" -> handleUserInput customers
    _ -> putStrLn "Invalid option. Please enter a number between 1 and 6."



highRiskCustomersMenu :: IO ()
highRiskCustomersMenu = putStrLn $ unlines [
  "Risk Management options:",
  "1. List high risk customers",
  "2. Return to main menu"
  ]

handleRiskManagementInput :: [Customer] -> IO ()
handleRiskManagementInput customers = do
  subChoice <- getLine
  case subChoice of
    "1" -> print (highRiskCustomers customers)
    "2" -> handleUserInput customers
    _   -> putStrLn "Invalid option. Please enter a number between 1 and 2."


-- Main function
main :: IO ()
main = do
  customers <- getAllCustomers 
  handleUserInput customers 