module DataAnalysis
    ( averageAge
    , averageBalance
    , averageRisk
    , averageRiskFloat
    , topNCustomersByBalance
    ) where
import UserManagement (Customer(..))
import Data.List (sortBy)

-- Function to calculate the average age of customers
averageAge :: [Customer] -> Float
averageAge customers =
    let totalAge = sum $ map age customers
        numCustomers = fromIntegral $ length customers
    in fromIntegral totalAge / numCustomers

-- Function to calculate the average balance of customers
averageBalance :: [Customer] -> Float
averageBalance customers =
    let totalBalance = sum $ map balance customers
        numCustomers = fromIntegral $ length customers
    in totalBalance / numCustomers

-- Function to calculate the average risk of customers
averageRisk :: [Customer] -> Float
averageRisk customers =
    let riskScore = map riskToScore $ map riskNote customers
        totalRisk = sum riskScore
        numCustomers = fromIntegral $ length customers
    in totalRisk / numCustomers

averageRiskFloat :: [Customer] -> Float
averageRiskFloat customers =
    let riskScore = map riskToScore $ map riskNote customers
        totalRisk = sum riskScore
        numCustomers = fromIntegral $ length customers
    in totalRisk / numCustomers

-- Function to get the top N customers based on their balance
topNCustomersByBalance :: Int -> [Customer] -> [Customer]
topNCustomersByBalance n customers = take n (sortBy (\x y -> compare (balance y) (balance x)) customers)

-- Helper function to convert risk note to score
riskToScore :: String -> Float
riskToScore "High"   = 3.0
riskToScore "Medium" = 2.0
riskToScore "Low"    = 1.0
riskToScore _        = 0.0 
 -- Default value for unknown risk
 