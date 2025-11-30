module RiskManagement
    ( highRiskCustomers
    , highRiskLowBalance
    ) where

import UserManagement (Customer(..))

-- Function to find customers with a high risk note
highRiskCustomers :: [Customer] -> [Customer]
highRiskCustomers = filter (\cust -> riskNote cust == "High")

-- Function to find high-risk, low-balance customers
highRiskLowBalance :: Float -> [Customer] -> [Customer]
highRiskLowBalance threshold = filter (\cust -> riskNote cust == "High" && balance cust < threshold)
