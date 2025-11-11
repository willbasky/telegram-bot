module Main (main) where


import Bot.Monitor.Filters 
import Bot.Types
import Bot 

import Test.Hspec
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV

main :: IO ()
main = hspec $ do
  describe "Parsers" $ do
    it "parseMonitorParameter" $ do
      parseMonitorParameter "Brand@Samsung" `shouldBe` Just (Brand BrandSamsung)
  describe "Updaters" $ do
    it "updateMonitorFilters" $ do
      updateMonitorFilters defaultMonitorFilters (Brand BrandSamsung) 
        `shouldBe` monitorFilter
    it "updateMonitorModel" $ do
      updateMonitorModel modelOfMonitor "Brand@Samsung"
        `shouldBe` Model 
          (FMonitor $ MonitorSection monitorFilter MonitorTabBrand) 
          (Pagination Nothing) 
          Nothing

monitorFilter :: MonitorFilters
monitorFilter = defaultMonitorFilters 
    { mpScreenBrand = V.modify 
        (\v -> MV.write v (fromEnum BrandSamsung) (Just BrandSamsung)) 
        (mpScreenBrand defaultMonitorFilters)
    }

modelOfMonitor :: Model
modelOfMonitor = Model 
  { mFilters = FMonitor $ MonitorSection defaultMonitorFilters MonitorTabBrand
  , mPagination = Pagination Nothing
  , mChatId = Nothing
  }