{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_, when)
import Data.Aeson (Object, Value (..), eitherDecodeStrict', encode, parseJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.Either (isLeft, isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Time.Calendar (fromGregorian)
import qualified Network.HTTP.Client as HTTP
import System.Exit (exitFailure, exitSuccess)

import Paymos

-- ---------------------------------------------------------------------------
-- Minimal zero-dependency test harness
-- ---------------------------------------------------------------------------

data TestCounters = TestCounters
  { tcPassed :: !Int
  , tcFailed :: !Int
  }

newtype Suite = Suite (IORef TestCounters)

recordPass :: Suite -> IO ()
recordPass (Suite ref) =
  modifyIORef' ref (\c -> c { tcPassed = tcPassed c + 1 })

recordFail :: Suite -> String -> IO ()
recordFail (Suite ref) msg = do
  putStrLn ("FAIL: " <> msg)
  modifyIORef' ref (\c -> c { tcFailed = tcFailed c + 1 })

assertTrue :: Suite -> String -> Bool -> IO ()
assertTrue suite label cond =
  if cond
    then recordPass suite
    else recordFail suite label

assertFalse :: Suite -> String -> Bool -> IO ()
assertFalse suite label cond =
  if not cond
    then recordPass suite
    else recordFail suite label

assertEq :: (Eq a, Show a) => Suite -> String -> a -> a -> IO ()
assertEq suite label expected actual =
  if expected == actual
    then recordPass suite
    else recordFail suite (label <> " | expected=" <> show expected <> " actual=" <> show actual)

-- ---------------------------------------------------------------------------
-- TON webhook fixture definitions (all 16 contract.json vectors verbatim)
-- ---------------------------------------------------------------------------

data ExpectedVal
  = ExpStr !Text
  | ExpBool !Bool
  | ExpInt !Int64
  deriving (Eq, Show)

data TonVector = TonVector
  { tvName      :: !String
  , tvEventId   :: !Text
  , tvEventType :: !Text
  , tvVersion   :: !Int
  , tvHeader    :: !Text
  , tvRawBody   :: !BS.ByteString
  , tvExpect    :: ![([Text], ExpectedVal)]
  }

lookupPath :: [Text] -> Object -> Maybe Value
lookupPath [] _ = Nothing
lookupPath [k] obj = KM.lookup (Key.fromText k) obj
lookupPath (k : ks) obj =
  case KM.lookup (Key.fromText k) obj of
    Just (Object nested) -> lookupPath ks nested
    _                    -> Nothing

matchesExpected :: ExpectedVal -> Value -> Bool
matchesExpected (ExpStr s)  val = parseMaybe parseJSON val == Just s
matchesExpected (ExpBool b) val = parseMaybe parseJSON val == Just b
matchesExpected (ExpInt n)  val = parseMaybe parseJSON val == Just n

tonWebhookVectors :: [TonVector]
tonWebhookVectors =
  [ TonVector
      "invoice_raw"
      "evt_invoice_raw"
      "invoice.paid"
      1
      "t=1700000000,v1=a4fa25190387f446a419bb30ab7e77845a420ca711044b55c4e2cc9cb0face4c"
      "{\"event_id\":\"evt_invoice_raw\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"expected\":\"10.50\"}}}"
      [ (["payment", "address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["payment", "contract_address"], ExpStr "0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe")
      , (["payment", "expected"], ExpStr "10.50")
      , (["payment", "network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "withdrawal_raw"
      "evt_withdrawal_raw"
      "withdrawal.completed"
      1
      "t=1700000000,v1=d2ddcc287aa77e0270f4a75af04e9f4008306ad8bb6f57803e6dc706875eac26"
      "{\"event_id\":\"evt_withdrawal_raw\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      [ (["destination_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "refund_raw"
      "evt_refund_raw"
      "withdrawal.completed"
      1
      "t=1700000000,v1=624a1fe24a1af4dbc4937b739dd56e858f38f9077b1424ada3ddcef8e77bf649"
      "{\"event_id\":\"evt_refund_raw\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"mode\":\"overpayment\",\"external_order_id\":\"refund-order-1\",\"status\":\"completed\",\"is_final\":true,\"is_test\":false,\"amount\":\"10.50\",\"currency\":\"USDT\",\"network\":\"TON\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"first_sender\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"created_at\":1700000000,\"completed_at\":1700000000}}"
      [ (["destination_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["first_sender"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      , (["invoice_id"], ExpStr "inv_1")
      , (["mode"], ExpStr "overpayment")
      , (["external_order_id"], ExpStr "refund-order-1")
      , (["is_final"], ExpBool True)
      , (["created_at"], ExpInt 1700000000)
      , (["completed_at"], ExpInt 1700000000)
      ]
  , TonVector
      "channel_deposit_raw"
      "evt_channel_deposit_raw"
      "payment_channel.deposit.confirmed"
      1
      "t=1700000000,v1=65304a7b178cf3585bd4dbf8896e7819539aa23a66b566f12142cc0f601e304b"
      "{\"event_id\":\"evt_channel_deposit_raw\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"source_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      [ (["contract_address"], ExpStr "0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe")
      , (["source_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["destination_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["gross"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "invoice_friendly"
      "evt_invoice_friendly"
      "invoice.paid"
      1
      "t=1700000000,v1=443f23a357da0190dbe80a62a3543cbe31d901d94a56fbb02164b9670755b4e3"
      "{\"event_id\":\"evt_invoice_friendly\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"expected\":\"10.50\"}}}"
      [ (["payment", "address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["payment", "contract_address"], ExpStr "EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs")
      , (["payment", "expected"], ExpStr "10.50")
      , (["payment", "network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "withdrawal_friendly"
      "evt_withdrawal_friendly"
      "withdrawal.completed"
      1
      "t=1700000000,v1=db8ec30417aa24b9f9a1fef4029d6ee9783b9c4d51fa910552f3f69f3e85f76e"
      "{\"event_id\":\"evt_withdrawal_friendly\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      [ (["destination_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "refund_friendly"
      "evt_refund_friendly"
      "withdrawal.completed"
      1
      "t=1700000000,v1=12091805f2b1ef4272463081317ebe8397d0f435f7cc614b28f621dd76af3a1b"
      "{\"event_id\":\"evt_refund_friendly\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"mode\":\"overpayment\",\"external_order_id\":\"refund-order-1\",\"status\":\"completed\",\"is_final\":true,\"is_test\":false,\"amount\":\"10.50\",\"currency\":\"USDT\",\"network\":\"TON\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"first_sender\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"created_at\":1700000000,\"completed_at\":1700000000,\"type\":\"refund\",\"project_id\":\"prj_1\"}}"
      [ (["destination_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["first_sender"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      , (["invoice_id"], ExpStr "inv_1")
      , (["mode"], ExpStr "overpayment")
      , (["external_order_id"], ExpStr "refund-order-1")
      , (["is_final"], ExpBool True)
      , (["created_at"], ExpInt 1700000000)
      , (["completed_at"], ExpInt 1700000000)
      , (["type"], ExpStr "refund")
      , (["project_id"], ExpStr "prj_1")
      ]
  , TonVector
      "channel_deposit_friendly"
      "evt_channel_deposit_friendly"
      "payment_channel.deposit.confirmed"
      1
      "t=1700000000,v1=71d49447016c1f340b666a1b9098d8389347898e1bbf0eb43dda2b72ae0908c3"
      "{\"event_id\":\"evt_channel_deposit_friendly\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"source_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      [ (["contract_address"], ExpStr "EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs")
      , (["source_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["destination_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["gross"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "invoice_v1"
      "evt_invoice_v1"
      "invoice.paid"
      1
      "t=1700000000,v1=5c3feef93b8332f1d0bb4b66f5bfca34e9d45d6a798ecf195877c3eeefe71196"
      "{\"event_id\":\"evt_invoice_v1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"expected\":\"10.50\"}}}"
      [ (["payment", "address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["payment", "contract_address"], ExpStr "0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe")
      , (["payment", "expected"], ExpStr "10.50")
      , (["payment", "network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "withdrawal_v1"
      "evt_withdrawal_v1"
      "withdrawal.completed"
      1
      "t=1700000000,v1=fdbbc099095180b35f8939c8021bf73158cb3d2c99cf478b89ce7fd860447c63"
      "{\"event_id\":\"evt_withdrawal_v1\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      [ (["destination_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "refund_v1"
      "evt_refund_v1"
      "withdrawal.completed"
      1
      "t=1700000000,v1=64ea37ea6428a281e13bc1edb5965f9b826f7fdbce04e859548cbf0f5989dbba"
      "{\"event_id\":\"evt_refund_v1\",\"event_type\":\"withdrawal.completed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"type\":\"refund\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"first_sender\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      [ (["destination_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["first_sender"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      , (["type"], ExpStr "refund")
      , (["invoice_id"], ExpStr "inv_1")
      ]
  , TonVector
      "channel_deposit_v1"
      "evt_channel_deposit_v1"
      "payment_channel.deposit.confirmed"
      1
      "t=1700000000,v1=26171784044cbce51177d844f98bd4dff1ccb33f7ea9be273ee5a266eb396557"
      "{\"event_id\":\"evt_channel_deposit_v1\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe\",\"source_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\",\"destination_address\":\"0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e\"}}"
      [ (["contract_address"], ExpStr "0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe")
      , (["source_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["destination_address"], ExpStr "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e")
      , (["gross"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "invoice_v2"
      "evt_invoice_v2"
      "invoice.paid"
      2
      "t=1700000000,v1=b8aab224da702b154a069dd39a1c0ffa2bc3b5670436f577fe46e7a7d57e7bea"
      "{\"event_id\":\"evt_invoice_v2\",\"event_type\":\"invoice.paid\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\",\"status\":\"paid\",\"is_test\":false,\"payment\":{\"network\":\"TON\",\"currency\":\"USDT\",\"address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"expected\":\"10.50\"}}}"
      [ (["payment", "address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["payment", "contract_address"], ExpStr "EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs")
      , (["payment", "expected"], ExpStr "10.50")
      , (["payment", "network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "withdrawal_v2"
      "evt_withdrawal_v2"
      "withdrawal.completed"
      2
      "t=1700000000,v1=188597aa50246e9c4906d31728643cc9c539c1e4bdec083cd0a312a305882fc5"
      "{\"event_id\":\"evt_withdrawal_v2\",\"event_type\":\"withdrawal.completed\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_1\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      [ (["destination_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  , TonVector
      "refund_v2"
      "evt_refund_v2"
      "withdrawal.completed"
      2
      "t=1700000000,v1=7a9ebb281ce92c8e2e3860f5111ba39400ca62b7ca1433d83d541381c1508276"
      "{\"event_id\":\"evt_refund_v2\",\"event_type\":\"withdrawal.completed\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"withdrawal_id\":\"wdr_2\",\"invoice_id\":\"inv_1\",\"type\":\"refund\",\"status\":\"completed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"amount\":\"10.50\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"first_sender\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      [ (["destination_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["first_sender"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["amount"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      , (["type"], ExpStr "refund")
      , (["invoice_id"], ExpStr "inv_1")
      ]
  , TonVector
      "channel_deposit_v2"
      "evt_channel_deposit_v2"
      "payment_channel.deposit.confirmed"
      2
      "t=1700000000,v1=97136e2e98719857858cae4a2db9cdc3a4592b8fd45d0b064f81192ecc1d732f"
      "{\"event_id\":\"evt_channel_deposit_v2\",\"event_type\":\"payment_channel.deposit.confirmed\",\"version\":2,\"occurred_at\":1700000000,\"data\":{\"id\":\"pcd_1\",\"status\":\"confirmed\",\"is_test\":false,\"network\":\"TON\",\"currency\":\"USDT\",\"gross\":\"10.50\",\"contract_address\":\"EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs\",\"source_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\",\"destination_address\":\"UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA\"}}"
      [ (["contract_address"], ExpStr "EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs")
      , (["source_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["destination_address"], ExpStr "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA")
      , (["gross"], ExpStr "10.50")
      , (["network"], ExpStr "TON")
      , (["is_test"], ExpBool False)
      ]
  ]

-- ---------------------------------------------------------------------------
-- Test sections
-- ---------------------------------------------------------------------------

testProductCatalog :: Suite -> IO ()
testProductCatalog s = do
  assertEq s "defaultBaseUrl" "https://api.paymos.io" defaultBaseUrl
  assertEq s "4 stablecoins" ["USDT", "USDC", "USD1", "DAI"] acceptedStablecoins
  assertEq s "1 gold-backed asset" ["XAUT"] acceptedGoldBackedAssets
  assertEq s "5 accepted crypto assets" 5 (length acceptedCryptoAssets)
  assertEq s "13 deposit networks" 13 (length depositNetworks)
  assertEq s "11 withdrawal networks" 11 (length withdrawalNetworks)
  assertFalse s "NEAR is deposit-only" ("NEAR" `elem` withdrawalNetworks)
  assertFalse s "SUI is deposit-only" ("SUI" `elem` withdrawalNetworks)
  assertTrue s "NEAR in deposit networks" ("NEAR" `elem` depositNetworks)
  assertTrue s "SUI in deposit networks" ("SUI" `elem` depositNetworks)
  assertEq s "45 supported fiat currencies" 45 (length supportedFiatCurrencies)
  assertTrue s "USD supported fiat" (isSupportedFiatCurrency "usd")
  assertTrue s "TWD supported fiat" (isSupportedFiatCurrency "TWD")
  assertFalse s "VES retired fiat" (isSupportedFiatCurrency "VES")
  assertTrue s "XAUT accepted crypto" (isAcceptedCryptoAsset "xaut")
  assertFalse s "USD not crypto" (isAcceptedCryptoAsset "USD")

testCoreSigningVectors :: Suite -> IO ()
testCoreSigningVectors s = do
  -- 1. post_signing
  case signRequest "pk_test_key" "sk_test_secret" "1700000000" "POST" "/v1/invoices" "" "{\"amount\":\"10.00\"}" of
    Left err -> recordFail s ("post_signing failed: " <> show err)
    Right signed -> do
      assertEq s "post_signing body_hash"
        "e9eb495accbce2a0e95bbe079b9f9e42ccae20371c1516e3ed3036d2a787cf53"
        (signedBodyHash signed)
      assertEq s "post_signing signature"
        "AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak="
        (signedSignature signed)
      assertEq s "post_signing authorization"
        "HMAC-SHA256 pk_test_key:AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak="
        (signedAuthorization signed)
      assertEq s "post_signing X-Request-Timestamp header"
        (Just "1700000000")
        (lookup (CI.mk "X-Request-Timestamp") (signedHeaders signed))

  -- 2. post_empty_body_signing (body_hash MUST be "", never sha256(""))
  assertEq s "sha256Hex empty is empty string" "" (sha256Hex BS.empty)
  case signRequest "pk_test_key" "sk_test_secret" "1700000000" "POST" "/v1/invoices/inv_74BPZFhr9qy9Uz2fbRkdJX/cancel" "" BS.empty of
    Left err -> recordFail s ("post_empty_body_signing failed: " <> show err)
    Right signed -> do
      assertEq s "post_empty_body_signing body_hash" "" (signedBodyHash signed)
      assertEq s "post_empty_body_signing signature"
        "3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8="
        (signedSignature signed)
      assertEq s "post_empty_body_signing authorization"
        "HMAC-SHA256 pk_test_key:3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8="
        (signedAuthorization signed)

  -- 3. get_query_signing (direct and via unsorted query parameter canonicalization)
  let unsortedParams =
        [ ("status", "paid_over")
        , ("project_id", "prj/a")
        , ("limit", "50")
        , ("status", "paid")
        ]
  assertEq s "canonicalizeQueryPairs matches contract.json"
    (Right "?limit=50&project_id=prj%2Fa&status=paid&status=paid_over")
    (canonicalizeQueryPairs unsortedParams)
  case signRequestWithParams "pk_test_key" "sk_test_secret" 1700000000 "GET" "/v1/invoices" unsortedParams BS.empty of
    Left err -> recordFail s ("get_query_signing failed: " <> show err)
    Right signed ->
      assertEq s "get_query_signing signature"
        "O8M5GGSzzJAgj5w1jDViIWS4njJvohvnZi7+twuG+e0="
        (signedSignature signed)

testCoreAndTonWebhookVectors :: Suite -> IO ()
testCoreAndTonWebhookVectors s = do
  -- 4. Core dual-v1 webhook vector (v1[1] match + explicit v1[0] match + dual mismatch)
  let rawBody = "{\"event_id\":\"evt_123\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_123\"}}"
      validSig = "8f62822925c2d12af1b822edcc1e9392ce064c20d003cbbc11f131485348005b"
      dummySig = "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
      hdr = "t=1700000000,v1=" <> dummySig <> ",v1=" <> validSig
      res = verifyWebhookSignaturePure rawBody hdr "whsec_test_secret" 300 1700000000
  assertTrue s "core dual-v1 webhook valid" (webhookValid res)
  assertEq s "core dual-v1 matched index 1" (Just 1) (webhookMatchedIndex res)
  assertEq s "core dual-v1 signature count 2" 2 (webhookSignatureCount res)
  let hdrFirst = "t=1700000000,v1=" <> validSig <> ",v1=" <> dummySig
      resFirst = verifyWebhookSignaturePure rawBody hdrFirst "whsec_test_secret" 300 1700000000
  assertTrue s "dual-v1 v1[0] match valid" (webhookValid resFirst)
  assertEq s "dual-v1 v1[0] matched index 0" (Just 0) (webhookMatchedIndex resFirst)
  let hdrNone = "t=1700000000,v1=" <> dummySig <> ",v1=" <> dummySig
      resNone = verifyWebhookSignaturePure rawBody hdrNone "whsec_test_secret" 300 1700000000
  assertFalse s "dual-v1 mismatch invalid" (webhookValid resNone)
  assertEq s "dual-v1 mismatch reason" (Just WebhookSignatureMismatch) (webhookReason resNone)
  case constructWebhookEventPure rawBody hdr "whsec_test_secret" 300 1700000000 of
    Left err -> recordFail s ("core webhook construct failed: " <> show err)
    Right ev -> do
      assertEq s "core webhook event_id" "evt_123" (webhookEventId ev)
      assertEq s "core webhook event_type" "invoice.paid" (webhookEventType ev)
      assertEq s "core webhook version" 1 (webhookVersion ev)
      assertEq s "core webhook occurred_at" 1700000000 (webhookOccurredAt ev)
      assertEq s "core webhook data.invoice_id"
        (Just (String "inv_123"))
        (lookupPath ["invoice_id"] (webhookData ev))

  -- All 16 TON webhook vectors verbatim
  assertEq s "16 TON webhook vectors present" 16 (length tonWebhookVectors)
  forM_ tonWebhookVectors $ \tv -> do
    let vRes = verifyWebhookSignaturePure (tvRawBody tv) (tvHeader tv) "whsec_sdk_fixture" 300 1700000000
    assertTrue s ("ton_webhook verify " <> tvName tv) (webhookValid vRes)
    case constructWebhookEventPure (tvRawBody tv) (tvHeader tv) "whsec_sdk_fixture" 300 1700000000 of
      Left err -> recordFail s ("ton_webhook construct " <> tvName tv <> ": " <> show err)
      Right ev -> do
        assertEq s ("ton_webhook event_id " <> tvName tv) (tvEventId tv) (webhookEventId ev)
        assertEq s ("ton_webhook event_type " <> tvName tv) (tvEventType tv) (webhookEventType ev)
        assertEq s ("ton_webhook version " <> tvName tv) (tvVersion tv) (webhookVersion ev)
        forM_ (tvExpect tv) $ \(pathSegs, expVal) ->
          case lookupPath pathSegs (webhookData ev) of
            Nothing ->
              recordFail s ("ton_webhook missing path " <> show pathSegs <> " in " <> tvName tv)
            Just actualVal ->
              assertTrue s
                ("ton_webhook expect " <> tvName tv <> " " <> show pathSegs)
                (matchesExpected expVal actualVal)

testWebhookSecurity :: Suite -> IO ()
testWebhookSecurity s = do
  -- Raw-byte UTF-8 BOM preservation
  let jsonBody = "{\"event_id\":\"evt_bom\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{\"invoice_id\":\"inv_1\"}}"
      bomBody  = BS.pack [0xEF, 0xBB, 0xBF] <> jsonBody
      sec      = "whsec_bom_secret"
  case buildWebhookSignatureHeader sec 1700000000 bomBody Nothing of
    Left err -> recordFail s ("BOM signing failed: " <> show err)
    Right bomHdr -> do
      assertTrue s "BOM webhook verifies exact raw bytes"
        (webhookValid (verifyWebhookSignaturePure bomBody bomHdr sec 300 1700000000))
      assertFalse s "BOM signature rejected if BOM stripped"
        (webhookValid (verifyWebhookSignaturePure jsonBody bomHdr sec 300 1700000000))
  case buildWebhookSignatureHeader sec 1700000000 jsonBody Nothing of
    Left err -> recordFail s ("non-BOM signing failed: " <> show err)
    Right plainHdr ->
      assertFalse s "non-BOM signature rejected when BOM prepended"
        (webhookValid (verifyWebhookSignaturePure bomBody plainHdr sec 300 1700000000))

  -- Non-UTF-8 raw bytes verified before UTF-8 decode, rejected on constructWebhookEvent
  let binBody = BS.pack [0xFF, 0xFE, 0x00, 0x80, 0x7B, 0x7D]
  case buildWebhookSignatureHeader sec 1700000000 binBody Nothing of
    Left err -> recordFail s ("binary signing failed: " <> show err)
    Right binHdr -> do
      assertTrue s "binary raw body verifies MAC before UTF-8 decode"
        (webhookValid (verifyWebhookSignaturePure binBody binHdr sec 300 1700000000))
      assertTrue s "binary raw body rejected by constructWebhookEventPure"
        (isLeft (constructWebhookEventPure binBody binHdr sec 300 1700000000))

  -- Header extraction: canonical X-Webhook-Signature ONLY
  assertEq s "extract canonical X-Webhook-Signature"
    (Just "t=1700000000,v1=abc")
    (extractWebhookSignatureHeader [(CI.mk "x-webhook-signature", "t=1700000000,v1=abc")])
  assertFalse s "never accept X-Paymos-Signature legacy header" (isJust (extractWebhookSignatureHeader [(CI.mk "X-Paymos-Signature", "t=1700000000,v1=abc")]))
  assertTrue s "reject duplicate X-Webhook-Signature headers"
    (isNothing (extractWebhookSignatureHeader [(CI.mk "X-Webhook-Signature", "t=1,v1=a"), (CI.mk "X-Webhook-Signature", "t=2,v1=b")]))

  -- Replay window boundaries
  case buildWebhookSignatureHeader sec 1700000000 jsonBody Nothing of
    Left err -> recordFail s ("replay test signing failed: " <> show err)
    Right validHdr -> do
      assertTrue s "replay boundary +300s valid"
        (webhookValid (verifyWebhookSignaturePure jsonBody validHdr sec 300 1700000300))
      assertTrue s "replay boundary -300s valid"
        (webhookValid (verifyWebhookSignaturePure jsonBody validHdr sec 300 1699999700))
      assertEq s "replay boundary +301s skew"
        (Just WebhookTimestampSkew)
        (webhookReason (verifyWebhookSignaturePure jsonBody validHdr sec 300 1700000301))
      assertEq s "replay boundary -301s skew"
        (Just WebhookTimestampSkew)
        (webhookReason (verifyWebhookSignaturePure jsonBody validHdr sec 300 1699999699))
      assertTrue s "tolerance 0 exact match valid"
        (webhookValid (verifyWebhookSignaturePure jsonBody validHdr sec 0 1700000000))
      assertFalse s "tolerance 0 rejects +1s"
        (webhookValid (verifyWebhookSignaturePure jsonBody validHdr sec 0 1700000001))
      assertEq s "tolerance -1 rejected"
        (Just WebhookInvalidTolerance)
        (webhookReason (verifyWebhookSignaturePure jsonBody validHdr sec (-1) 1700000000))
      assertEq s "tolerance 86401 rejected"
        (Just WebhookInvalidTolerance)
        (webhookReason (verifyWebhookSignaturePure jsonBody validHdr sec 86401 1700000000))

  -- Malformed t= and v1= headers
  let validHex :: Text
      validHex = "8f62822925c2d12af1b822edcc1e9392ce064c20d003cbbc11f131485348005b"
      upperHex = T.toUpper validHex
      badHeaders :: [Text]
      badHeaders =
        [ ""
        , "t=1700000000"
        , "v1=" <> validHex
        , "t=1700000000,t=1700000000,v1=" <> validHex
        , "t=0,v1=" <> validHex
        , "t=01700000000,v1=" <> validHex
        , "t=-1700000000,v1=" <> validHex
        , "t=1000000000000,v1=" <> validHex
        , "t=1700000000,v1=" <> T.drop 1 validHex
        , "t=1700000000,v1=" <> validHex <> "0"
        , "t=1700000000,v1=" <> upperHex
        , "t=1700000000,v1=" <> T.replicate 64 "g"
        , "t=1700000000,,v1=" <> validHex
        , "t=1700000000,v1=" <> validHex <> "\r\n"
        ]
  forM_ badHeaders $ \badH ->
    assertTrue s ("reject malformed webhook header: " <> show badH)
      (isLeft (parseWebhookSignatureHeader badH))

  -- Reject non-object JSON payloads (arrays, null, primitives) and invalid envelopes
  let badPayloads :: [BS.ByteString]
      badPayloads =
        [ "[]"
        , "null"
        , "\"hello\""
        , "42"
        , "true"
        , "{\"event_id\":\"\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":{}}"
        , "{\"event_id\":\"e1\",\"event_type\":\"invoice.paid\",\"version\":0,\"occurred_at\":1700000000,\"data\":{}}"
        , "{\"event_id\":\"e1\",\"event_type\":\"invoice.paid\",\"version\":1,\"occurred_at\":1700000000,\"data\":[]}"
        ]
  forM_ badPayloads $ \bp ->
    case buildWebhookSignatureHeader sec 1700000000 bp Nothing of
      Left err -> recordFail s ("bad payload sign error: " <> show err)
      Right h ->
        assertTrue s ("reject non-object or invalid envelope: " <> show bp)
          (isLeft (constructWebhookEventPure bp h sec 300 1700000000))

testBaseUrlAntiSsrf :: Suite -> IO ()
testBaseUrlAntiSsrf s = do
  assertTrue s "default base URL valid" (isValidBaseUrl "https://api.paymos.io")
  assertEq s "normalize trailing slash and case and :443"
    (Right "https://api.paymos.io")
    (normalizeBaseUrl "HTTPS://API.PAYMOS.IO:443/")
  assertEq s "preserve explicit non-443 port"
    (Right "https://api.paymos.io:8443")
    (normalizeBaseUrl "https://api.paymos.io:8443/")
  assertTrue s "valid RFC 3492 punycode TLD (.xn--p1ai)"
    (isValidBaseUrl "https://example.xn--p1ai")

  let blockedUrls :: [Text]
      blockedUrls =
        [ ""
        , "http://api.paymos.io"
        , "ftp://api.paymos.io"
        , "https://user:pass@api.paymos.io"
        , "https://api.paymos.io@evil.example"
        , "https://api.paymos.io?foo=bar"
        , "https://api.paymos.io#frag"
        , "https://api.paymos.io/v1"
        , "https://api.paymos.io//"
        , "https://api.paymos.io\\evil.example"
        , "https://api.paymos.io\r\n"
        , "https://api.paymos.io\0"
        , " https://api.paymos.io"
        , "https://127.0.0.1"
        , "https://169.254.169.254"
        , "https://10.0.0.1"
        , "https://192.168.1.1"
        , "https://8.8.8.8"
        , "https://127.1"
        , "https://0177.0.0.1"
        , "https://0x7f.0.0.1"
        , "https://0x7f.0x0.0x0.0x1"
        , "https://0x7f.0x0.0x0.0xab"
        , "https://2130706433"
        , "https://0x7f000001"
        , "https://[::1]"
        , "https://[::ffff:127.0.0.1]"
        , "https://[fe80::1]"
        , "https://[2001:db8::1]"
        , "https://[2606:4700::1]"
        , "https://localhost"
        , "https://sub.localhost"
        , "https://printer.local"
        , "https://metadata.internal"
        , "https://router.home.arpa"
        , "https://box.lan"
        , "https://singlelabel"
        , "https://api.paymos.io:0"
        , "https://api.paymos.io:0443"
        , "https://api.paymos.io:65536"
        , "https://api.paymos.io:"
        , "https://example.xn--"
        , "https://example.xn--a"
        , "https://example.xn--abc-"
        , "https://example.xn--1234"
        , "https://example.xn--invalid---"
        ]
  forM_ blockedUrls $ \u ->
    assertFalse s ("SSRF URL rejected: " <> T.unpack u) (isValidBaseUrl u)

testPathQueryAndCredentialHardening :: Suite -> IO ()
testPathQueryAndCredentialHardening s = do
  -- RFC 3986 '+' preserved as %2B (never %20)
  assertEq s "RFC 3986 + preserved as %2B"
    (Right "?k=1%2B2&note=a%2Bb")
    (canonicalizeQueryString "?note=a+b&k=1+2")
  assertEq s "encodePathSegment encodes + and /"
    "inv%2B1%2Fa"
    (encodePathSegment "inv+1/a")

  -- Path traversal and control character rejection
  assertTrue s "valid request path" (isRight (validateRequestPath "/v1/invoices/inv_123"))
  let badPaths :: [Text]
      badPaths =
        [ "v1/invoices"
        , "//evil.example/v1"
        , "/v1/../admin"
        , "/v1/."
        , "/v1/%2e%2e/admin"
        , "/v1/%2E/admin"
        , "/v1/inv%2Fid"
        , "/v1/inv%5Cid"
        , "/v1/inv%00id"
        , "/v1/inv%0Aid"
        , "/v1/inv%85id"
        , "/v1/inv%2"
        , "/v1/inv%ZZ"
        , "/v1/inv?a=1"
        , "/v1/inv#frag"
        , "/v1/inv\\x"
        ]
  forM_ badPaths $ \p ->
    assertTrue s ("reject bad path: " <> T.unpack p) (isLeft (validateRequestPath p))

  -- API key, secret, and timestamp validation
  assertTrue s "reject api_key with colon" (isLeft (validateApiKey "pk_test:bad"))
  assertTrue s "reject api_key with space" (isLeft (validateApiKey "pk_test bad"))
  assertTrue s "reject api_key with CRLF" (isLeft (validateApiKey "pk_test\r\n"))
  assertTrue s "reject api_secret blank" (isLeft (validateApiSecret "   "))
  assertTrue s "reject api_secret C1 control" (isLeft (validateApiSecret "sk_\x85"))
  assertTrue s "reject timestamp 0" (isLeft (validateTimestampText "0"))
  assertTrue s "reject timestamp leading zero" (isLeft (validateTimestampText "01700000000"))
  assertTrue s "reject timestamp 13 digits" (isLeft (validateTimestampText "1000000000000"))

testDecimalUtf16AndDomainValidation :: Suite -> IO ()
testDecimalUtf16AndDomainValidation s = do
  -- UTF-16 code unit counting (astral surrogate pairs count as 2)
  let fireEmoji :: Text
      fireEmoji = "\x1F525"
  assertEq s "utf16Length ASCII" 3 (utf16Length "abc")
  assertEq s "utf16Length astral emoji is 2" 2 (utf16Length fireEmoji)
  assertEq s "T.length astral emoji is 1" 1 (T.length fireEmoji)

  -- Decimal validation (reject whitespace, zero for positive, leading zeros, bounds)
  assertTrue s "valid positive decimal" (isValidPositiveDecimal "10.00")
  assertTrue s "valid 18 frac digits" (isValidPositiveDecimal "0.000000000000000001")
  assertTrue s "valid 20 int digits" (isValidPositiveDecimal "99999999999999999999")
  assertTrue s "0.00 valid non-negative" (isValidNonNegativeDecimal "0.00")
  assertFalse s "0.00 invalid positive" (isValidPositiveDecimal "0.00")
  assertFalse s "leading whitespace rejected" (isValidPositiveDecimal " 10.00")
  assertFalse s "trailing whitespace rejected" (isValidPositiveDecimal "10.00 ")
  assertFalse s "leading zero rejected" (isValidPositiveDecimal "01.00")
  assertFalse s "plus sign rejected" (isValidPositiveDecimal "+10.00")
  assertFalse s "negative rejected" (isValidPositiveDecimal "-10.00")
  assertFalse s "21 int digits rejected" (isValidPositiveDecimal "100000000000000000000")
  assertFalse s "19 frac digits rejected" (isValidPositiveDecimal "1.0000000000000000001")

  -- Fiat invoice MUST reject network, crypto MAY set network
  let fiatBase = defaultCreateInvoiceRequest "prj_1" "47.00" "USD" "ord-1"
  assertTrue s "fiat without network valid" (isRight (validateCreateInvoiceRequest fiatBase))
  assertTrue s "fiat with network rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceNetwork = Just "TRC20" })))
  let cryptoReq = (defaultCreateInvoiceRequest "prj_1" "100.00" "usdt" "ord-2") { createInvoiceNetwork = Just "trc20" }
  case validateCreateInvoiceRequest cryptoReq of
    Left err -> recordFail s ("crypto with network failed: " <> show err)
    Right clean -> do
      assertEq s "crypto currency uppercased" "USDT" (createInvoiceCurrency clean)
      assertEq s "crypto network uppercased" (Just "TRC20") (createInvoiceNetwork clean)
  assertTrue s "XAUT with ERC20 valid"
    (isRight (validateCreateInvoiceRequest ((defaultCreateInvoiceRequest "prj_1" "0.50" "XAUT" "ord-3") { createInvoiceNetwork = Just "ERC20" })))

  -- UTF-16 length checks on external_order_id (128), cancel reason (500), refund external_order_id (200)
  assertTrue s "invoice external_order_id 64 emoji (128 UTF-16) valid"
    (isRight (validateCreateInvoiceRequest (fiatBase { createInvoiceExternalOrderId = T.replicate 64 fireEmoji })))
  assertTrue s "invoice external_order_id 65 emoji (130 UTF-16) rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceExternalOrderId = T.replicate 65 fireEmoji })))
  assertTrue s "invoice external_order_id NUL rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceExternalOrderId = "ord\0\&1" })))

  assertTrue s "cancel reason 250 emoji (500 UTF-16) valid"
    (isRight (validateCancelReason (T.replicate 250 fireEmoji)))
  assertTrue s "cancel reason 251 emoji (502 UTF-16) rejected"
    (isLeft (validateCancelReason (T.replicate 251 fireEmoji)))
  assertTrue s "cancel reason blank rejected"
    (isLeft (validateCancelReason "   "))
  assertTrue s "cancel reason NUL rejected"
    (isLeft (validateCancelReason "bad\0reason"))

  assertTrue s "refund external_order_id 100 emoji (200 UTF-16) valid"
    (isRight (validateCreateRefundRequest (CreateRefundRequest "inv_1" RefundFull (T.replicate 100 fireEmoji))))
  assertTrue s "refund external_order_id 101 emoji (202 UTF-16) rejected"
    (isLeft (validateCreateRefundRequest (CreateRefundRequest "inv_1" RefundOverpayment (T.replicate 101 fireEmoji))))
  assertTrue s "refund external_order_id blank rejected"
    (isLeft (validateCreateRefundRequest (CreateRefundRequest "inv_1" RefundFull " ")))

  -- products[] validation and JSON omission of Nothing fields
  let validProd = InvoiceProduct "Studio Pro" Nothing 2 "24.50"
      badProdWs = InvoiceProduct "Studio Pro" Nothing 1 " 24.50"
      badProdQty = InvoiceProduct "Studio Pro" Nothing 0 "24.50"
  assertTrue s "products empty rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [] })))
  assertTrue s "products 51 items rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just (replicate 51 validProd) })))
  assertTrue s "products whitespace unit_amount rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [badProdWs] })))
  assertTrue s "products zero quantity rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [badProdQty] })))
  assertTrue s "products 0.00 non-negative unit_amount allowed"
    (isRight (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [InvoiceProduct "Bonus" Nothing 1 "0.00"] })))

  -- products[].description trimming, blank -> Nothing, and post-trim 2000-scalar bound
  case validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [InvoiceProduct "Plan" (Just "  Fast tier  ") 1 "10.00"] }) of
    Left err -> recordFail s ("product description trim failed: " <> show err)
    Right clean ->
      assertEq s "product description trimmed"
        (Just [InvoiceProduct "Plan" (Just "Fast tier") 1 "10.00"])
        (createInvoiceProducts clean)
  case validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [InvoiceProduct "Plan" (Just "   ") 1 "10.00"] }) of
    Left err -> recordFail s ("product blank description failed: " <> show err)
    Right clean ->
      assertEq s "product blank description normalized to Nothing"
        (Just [InvoiceProduct "Plan" Nothing 1 "10.00"])
        (createInvoiceProducts clean)
  assertTrue s "product description 2000 scalars after trim valid"
    (isRight (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [InvoiceProduct "Plan" (Just ("  " <> T.replicate 2000 "a" <> "  ")) 1 "10.00"] })))
  assertTrue s "product description 2001 scalars after trim rejected"
    (isLeft (validateCreateInvoiceRequest (fiatBase { createInvoiceProducts = Just [InvoiceProduct "Plan" (Just (T.replicate 2001 "a")) 1 "10.00"] })))

  case eitherDecodeStrict' (BL.toStrict (encode fiatBase)) :: Either String Value of
    Right (Object obj) ->
      assertFalse s "fiat invoice JSON omits network key" (KM.member (Key.fromText "network") obj)
    other ->
      recordFail s ("fiat JSON decode failed: " <> show other)

  case eitherDecodeStrict' (BL.toStrict (encode validProd)) :: Either String Value of
    Right (Object obj) ->
      assertFalse s "product JSON omits description when Nothing" (KM.member (Key.fromText "description") obj)
    other ->
      recordFail s ("product JSON decode failed: " <> show other)

testProblemDetailsAndRetryAfter :: Suite -> IO ()
testProblemDetailsAndRetryAfter s = do
  -- contract.json problem_details.flat
  let flatJson = "{\"type\":\"about:blank\",\"title\":\"Conflict\",\"status\":409,\"detail\":\"Conflict.\",\"code\":\"conflict\",\"field\":\"client_request_id\"}"
  case parseProblemDetails flatJson (Just 409) of
    Nothing -> recordFail s "parseProblemDetails flat returned Nothing"
    Just p -> do
      assertEq s "flat code" (Just "conflict") (problemCode p)
      assertEq s "flat field" (Just "client_request_id") (problemField p)
      assertEq s "flat status" (Just 409) (problemStatus p)

  -- contract.json problem_details.multi
  let multiJson = "{\"type\":\"about:blank\",\"title\":\"Bad Request\",\"status\":400,\"detail\":\"Validation failed.\",\"code\":\"validation_failed\",\"errors\":[{\"code\":\"field_required\",\"field\":\"address\",\"message\":\"Required.\"}]}"
  case parseProblemDetails multiJson (Just 400) of
    Nothing -> recordFail s "parseProblemDetails multi returned Nothing"
    Just p -> do
      assertEq s "multi code" (Just "validation_failed") (problemCode p)
      assertEq s "multi errors"
        [ProblemError "field_required" (Just "address") "Required."]
        (problemErrors p)

  assertTrue s "mismatched problem status rejected"
    (isNothing (parseProblemDetails flatJson (Just 400)))

  -- Retry-After parsing (integer, HTTP-date, past date, malformed, huge overflow cap)
  let nowUtc = UTCTime (fromGregorian 2026 12 8) (secondsToDiffTime 43200) -- 12:00:00 GMT
  assertEq s "Retry-After integer" (Just 5) (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "5")])
  assertEq s "Retry-After huge capped" (Just 86400) (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "999999999999999")])
  assertEq s "Retry-After HTTP-date"
    (Just 15)
    (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "Tue, 08 Dec 2026 12:00:15 GMT")])
  assertEq s "Retry-After past HTTP-date returns Just 0"
    (Just 0)
    (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "Tue, 08 Dec 2026 11:59:00 GMT")])
  assertEq s "Retry-After malformed returns Nothing"
    Nothing
    (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "not-a-valid-date")])
  assertEq s "Retry-After negative returns Nothing"
    Nothing
    (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "-5")])
  assertEq s "Retry-After empty returns Nothing"
    Nothing
    (parseRetryAfterSeconds nowUtc [(CI.mk "Retry-After", "   ")])

  -- formatHttpException redacts InvalidRequestHeader bytes
  let redactedMsg =
        formatHttpException
          (HTTP.HttpExceptionRequest HTTP.defaultRequest (HTTP.InvalidRequestHeader "Authorization: HMAC-SHA256 pk_secret_leak"))
  assertTrue s "formatHttpException includes <redacted>" ("<redacted>" `T.isInfixOf` redactedMsg)
  assertFalse s "formatHttpException never leaks secret header bytes" ("pk_secret_leak" `T.isInfixOf` redactedMsg)
  assertFalse s "formatHttpException never leaks scheme in InvalidRequestHeader" ("HMAC-SHA256" `T.isInfixOf` redactedMsg)

testMockedClientWorkflows :: Suite -> IO ()
testMockedClientWorkflows s = do
  let makeCfg tr =
        (defaultClientConfig "pk_test_key" "sk_test_secret")
          { cfgTransport = Just tr
          , cfgClock = Just (pure 1700000000)
          , cfgSleepMs = Just (\_ -> pure ())
          , cfgMaxRetries = 2
          , cfgBaseDelayMs = 10
          }

  -- 1. createInvoice end-to-end with products & signature verification
  lastReqRef <- newIORef (Nothing :: Maybe TransportRequest)
  let invoiceRespJson = "{\"invoice_id\":\"inv_prod_1\",\"project_id\":\"prj_1\",\"status\":\"awaiting_client\",\"is_final\":false,\"is_test\":true,\"payment_url\":\"https://pay.paymos.io/i/inv_prod_1\",\"order\":{\"external_id\":\"order-product-single\",\"amount\":\"47.00\",\"currency\":\"USD\",\"products\":[{\"title\":\"Studio Pro\",\"description\":\"One-month access\",\"quantity\":2,\"unit_amount\":\"24.50\"}]},\"created_at\":1700000000,\"updated_at\":1700000000}"
      okTransport req = do
        writeIORef lastReqRef (Just req)
        pure (Right (TransportResponse 201 [] invoiceRespJson))
  case newClientWithTransport okTransport (makeCfg okTransport) of
    Left err -> recordFail s ("newClientWithTransport failed: " <> show err)
    Right client -> do
      let req = (defaultCreateInvoiceRequest "prj_1" "47.00" "USD" "order-product-single")
                  { createInvoiceProducts = Just [InvoiceProduct "Studio Pro" (Just "One-month access") 2 "24.50"] }
      eInv <- createInvoice client req
      case eInv of
        Left err -> recordFail s ("createInvoice failed: " <> show err)
        Right inv -> do
          assertEq s "decoded invoice_id" "inv_prod_1" (invoiceId inv)
          assertEq s "decoded invoice status" InvoiceAwaitingClient (invoiceStatus inv)
          assertEq s "decoded payment_url" "https://pay.paymos.io/i/inv_prod_1" (invoicePaymentUrl inv)
      mTr <- readIORef lastReqRef
      case mTr of
        Nothing -> recordFail s "transport was not called"
        Just tr -> do
          assertEq s "createInvoice URL" "https://api.paymos.io/v1/invoices" (trReqUrl tr)
          assertEq s "createInvoice method" "POST" (trReqMethod tr)
          assertEq s "createInvoice Content-Type"
            (Just "application/json")
            (lookup (CI.mk "Content-Type") (trReqHeaders tr))
          let bodyBs = maybe BS.empty id (trReqBody tr)
          case signRequest "pk_test_key" "sk_test_secret" "1700000000" "POST" "/v1/invoices" "" bodyBs of
            Left err -> recordFail s ("re-sign failed: " <> show err)
            Right expectedSig ->
              assertEq s "createInvoice Authorization matches canonical signRequest"
                (Just (TE.encodeUtf8 (signedAuthorization expectedSig)))
                (lookup (CI.mk "Authorization") (trReqHeaders tr))

  -- 2. GET retries on 503 and succeeds on 3rd attempt
  getCalls <- newIORef (0 :: Int)
  let flakyGetTransport _ = do
        n <- readIORef getCalls
        writeIORef getCalls (n + 1)
        if n < 2
          then pure (Right (TransportResponse 503 [] "{\"title\":\"Unavailable\",\"status\":503}"))
          else pure (Right (TransportResponse 200 [] "[{\"currency\":\"USDT\",\"available\":\"125.50\"}]"))
  case newClientWithTransport flakyGetTransport (makeCfg flakyGetTransport) of
    Left err -> recordFail s ("flakyGet client failed: " <> show err)
    Right client -> do
      eBals <- getBalances client
      total <- readIORef getCalls
      assertEq s "GET retried twice on 503 (3 calls total)" 3 total
      assertEq s "getBalances decoded" (Right [Balance "USDT" "125.50"]) eBals

  -- 3. POST does NOT retry on 500, DOES retry on 429 honoring Retry-After
  post500Calls <- newIORef (0 :: Int)
  let post500Transport _ = do
        modifyIORef' post500Calls (+ 1)
        pure (Right (TransportResponse 500 [] "{\"title\":\"Error\",\"status\":500}"))
  case newClientWithTransport post500Transport (makeCfg post500Transport) of
    Left err -> recordFail s ("post500 client failed: " <> show err)
    Right client -> do
      eRef <- createRefund client (CreateRefundRequest "inv_1" RefundFull "ref-1")
      n <- readIORef post500Calls
      assertEq s "POST never retries 500" 1 n
      assertTrue s "POST 500 returns Left" (isLeft eRef)

  post429Calls <- newIORef (0 :: Int)
  recordedSleeps <- newIORef ([] :: [Int])
  let refundJson = "{\"withdrawal_id\":\"wdr_9\",\"invoice_id\":\"inv_1\",\"mode\":\"full\",\"external_order_id\":\"ref-2\",\"status\":\"created\",\"is_final\":false,\"is_test\":true,\"amount\":\"10.00\",\"currency\":\"USDT\",\"network\":\"TRC20\",\"first_sender\":\"TAddr1\",\"created_at\":1700000000,\"type\":\"refund\",\"project_id\":\"prj_1\"}"
      post429Transport _ = do
        n <- readIORef post429Calls
        writeIORef post429Calls (n + 1)
        if n == 0
          then pure (Right (TransportResponse 429 [(CI.mk "Retry-After", "2")] "{\"title\":\"Rate Limit\",\"status\":429}"))
          else pure (Right (TransportResponse 201 [] refundJson))
      cfg429 = (makeCfg post429Transport) { cfgSleepMs = Just (\ms -> modifyIORef' recordedSleeps (<> [ms])) }
  case newClientWithTransport post429Transport cfg429 of
    Left err -> recordFail s ("post429 client failed: " <> show err)
    Right client -> do
      eRef <- createRefund client (CreateRefundRequest "inv_1" RefundFull "ref-2")
      n <- readIORef post429Calls
      sleeps <- readIORef recordedSleeps
      assertEq s "POST retries 429" 2 n
      assertEq s "429 honored Retry-After 2s (2000ms)" [2000] sleeps
      case eRef of
        Left err -> recordFail s ("createRefund after 429 failed: " <> show err)
        Right ref -> do
          assertEq s "decoded refund withdrawal_id" "wdr_9" (refundWithdrawalId ref)
          assertEq s "decoded refund mode" RefundFull (refundMode ref)

  -- 4. Redirect response (302) is NOT followed (fails immediately on 1st call)
  redirCalls <- newIORef (0 :: Int)
  let redirTransport _ = do
        modifyIORef' redirCalls (+ 1)
        pure (Right (TransportResponse 302 [(CI.mk "Location", "https://evil.example/leak")] ""))
  case newClientWithTransport redirTransport (makeCfg redirTransport) of
    Left err -> recordFail s ("redir client failed: " <> show err)
    Right client -> do
      eTime <- getServerTime client
      n <- readIORef redirCalls
      assertEq s "302 redirect never followed (1 call)" 1 n
      case eTime of
        Left (PaymosApiError info) -> assertEq s "302 surfaced as PaymosApiError" 302 (apiErrorStatus info)
        other -> recordFail s ("expected 302 PaymosApiError, got: " <> show other)

  -- 5. Response size cap enforced
  let oversizedTransport _ = pure (Right (TransportResponse 200 [] (BS.replicate 200 0x61)))
      tinyCapCfg = (makeCfg oversizedTransport) { cfgMaxResponseBytes = 64 }
  case newClientWithTransport oversizedTransport tinyCapCfg of
    Left err -> recordFail s ("tinyCap client failed: " <> show err)
    Right client -> do
      eTime <- getServerTime client
      assertEq s "response exceeding max bytes rejected" (Left (PaymosResponseTooLargeError 64)) eTime

  -- 6. listInvoices canonical query, cancelInvoice, getInvoice, getRefund, listRefunds
  listReqRef <- newIORef (Nothing :: Maybe TransportRequest)
  let listTransport req = do
        writeIORef listReqRef (Just req)
        pure (Right (TransportResponse 200 [] "{\"items\":[],\"next_cursor\":null}"))
  case newClientWithTransport listTransport (makeCfg listTransport) of
    Left err -> recordFail s ("listTransport client failed: " <> show err)
    Right client -> do
      let params =
            defaultInvoiceListParams
              { invoiceListLimit = Just 50
              , invoiceListProjectId = Just "prj/a"
              , invoiceListStatus = Just [InvoicePaidOver, InvoicePaid]
              }
      ePage <- listInvoices client params
      assertEq s "listInvoices empty page" (Right (CursorPage [] Nothing)) ePage
      mTr <- readIORef listReqRef
      case mTr of
        Nothing -> recordFail s "listInvoices transport not called"
        Just tr -> do
          assertEq s "listInvoices canonical query URL"
            "https://api.paymos.io/v1/invoices?limit=50&project_id=prj%2Fa&status=paid&status=paid_over"
            (trReqUrl tr)
          assertTrue s "listInvoices GET omits Content-Type"
            (isNothing (lookup (CI.mk "Content-Type") (trReqHeaders tr)))
      eBadId <- getInvoice client "../admin"
      assertTrue s "getInvoice rejects path traversal id" (isLeft eBadId)
      eBadCancel <- cancelInvoice client "inv_1" "   "
      assertTrue s "cancelInvoice rejects blank reason" (isLeft eBadCancel)
      eRefPage <- listRefunds client (defaultRefundListParams { refundListLimit = Just 10 })
      assertEq s "listRefunds empty page" (Right (CursorPage [] Nothing)) eRefPage
      eBadRefId <- getRefund client "wdr/../../x"
      assertTrue s "getRefund rejects slash in id" (isLeft eBadRefId)

  cancelReqRef <- newIORef (Nothing :: Maybe TransportRequest)
  let cancelTransport req = do
        writeIORef cancelReqRef (Just req)
        pure (Right (TransportResponse 200 [] invoiceRespJson))
  case newClientWithTransport cancelTransport (makeCfg cancelTransport) of
    Left err -> recordFail s ("cancelTransport client failed: " <> show err)
    Right client -> do
      eCancelled <- cancelInvoice client "inv_prod_1" "Customer cancelled"
      assertTrue s "cancelInvoice succeeds" (isRight eCancelled)
      mTr <- readIORef cancelReqRef
      case mTr of
        Nothing -> recordFail s "cancelInvoice transport not called"
        Just tr -> do
          assertEq s "cancelInvoice path" "https://api.paymos.io/v1/invoices/inv_prod_1/cancel" (trReqUrl tr)
          assertEq s "cancelInvoice body" (Just "{\"reason\":\"Customer cancelled\"}") (trReqBody tr)

  -- 7. Client config validation: SSRF base URL, timeout bounds, invalid credentials
  let noopTr _ = pure (Right (TransportResponse 200 [] "{}"))
      baseCfg = makeCfg noopTr
  assertTrue s "newClient rejects http base_url"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgBaseUrl = "http://api.paymos.io" })))
  assertTrue s "newClient rejects IPv4 SSRF base_url"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgBaseUrl = "https://127.0.0.1" })))
  assertTrue s "newClient rejects IPv6 SSRF base_url"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgBaseUrl = "https://[::1]" })))
  assertTrue s "newClient rejects timeout 0"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgTimeoutSeconds = 0 })))
  assertTrue s "newClient rejects timeout -5"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgTimeoutSeconds = -5 })))
  assertTrue s "newClient rejects timeout 2148 (> 2147)"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgTimeoutSeconds = 2148 })))
  assertTrue s "newClient accepts timeout 2147"
    (isRight (newClientWithTransport noopTr (baseCfg { cfgTimeoutSeconds = 2147 })))
  assertTrue s "newClient rejects invalid api_key"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgApiKey = "pk_bad:colon" })))
  assertTrue s "newClient rejects invalid api_secret"
    (isLeft (newClientWithTransport noopTr (baseCfg { cfgApiSecret = "sk_bad\r\n" })))

  -- 8. Transport-error retries (GET retries with fresh timestamp + fresh HMAC; POST does not retry)
  trGetReqs <- newIORef ([] :: [TransportRequest])
  trClockVal <- newIORef (1700000000 :: Int64)
  let trGetTransport req = do
        modifyIORef' trGetReqs (<> [req])
        reqs <- readIORef trGetReqs
        if length reqs < 2
          then pure (Left (PaymosTransportError "transient connection reset"))
          else pure (Right (TransportResponse 200 [] "{\"server_time\":1700000005}"))
      advancingClock = do
        cur <- readIORef trClockVal
        writeIORef trClockVal (cur + 5)
        pure cur
      trGetCfg = (makeCfg trGetTransport) { cfgClock = Just advancingClock }
  case newClientWithTransport trGetTransport trGetCfg of
    Left err -> recordFail s ("trGet client failed: " <> show err)
    Right client -> do
      eTime <- getServerTime client
      assertEq s "GET succeeds after transport retry" (Right (ServerTime 1700000005)) eTime
      reqs <- readIORef trGetReqs
      assertEq s "GET transport retried once (2 attempts)" 2 (length reqs)
      case reqs of
        [r1, r2] -> do
          let ts1 = lookup (CI.mk "X-Request-Timestamp") (trReqHeaders r1)
              ts2 = lookup (CI.mk "X-Request-Timestamp") (trReqHeaders r2)
              auth1 = lookup (CI.mk "Authorization") (trReqHeaders r1)
              auth2 = lookup (CI.mk "Authorization") (trReqHeaders r2)
          assertEq s "retry attempt 1 timestamp" (Just "1700000000") ts1
          assertEq s "retry attempt 2 fresh timestamp" (Just "1700000005") ts2
          assertTrue s "retry attempt 2 has fresh Authorization signature" (auth1 /= auth2)
          case ( signRequest "pk_test_key" "sk_test_secret" "1700000000" "GET" "/v1/time" "" BS.empty
               , signRequest "pk_test_key" "sk_test_secret" "1700000005" "GET" "/v1/time" "" BS.empty
               ) of
            (Right s1, Right s2) -> do
              assertEq s "attempt 1 HMAC matches ts=1700000000" (Just (TE.encodeUtf8 (signedAuthorization s1))) auth1
              assertEq s "attempt 2 HMAC matches ts=1700000005" (Just (TE.encodeUtf8 (signedAuthorization s2))) auth2
            _ -> recordFail s "signRequest failed in retry signature verification"
        _ -> recordFail s "expected exactly 2 transport attempts"

  trPostCalls <- newIORef (0 :: Int)
  let trPostTransport _ = do
        modifyIORef' trPostCalls (+ 1)
        pure (Left (PaymosTransportError "connection reset on POST"))
  case newClientWithTransport trPostTransport (makeCfg trPostTransport) of
    Left err -> recordFail s ("trPost client failed: " <> show err)
    Right client -> do
      ePost <- createRefund client (CreateRefundRequest "inv_1" RefundFull "ref-tr-1")
      n <- readIORef trPostCalls
      assertEq s "POST never retries transport error" 1 n
      assertTrue s "POST transport error returns Left" (isLeft ePost)

  -- 9. confirmInvoicePayment, simulateInvoicePayment, and simulateRefund
  actionReqRef <- newIORef (Nothing :: Maybe TransportRequest)
  let invActionTransport req = do
        writeIORef actionReqRef (Just req)
        pure (Right (TransportResponse 200 [] invoiceRespJson))
  case newClientWithTransport invActionTransport (makeCfg invActionTransport) of
    Left err -> recordFail s ("invAction client failed: " <> show err)
    Right client -> do
      eConf <- confirmInvoicePayment client "inv_prod_1" "usdt" "trc20"
      assertTrue s "confirmInvoicePayment succeeds" (isRight eConf)
      mConfTr <- readIORef actionReqRef
      case mConfTr of
        Nothing -> recordFail s "confirmInvoicePayment transport not called"
        Just tr -> do
          assertEq s "confirmInvoicePayment URL"
            "https://api.paymos.io/v1/invoices/inv_prod_1/confirm-payment"
            (trReqUrl tr)
          case eitherDecodeStrict' (maybe BS.empty id (trReqBody tr)) :: Either String Value of
            Right (Object obj) -> do
              assertEq s "confirmInvoicePayment currency" (Just (String "USDT")) (KM.lookup (Key.fromText "currency") obj)
              assertEq s "confirmInvoicePayment network" (Just (String "TRC20")) (KM.lookup (Key.fromText "network") obj)
            other -> recordFail s ("confirmInvoicePayment body decode failed: " <> show other)

      eSimInv <- simulateInvoicePayment client "inv_prod_1" SimPaidLate
      assertTrue s "simulateInvoicePayment succeeds" (isRight eSimInv)
      mSimTr <- readIORef actionReqRef
      case mSimTr of
        Nothing -> recordFail s "simulateInvoicePayment transport not called"
        Just tr -> do
          assertEq s "simulateInvoicePayment URL"
            "https://api.paymos.io/v1/sandbox/invoices/inv_prod_1/simulate-payment"
            (trReqUrl tr)
          assertEq s "simulateInvoicePayment body"
            (Just "{\"stage\":\"paid_late\"}")
            (trReqBody tr)

  refSimReqRef <- newIORef (Nothing :: Maybe TransportRequest)
  let refSimTransport req = do
        writeIORef refSimReqRef (Just req)
        pure (Right (TransportResponse 200 [] refundJson))
  case newClientWithTransport refSimTransport (makeCfg refSimTransport) of
    Left err -> recordFail s ("refSim client failed: " <> show err)
    Right client -> do
      eSimRef <- simulateRefund client "wdr_9" SimRefundCompleted
      assertTrue s "simulateRefund succeeds" (isRight eSimRef)
      mRefSimTr <- readIORef refSimReqRef
      case mRefSimTr of
        Nothing -> recordFail s "simulateRefund transport not called"
        Just tr -> do
          assertEq s "simulateRefund URL"
            "https://api.paymos.io/v1/sandbox/refunds/wdr_9/simulate"
            (trReqUrl tr)
          assertEq s "simulateRefund body"
            (Just "{\"status\":\"completed\"}")
            (trReqBody tr)
      eBadSimRef <- simulateRefund client "../bad" SimRefundFailed
      assertTrue s "simulateRefund rejects traversal id" (isLeft eBadSimRef)

  -- 10. Bounded paginateCursor (multi-page, max_pages cap, repeated cursor rejection)
  eAllItems <-
    paginateCursor defaultMaxPages $ \mCursor ->
      case mCursor of
        Nothing      -> pure (Right (CursorPage ["a" :: Text, "b"] (Just "c1")))
        Just "c1"    -> pure (Right (CursorPage ["c"] (Just "c2")))
        Just "c2"    -> pure (Right (CursorPage ["d"] Nothing))
        Just unknown -> pure (Left (PaymosValidationError ("unexpected cursor: " <> unknown)))
  assertEq s "paginateCursor collects all pages" (Right ["a", "b", "c", "d"]) eAllItems

  pageCounter <- newIORef (0 :: Int)
  eBounded <-
    paginateCursor 2 $ \_ -> do
      n <- readIORef pageCounter
      writeIORef pageCounter (n + 1)
      pure (Right (CursorPage [n] (Just ("cur_" <> T.pack (show n)))))
  totalFetched <- readIORef pageCounter
  assertEq s "paginateCursor respects max_pages cap" (Right [0, 1]) eBounded
  assertEq s "paginateCursor fetched exactly 2 pages" 2 totalFetched

  eBadMaxPages <- paginateCursor 0 (\_ -> pure (Right (CursorPage ([] :: [Text]) Nothing)))
  assertTrue s "paginateCursor rejects max_pages <= 0" (isLeft eBadMaxPages)

  eRepeated <-
    paginateCursor 10 $ \mCursor ->
      case mCursor of
        Nothing   -> pure (Right (CursorPage ["x" :: Text] (Just "dup_cursor")))
        Just _    -> pure (Right (CursorPage ["y"] (Just "dup_cursor")))
  assertTrue s "paginateCursor rejects repeated cursor" (isLeft eRepeated)

main :: IO ()
main = do
  ref <- newIORef (TestCounters 0 0)
  let suite = Suite ref
  testProductCatalog suite
  testCoreSigningVectors suite
  testCoreAndTonWebhookVectors suite
  testWebhookSecurity suite
  testBaseUrlAntiSsrf suite
  testPathQueryAndCredentialHardening suite
  testDecimalUtf16AndDomainValidation suite
  testProblemDetailsAndRetryAfter suite
  testMockedClientWorkflows suite
  finalCounts <- readIORef ref
  putStrLn $
    "paymos-sdk-test: "
      <> show (tcPassed finalCounts)
      <> " passed, "
      <> show (tcFailed finalCounts)
      <> " failed."
  when (tcFailed finalCounts > 0) exitFailure
  exitSuccess
