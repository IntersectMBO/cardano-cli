module Cardano.CLI.EraBased.Transaction.Internal.Account
  ( convertDirectDeposits
  , convertAccountBalanceIntervals
  )
where

import Cardano.Api

import Cardano.CLI.Read (findDuplicates)
import Cardano.CLI.Type.Error.TxCmdError
import Cardano.Ledger.Address qualified as L
import Cardano.Ledger.Dijkstra.Scripts qualified as L

import Data.Map.Strict qualified as Map

-- | Reject duplicate recipients before converting deposits to the ledger map.
convertDirectDeposits :: [(StakeAddress, Lovelace)] -> Either TxCmdError L.DirectDeposits
convertDirectDeposits deposits =
  case findDuplicates (map fst deposits) of
    [] ->
      Right
        $ L.DirectDeposits
        $ Map.fromList [(toShelleyStakeAddr address, amount) | (address, amount) <- deposits]
    duplicates -> Left $ TxCmdDuplicateDirectDeposits duplicates

-- | An account may occur once in each interval field. Never silently discard
-- assertions by constructing a map before checking for duplicate addresses.
convertAccountBalanceIntervals
  :: String
  -> [(StakeAddress, L.AccountBalanceInterval era)]
  -> Either TxCmdError (L.AccountBalanceIntervals era)
convertAccountBalanceIntervals option intervals =
  case findDuplicates (map fst intervals) of
    [] ->
      Right
        $ L.AccountBalanceIntervals
        $ Map.fromList [(toShelleyStakeAddr address, interval) | (address, interval) <- intervals]
    duplicates -> Left $ TxCmdDuplicateAccountBalanceIntervals option duplicates
