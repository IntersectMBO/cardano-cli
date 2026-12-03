{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

module Cardano.CLI.Byron.Vote
  ( readByronVote
  , runVoteCreation
  , submitByronVote
  )
where

import Cardano.Api
  ( SocketPath
  , deserialiseFromRawBytes
  , serialiseToRawBytes
  )
import Cardano.Api.Byron
import Cardano.Api.Consensus (condense, txId)

import Cardano.CLI.Byron.Key (readByronSigningKey)
import Cardano.CLI.Byron.Tx (nodeSubmitTx)
import Cardano.CLI.Byron.UpdateProposal
  ( readByronUpdateProposal
  )
import Cardano.CLI.Compatible.Exception
import Cardano.CLI.Helper (ensureNewFileLBS)
import Cardano.CLI.Read (readFileCli)
import Cardano.CLI.Type.Common

import Control.Tracer (stdoutTracer, traceWith)

runVoteCreation
  :: NetworkId
  -> SigningKeyFile In
  -> FilePath
  -> Bool
  -> FilePath
  -> CIO e ()
runVoteCreation nw sKey upPropFp voteBool outputFp = do
  sK <- fromExceptTCli $ readByronSigningKey NonLegacyByronKeyFormat sKey
  proposal <- readByronUpdateProposal upPropFp
  let vote = makeByronVote nw sK proposal voteBool
  ensureNewFileLBS outputFp $
    serialiseToRawBytes vote

submitByronVote
  :: SocketPath
  -> NetworkId
  -> FilePath
  -> CIO e ()
submitByronVote nodeSocketPath network voteFp = do
  vote <- readByronVote voteFp
  let genTx = toByronLedgertoByronVote vote
  fromStdoutIOCli $ traceWith stdoutTracer ("Vote TxId: " ++ condense (txId genTx))
  nodeSubmitTx nodeSocketPath network genTx

readByronVote :: FilePath -> CIO e ByronVote
readByronVote fp = do
  voteBs <- readFileCli fp
  let voteResult = deserialiseFromRawBytes AsByronVote voteBs
  fromEitherCli voteResult
