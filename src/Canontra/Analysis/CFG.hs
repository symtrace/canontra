{- |
Module      : Canontra.Analysis.CFG
Description : Control-Flow Graph (CFG) builder and basic block partitioner.

This module partitions function bodies into basic blocks, tracks conditional
branch edges, loop back-edges, switches, match cases, and exception jumps
in linear time O(|V| + |E|).
-}
module Canontra.Analysis.CFG
  ( BlockId
  , BranchCondition (..)
  , BlockTerminator (..)
  , BasicBlock (..)
  , CFGEdge (..)
  , ControlFlowGraph (..)
  , buildCFGs
  , buildFunctionCFG
  , formatCFG
  ) where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Canontra.IR.Declaration
import Canontra.IR.Expression
import Canontra.IR.Program

type BlockId = Int

data BranchCondition
  = CondTrue Expr
  | CondFalse Expr
  | CondCase Expr
  | CondDefault
  | CondUnconditional
  | CondException Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, NFData)

data BlockTerminator
  = TermReturn (Maybe Expr)
  | TermBranch Expr BlockId BlockId
  | TermJump BlockId
  | TermSwitch Expr [(Expr, BlockId)] (Maybe BlockId)
  | TermRaise (Maybe Expr)
  | TermExit
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, NFData)

data BasicBlock = BasicBlock
  { bbId         :: BlockId
  , bbStatements :: [Stmt]
  , bbTerminator :: BlockTerminator
  } deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, NFData)

data CFGEdge = CFGEdge
  { edgeFrom      :: BlockId
  , edgeTo        :: BlockId
  , edgeCondition :: BranchCondition
  } deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, NFData)

data ControlFlowGraph = ControlFlowGraph
  { cfgFunction :: Text
  , cfgEntry    :: BlockId
  , cfgBlocks   :: [BasicBlock]
  , cfgEdges    :: [CFGEdge]
  } deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, NFData)

-- | Build CFGs for all functions, methods, and receivers in a Program.
buildCFGs :: Program -> [ControlFlowGraph]
buildCFGs (Program modules _) =
  concatMap extractModuleCFGs modules

extractModuleCFGs :: Module -> [ControlFlowGraph]
extractModuleCFGs (Module modName _ decls stmts) =
  let topCFG = if null stmts then [] else [buildFunctionCFG ("<top-level:" <> modName <> ">") stmts]
      declCFGs = concatMap extractDeclCFGs decls
  in topCFG ++ declCFGs

extractDeclCFGs :: Declaration -> [ControlFlowGraph]
extractDeclCFGs decl = case decl of
  DeclFunction fn ->
    [buildFunctionCFG (fnName fn) (fnBody fn)]
  DeclClass cls ->
    [buildFunctionCFG (clsName cls <> "." <> fnName m) (fnBody m) | m <- clsMethods cls]
  DeclStruct st ->
    [buildFunctionCFG (stName st <> "." <> fnName m) (fnBody m) | m <- stMethods st]
  DeclTrait tr ->
    [buildFunctionCFG (trName tr <> "." <> fnName m) (fnBody m) | m <- trMethods tr]
  DeclImpl imp ->
    [buildFunctionCFG (impTarget imp <> "." <> fnName m) (fnBody m) | m <- impMethods imp]
  DeclReceiver rc fn ->
    [buildFunctionCFG (rcTypeName rc <> "." <> fnName fn) (fnBody fn)]
  _ -> []

-- | Build a ControlFlowGraph for a sequence of statements with entry block 0.
buildFunctionCFG :: Text -> [Stmt] -> ControlFlowGraph
buildFunctionCFG fnName stmts =
  let (blocks, edges, _) = partitionBlocksWithDefers [] 0 stmts 1
      sortedBlocks = sortBy (comparing bbId) blocks
      sortedEdges  = sortBy (comparing (\e -> (edgeFrom e, edgeTo e, edgeCondition e))) edges
  in ControlFlowGraph fnName 0 sortedBlocks sortedEdges

partitionBlocksWithDefers :: [Expr] -> BlockId -> [Stmt] -> BlockId -> ([BasicBlock], [CFGEdge], BlockId)
partitionBlocksWithDefers defers curId [] nextId
  | null defers = ([BasicBlock curId [] TermExit], [], nextId)
  | otherwise =
      let deferBlockId = nextId
          curBlock = BasicBlock curId [] (TermJump deferBlockId)
          deferBlock = BasicBlock deferBlockId [StmtExpr d | d <- defers] TermExit
          edges =
            [ CFGEdge curId deferBlockId CondUnconditional
            , CFGEdge curId deferBlockId (CondException "defer")
            ]
      in ([curBlock, deferBlock], edges, deferBlockId + 1)

partitionBlocksWithDefers defers curId (s:ss) nextId = case s of
  StmtDefer dExpr ->
    let nextDefers = dExpr : defers
        nextBlockId = nextId
        (nextBlocks, nextEdges, nextId1) = partitionBlocksWithDefers nextDefers nextBlockId ss (nextBlockId + 1)
        thisBlock = BasicBlock curId [StmtDefer dExpr] (TermJump nextBlockId)
        edges =
          [ CFGEdge curId nextBlockId CondUnconditional
          , CFGEdge curId nextBlockId (CondException "defer")
          ] ++ nextEdges
    in (thisBlock : nextBlocks, edges, nextId1)

  StmtReturn me ->
    if null defers
      then ([BasicBlock curId [StmtReturn me] (TermReturn me)], [], nextId)
      else
        let deferBlockId = nextId
            curBlock = BasicBlock curId [StmtReturn me] (TermJump deferBlockId)
            deferBlock = BasicBlock deferBlockId [StmtExpr d | d <- defers] (TermReturn me)
            edges =
              [ CFGEdge curId deferBlockId CondUnconditional
              , CFGEdge curId deferBlockId (CondException "defer")
              ]
        in ([curBlock, deferBlock], edges, deferBlockId + 1)

  StmtRaise me _ ->
    if null defers
      then ([BasicBlock curId [StmtRaise me Nothing] (TermRaise me)], [], nextId)
      else
        let deferBlockId = nextId
            curBlock = BasicBlock curId [StmtRaise me Nothing] (TermJump deferBlockId)
            deferBlock = BasicBlock deferBlockId [StmtExpr d | d <- defers] (TermRaise me)
            edges = [CFGEdge curId deferBlockId (CondException "defer")]
        in ([curBlock, deferBlock], edges, deferBlockId + 1)

  StmtIf cond thenStmts elseStmts ->
    let thenBlockId = nextId
        (thenBlocks, thenEdges, nextId1) = partitionBlocksWithDefers defers thenBlockId thenStmts (thenBlockId + 1)
        elseBlockId = nextId1
        (elseBlocks, elseEdges, nextId2) = partitionBlocksWithDefers defers elseBlockId elseStmts (elseBlockId + 1)
        joinBlockId = nextId2
        (joinBlocks, joinEdges, nextId3) = partitionBlocksWithDefers defers joinBlockId ss (joinBlockId + 1)

        (condBlocks, condEdges, nextId4) = decomposeCondition curId cond thenBlockId elseBlockId nextId3
        joinFromThen = [CFGEdge thenBlockId joinBlockId CondUnconditional | not (null ss)]
        joinFromElse = [CFGEdge elseBlockId joinBlockId CondUnconditional | not (null ss)]

        allBlocks = condBlocks ++ thenBlocks ++ elseBlocks ++ joinBlocks
        allEdges  = condEdges ++ joinFromThen ++ joinFromElse ++ thenEdges ++ elseEdges ++ joinEdges
    in (allBlocks, allEdges, nextId4)

  StmtWhile cond bodyStmts elseStmts ->
    let bodyBlockId = nextId
        (bodyBlocks, bodyEdges, nextId1) = partitionBlocksWithDefers defers bodyBlockId bodyStmts (bodyBlockId + 1)
        exitBlockId = nextId1
        (exitBlocks, exitEdges, nextId2) = partitionBlocksWithDefers defers exitBlockId (elseStmts ++ ss) (exitBlockId + 1)

        (condBlocks, condEdges, nextId3) = decomposeCondition curId cond bodyBlockId exitBlockId nextId2
        edges = condEdges ++ [CFGEdge bodyBlockId curId CondUnconditional] ++ bodyEdges ++ exitEdges
        blocks = condBlocks ++ bodyBlocks ++ exitBlocks
    in (blocks, edges, nextId3)

  StmtFor _ iter bodyStmts elseStmts ->
    let bodyBlockId = nextId
        (bodyBlocks, bodyEdges, nextId1) = partitionBlocksWithDefers defers bodyBlockId bodyStmts (bodyBlockId + 1)
        exitBlockId = nextId1
        (exitBlocks, exitEdges, nextId2) = partitionBlocksWithDefers defers exitBlockId (elseStmts ++ ss) (exitBlockId + 1)

        headerBlock = BasicBlock curId [] (TermBranch iter bodyBlockId exitBlockId)
        edges =
          [ CFGEdge curId bodyBlockId (CondTrue iter)
          , CFGEdge curId exitBlockId (CondFalse iter)
          , CFGEdge bodyBlockId curId CondUnconditional
          ] ++ bodyEdges ++ exitEdges
        blocks = headerBlock : (bodyBlocks ++ exitBlocks)
    in (blocks, edges, nextId2)

  StmtLoop bodyStmts ->
    let bodyBlockId = nextId
        (bodyBlocks, bodyEdges, nextId1) = partitionBlocksWithDefers defers bodyBlockId bodyStmts (bodyBlockId + 1)
        headerBlock = BasicBlock curId [] (TermJump bodyBlockId)
        edges = [CFGEdge curId bodyBlockId CondUnconditional, CFGEdge bodyBlockId curId CondUnconditional] ++ bodyEdges
    in (headerBlock : bodyBlocks, edges, nextId1)

  StmtSwitch expr cases defaultStmts ->
    let (caseBlocks, caseEdges, caseTerms, nextId1) = foldl stepCase ([], [], [], nextId) cases
        exitBlockId = nextId1
        (defBlocks, defEdges, nextId2) = partitionBlocksWithDefers defers exitBlockId (defaultStmts ++ ss) (exitBlockId + 1)
        headerBlock = BasicBlock curId [] (TermSwitch expr caseTerms (Just exitBlockId))
        caseHeaderEdges = [CFGEdge curId bId (CondCase cExpr) | (cExpr, bId) <- caseTerms]
        defHeaderEdge = CFGEdge curId exitBlockId CondDefault
        allBlocks = headerBlock : (caseBlocks ++ defBlocks)
        allEdges = caseHeaderEdges ++ [defHeaderEdge] ++ caseEdges ++ defEdges
    in (allBlocks, allEdges, nextId2)
    where
      stepCase (bAcc, eAcc, tAcc, nId) (cExpr, cStmts) =
        let cBlockId = nId
            (cBlocks, cEdges, nId1) = partitionBlocksWithDefers defers cBlockId cStmts (cBlockId + 1)
        in (bAcc ++ cBlocks, eAcc ++ cEdges, tAcc ++ [(cExpr, cBlockId)], nId1)

  StmtMatch expr cases ->
    let (caseBlocks, caseEdges, caseTerms, nextId1) = foldl stepCase ([], [], [], nextId) cases
        exitBlockId = nextId1
        (exitBlocks, exitEdges, nextId2) = partitionBlocksWithDefers defers exitBlockId ss (exitBlockId + 1)
        headerBlock = BasicBlock curId [] (TermSwitch expr caseTerms (Just exitBlockId))
        caseHeaderEdges = [CFGEdge curId bId (CondCase cExpr) | (cExpr, bId) <- caseTerms]
        allBlocks = headerBlock : (caseBlocks ++ exitBlocks)
        allEdges = caseHeaderEdges ++ caseEdges ++ exitEdges
    in (allBlocks, allEdges, nextId2)
    where
      stepCase (bAcc, eAcc, tAcc, nId) mc =
        let cBlockId = nId
            (cBlocks, cEdges, nId1) = partitionBlocksWithDefers defers cBlockId (mcBody mc) (cBlockId + 1)
        in (bAcc ++ cBlocks, eAcc ++ cEdges, tAcc ++ [(mcPattern mc, cBlockId)], nId1)

  StmtTry tryBody handlers elseBody finallyBody ->
    let joinBlockId = nextId
        (joinBlocks, joinEdges, nextId1) = partitionBlocksWithDefers defers joinBlockId ss (joinBlockId + 1)

        (hasFinally, finBlockId, finBlocks, finEdges, nextId2) =
          if null finallyBody
          then (False, joinBlockId, [], [], nextId1)
          else
            let fId = nextId1
                (fBlocks, fEdges, n2) = partitionBlocksWithDefers defers fId finallyBody (fId + 1)
                fJoinEdge = [CFGEdge fId joinBlockId CondUnconditional | not (null ss)]
            in (True, fId, fBlocks, fEdges ++ fJoinEdge, n2)

        afterTryTarget = finBlockId

        (elseBlockId, elseBlocks, elseEdges, nextId3) =
          if null elseBody
          then (afterTryTarget, [], [], nextId2)
          else
            let eId = nextId2
                (eBlocks, eEdges, n3) = partitionBlocksWithDefers defers eId elseBody (eId + 1)
                eTargetEdge = [CFGEdge eId afterTryTarget CondUnconditional]
            in (eId, eBlocks, eEdges ++ eTargetEdge, n3)

        (caseBlocks, caseEdges, handlerEntries, nextId4) =
          foldl (stepHandler afterTryTarget) ([], [], [], nextId3) handlers

        tryBlockId = nextId4
        (tryBlocks, tryEdges, nextId5) = partitionBlocksWithDefers defers tryBlockId tryBody (tryBlockId + 1)

        entryBlock = BasicBlock curId [] (TermJump tryBlockId)
        entryEdge = CFGEdge curId tryBlockId CondUnconditional

        tryToElseEdge = [CFGEdge tryBlockId elseBlockId CondUnconditional]

        handlerEdges =
          [ CFGEdge tryBlockId hId (CondException (formatExcExpr mExpr))
          | (mExpr, hId) <- handlerEntries
          ]

        unwindEdge =
          [ CFGEdge tryBlockId finBlockId (CondException "*")
          | hasFinally
          ]

        allBlocks = entryBlock : (tryBlocks ++ elseBlocks ++ caseBlocks ++ finBlocks ++ joinBlocks)
        allEdges =
          [entryEdge]
          ++ tryToElseEdge
          ++ handlerEdges
          ++ unwindEdge
          ++ tryEdges
          ++ elseEdges
          ++ caseEdges
          ++ finEdges
          ++ joinEdges
    in (allBlocks, allEdges, nextId5)
    where
      stepHandler targetId (bAcc, eAcc, hAcc, nId) (mExcExpr, _, hStmts) =
        let hBlockId = nId
            (hBlocks, hEdges, nId1) = partitionBlocksWithDefers defers hBlockId hStmts (hBlockId + 1)
            hExitEdge = [CFGEdge hBlockId targetId CondUnconditional]
        in (bAcc ++ hBlocks, eAcc ++ hEdges ++ hExitEdge, hAcc ++ [(mExcExpr, hBlockId)], nId1)

  StmtWith items body ->
    partitionDisposalBlock defers curId items body ss nextId False

  StmtAsyncWith items body ->
    partitionDisposalBlock defers curId items body ss nextId True

  _ | stmtHasTryOp s ->
      let tryExpr = fromMaybe (ExprTryOp (ExprId "?")) (findStmtTryOp s)
          okBlockId = nextId
          errBlockId = okBlockId + 1
          errBlock = BasicBlock errBlockId [StmtExpr d | d <- defers] (TermReturn Nothing)
          (okBlocks, okEdges, nextId1) = partitionBlocksWithDefers defers okBlockId ss (errBlockId + 1)
          curBlock = BasicBlock curId [s] (TermBranch tryExpr okBlockId errBlockId)
          tryEdges =
            [ CFGEdge curId okBlockId (CondTrue tryExpr)
            , CFGEdge curId errBlockId (CondException "?")
            ]
      in (curBlock : errBlock : okBlocks, tryEdges ++ okEdges, nextId1)

  _ ->
    -- Collect non-branching statements into current block
    let (linear, rest) = span isLinearStmt (s:ss)
    in case rest of
      [] ->
        if null defers
          then ([BasicBlock curId linear TermExit], [], nextId)
          else
            let deferBlockId = nextId
                thisBlock = BasicBlock curId linear (TermJump deferBlockId)
                deferBlock = BasicBlock deferBlockId [StmtExpr d | d <- defers] TermExit
                edges =
                  [ CFGEdge curId deferBlockId CondUnconditional
                  , CFGEdge curId deferBlockId (CondException "defer")
                  ]
            in ([thisBlock, deferBlock], edges, deferBlockId + 1)
      (r:rs) ->
        let nextBlockId = nextId
            (nextBlocks, nextEdges, nextId1) = partitionBlocksWithDefers defers nextBlockId (r:rs) (nextBlockId + 1)
            thisBlock = BasicBlock curId linear (TermJump nextBlockId)
            edge = CFGEdge curId nextBlockId CondUnconditional
        in (thisBlock : nextBlocks, edge : nextEdges, nextId1)

partitionDisposalBlock :: [Expr] -> BlockId -> [(Expr, Maybe Expr)] -> [Stmt] -> [Stmt] -> BlockId -> Bool -> ([BasicBlock], [CFGEdge], BlockId)
partitionDisposalBlock defers curId items body ss nextId _isAsync =
  let resourceStmts = [StmtAssign (maybe [] pure mTarget) resExpr | (resExpr, mTarget) <- items]
      bodyBlockId = nextId
      (bodyBlocks, bodyEdges, nextId1) = partitionBlocksWithDefers defers bodyBlockId body (bodyBlockId + 1)
      cleanupBlockId = nextId1
      joinBlockId = cleanupBlockId + 1
      cleanupBlock = BasicBlock cleanupBlockId [] (TermJump joinBlockId)
      (joinBlocks, joinEdges, nextId2) = partitionBlocksWithDefers defers joinBlockId ss (joinBlockId + 1)

      entryBlock = BasicBlock curId resourceStmts (TermJump bodyBlockId)
      entryEdge = CFGEdge curId bodyBlockId CondUnconditional
      exitCleanEdge = CFGEdge bodyBlockId cleanupBlockId CondUnconditional
      exceptCleanEdge = CFGEdge bodyBlockId cleanupBlockId (CondException "*")
      cleanupToJoinEdge = [CFGEdge cleanupBlockId joinBlockId CondUnconditional | not (null ss)]

      allBlocks = entryBlock : (bodyBlocks ++ [cleanupBlock] ++ joinBlocks)
      allEdges = entryEdge : exitCleanEdge : exceptCleanEdge : (cleanupToJoinEdge ++ bodyEdges ++ joinEdges)
  in (allBlocks, allEdges, nextId2)

decomposeCondition :: BlockId -> Expr -> BlockId -> BlockId -> BlockId -> ([BasicBlock], [CFGEdge], BlockId)
decomposeCondition curBId (ExprBinary OpAnd left right) trueTarget falseTarget nextAvailId =
  let rightBlockId = nextAvailId
      (leftBlocks, leftEdges, nextId1) = decomposeCondition curBId left rightBlockId falseTarget (rightBlockId + 1)
      (rightBlocks, rightEdges, nextId2) = decomposeCondition rightBlockId right trueTarget falseTarget nextId1
  in (leftBlocks ++ rightBlocks, leftEdges ++ rightEdges, nextId2)
decomposeCondition curBId (ExprBinary OpOr left right) trueTarget falseTarget nextAvailId =
  let rightBlockId = nextAvailId
      (leftBlocks, leftEdges, nextId1) = decomposeCondition curBId left trueTarget rightBlockId (rightBlockId + 1)
      (rightBlocks, rightEdges, nextId2) = decomposeCondition rightBlockId right trueTarget falseTarget nextId1
  in (leftBlocks ++ rightBlocks, leftEdges ++ rightEdges, nextId2)
decomposeCondition curBId expr trueTarget falseTarget nextAvailId =
  let thisBlock = BasicBlock curBId [] (TermBranch expr trueTarget falseTarget)
      branchEdges =
        [ CFGEdge curBId trueTarget (CondTrue expr)
        , CFGEdge curBId falseTarget (CondFalse expr)
        ]
  in ([thisBlock], branchEdges, nextAvailId)

formatExcExpr :: Maybe Expr -> Text
formatExcExpr Nothing = "*"
formatExcExpr (Just (ExprId name)) = name
formatExcExpr (Just (ExprAttr _ name)) = name
formatExcExpr (Just _) = "*"

stmtHasTryOp :: Stmt -> Bool
stmtHasTryOp s = case findStmtTryOp s of
  Just _  -> True
  Nothing -> False

findStmtTryOp :: Stmt -> Maybe Expr
findStmtTryOp = \case
  StmtAssign _ e         -> findExprTryOp e
  StmtAnnAssign _ _ mE   -> mE >>= findExprTryOp
  StmtAugAssign _ _ e    -> findExprTryOp e
  StmtExpr e             -> findExprTryOp e
  StmtAssert e _         -> findExprTryOp e
  _                      -> Nothing

findExprTryOp :: Expr -> Maybe Expr
findExprTryOp = \case
  ExprTryOp e            -> Just (ExprTryOp e)
  ExprBinary _ a b       -> case findExprTryOp a of Just r -> Just r; Nothing -> findExprTryOp b
  ExprUnary _ a          -> findExprTryOp a
  ExprCall f args kw     -> foldl pick (findExprTryOp f) (map findExprTryOp args ++ map (findExprTryOp . snd) kw)
  ExprAttr e _           -> findExprTryOp e
  ExprAwait e            -> findExprTryOp e
  _                      -> Nothing
  where
    pick (Just x) _ = Just x
    pick Nothing y  = y

isLinearStmt :: Stmt -> Bool
isLinearStmt s
  | stmtHasTryOp s = False
  | otherwise = case s of
      StmtIf {}        -> False
      StmtWhile {}     -> False
      StmtFor {}       -> False
      StmtAsyncFor {}  -> False
      StmtLoop {}      -> False
      StmtDefer {}     -> False
      StmtReturn {}    -> False
      StmtRaise {}     -> False
      StmtMatch {}     -> False
      StmtSwitch {}    -> False
      StmtTry {}       -> False
      StmtWith {}      -> False
      StmtAsyncWith {} -> False
      _                -> True

formatCFG :: ControlFlowGraph -> Text
formatCFG cfg =
  T.unlines $
    [ "CFG: " <> cfgFunction cfg <> " (Blocks: " <> T.pack (show (length (cfgBlocks cfg))) <> ", Edges: " <> T.pack (show (length (cfgEdges cfg))) <> ")"
    , "---------------------------------------------------------"
    ] ++
    map formatBlock (cfgBlocks cfg) ++
    [ "Edges:" ] ++
    map formatEdge (cfgEdges cfg)
  where
    formatBlock b =
      "  [Block " <> T.pack (show (bbId b)) <> "] (" <> T.pack (show (length (bbStatements b))) <> " stmts) -> " <> formatTerm (bbTerminator b)

    formatTerm = \case
      TermReturn _       -> "Return"
      TermBranch _ t f   -> "Branch -> True: " <> T.pack (show t) <> ", False: " <> T.pack (show f)
      TermJump j         -> "Jump -> " <> T.pack (show j)
      TermSwitch _ _ _   -> "Switch"
      TermRaise _        -> "Raise"
      TermExit           -> "Exit"

    formatEdge e =
      "    " <> T.pack (show (edgeFrom e)) <> " ---> " <> T.pack (show (edgeTo e)) <> " [" <> formatCond (edgeCondition e) <> "]"

    formatCond = \case
      CondTrue _        -> "true"
      CondFalse _       -> "false"
      CondCase _        -> "case"
      CondDefault       -> "default"
      CondUnconditional -> "uncond"
      CondException ex  -> "except: " <> ex
