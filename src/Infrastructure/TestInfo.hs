{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Infrastructure.TestInfo where

import Data.Maybe (mapMaybe, listToMaybe, maybeToList)
import Data.Generics
import qualified Data.Text as T
import Language.Haskell.Exts
import System.Exit (exitFailure)
import Text.Show.Pretty (ppShow)

import Domain.TestInfo

------------------------------------------------------------------------------------------------------

data RawTest = RawTest
  { rawTestName         :: T.Text
  , rawTestGroup        :: [T.Text]
  , rawTargetFunction   :: Maybe T.Text
  , rawInputValues      :: [T.Text]
  , rawExpectedValue    :: Maybe T.Text
  , rawActualExpression :: T.Text
  , rawAssertionType    :: AssertionType
  } deriving (Show, Eq)

------------------------------------------------------------------------------------------------------

a path = do
    parseRes <- parseFile path

    decls <- case extractDecls parseRes of
        Right ds -> pure ds
        Left _   -> exitFailure

    let specExp = extractSpecRhs decls
    let tests   = extractAllTests specExp

    mapM_ (appendFile "Res.txt" . (++ "\n") . ppShow) tests

------------------------------------------------------------------------------------------------------

-- パース結果からdeclsを取り出す
extractDecls :: ParseResult (Module l) -> (Either String [Decl l])
extractDecls parseResult = 
    case parseResult of
        ParseOk (Module _ _ _ _ decls) -> Right decls
        ParseOk _                      -> Left  "not a Module"
        ParseFailed _ _                -> Left  "parse failed"

------------------------------------------------------------------------------------------------------

extractOneRhs :: [T.Text] -> Decl l -> [Exp l]
extractOneRhs ids decl = mapMaybe (rhs decl) ids
  where
    rhs decl name =
        case decl of
            PatBind _ (PVar _ (Ident _ varName)) patRhs _
                | T.pack varName == name ->
                    case getExpFromRhs patRhs of
                        Right exp -> Just exp
                        Left  _   -> Nothing
            _                     -> Nothing

getExpFromRhs :: Rhs l -> Either String (Exp l)
getExpFromRhs rhs =
    case rhs of
        UnGuardedRhs _ exp -> Right exp
        GuardedRhss  _ _   -> Left  "Guarded Rhs: unsupported format"

-- idsな識別子のdeclsをリストにして取り出す
extractRhs :: [T.Text] -> [Decl l] -> [Exp l]
extractRhs ids decls = concatMap (extractOneRhs ids) decls

-- Spec型なdeclsをリストにして取り出す
extractSpecRhs :: [Decl l] -> [Exp l]
extractSpecRhs decls = extractRhs (extractSpecTypeIds decls) decls

extractSpecTypeIds :: [Decl l] -> [T.Text]
extractSpecTypeIds decls = mapMaybe specType decls
    where
        specType decl = case decl of
            TypeSig _ ([Ident _ name]) (TyCon _ (UnQual _ (Ident _ "Spec"))) -> Just $ T.pack name
            _                                                                -> Nothing

------------------------------------------------------------------------------------------------------



-- Appの引数部分を分解
unApp :: forall l. Data l => Exp l -> (Exp l, [Exp l])
unApp exp = go [] (desugarDollar exp)
  where
    go args exp =
        case exp of
            App   _ f x   -> go (x : args) f
            Paren _ inner -> go args inner
            _             -> (exp, args)

-- 関数名を取得
getFuncName exp = case exp of
    (Var _ (UnQual _ (Ident _ name))) -> Just name
    _                                 -> Nothing

-- $を脱糖
desugarDollar :: forall l. Data l => Exp l -> Exp l
desugarDollar = everywhere (mkT rewriteDollar)
  where
    rewriteDollar :: Exp l -> Exp l
    rewriteDollar (InfixApp l lhs (QVarOp _ (UnQual _ (Symbol _ "$"))) rhs) = App l lhs rhs
    rewriteDollar exp                                                       = exp

-- アサーションを得る
getAssertion :: Exp l -> Maybe (Exp l, AssertionType, Exp l)
getAssertion (InfixApp _ lh (QVarOp _ (UnQual _ (Ident _ ident))) rh) = 
    case ident of
        "shouldBe"      -> Just (lh, ShouldBe            , rh)
        "shouldSatisfy" -> Just (lh, ShouldSatisfy       , rh)
        "shouldThrow"   -> Just (lh, ShouldThrow         , rh)
        "shouldReturn"  -> Just (lh, ShouldReturn        , rh)
        "shouldContain" -> Just (lh, ShouldContain       , rh)
        _               -> Nothing
getAssertion _ = Nothing

-- ASTの式を文字列に変換
toText :: Exp l -> T.Text
toText = T.pack . prettyPrint

-- 文字列リテラルを取得
getString :: Exp l -> Maybe T.Text
getString exp =
    case exp of
        Lit _ (String _ str _) -> Just (T.pack str)
        _                      -> Nothing

-- doブロックから式を取り出す
getDoExpressions :: Exp l -> [Exp l]
getDoExpressions exp =
    case exp of
        Do _ stmts ->
            concatMap getStmtExpressions stmts

        MDo _ stmts ->
            concatMap getStmtExpressions stmts

        Paren _ inner ->
            getDoExpressions inner

        _ -> []


-- Statementから式を取り出す
getStmtExpressions :: Stmt l -> [Exp l]
getStmtExpressions stmt =
    case stmt of

        Qualifier _ exp ->
            [exp]

        Generator _ _ exp ->
            [exp]

        LetStmt _ binds ->
            getBindExpressions binds

        RecStmt _ stmts ->
            concatMap getStmtExpressions stmts

        _ -> []

-- let文の宣言から式を取り出す
getBindExpressions :: Binds l -> [Exp l]
getBindExpressions binds =
    case binds of
        BDecls _ decls ->
            concatMap getDeclExpressions decls

        IPBinds _ _ ->
            []

-- 宣言から式を取り出す
getDeclExpressions :: Decl l -> [Exp l]
getDeclExpressions decl =
    case decl of

        -- x = expression
        PatBind _ _ rhs binds ->
            case rhs of
                UnGuardedRhs _ exp ->
                    [exp] ++ concatMap getBindExpressions binds

                GuardedRhss _ guardedRhss ->
                    concatMap getGuardedExpressions guardedRhss
                    ++ concatMap getBindExpressions binds

        _ -> []

-- ガード付き定義から式を取り出す
getGuardedExpressions :: GuardedRhs l -> [Exp l]
getGuardedExpressions (GuardedRhs _ stmts exp) =
    concatMap getStmtExpressions stmts ++ [exp]

-- doブロックの中からアサーションを探す
findAssertion :: Exp l -> Maybe (Exp l, AssertionType, Exp l)
findAssertion exp =
    case getAssertion exp of
        Just result -> Just result

        Nothing ->
            listToMaybe
              (reverse
                (mapMaybe findAssertion (getDoExpressions exp)))

-- テスト対象の関数名と引数を取得
getTargetInfo :: forall l. Data l => Exp l -> (Maybe T.Text, [T.Text])
getTargetInfo exp =
    let (func, args) = unApp exp
        name = getFuncName func
    in
        (T.pack <$> name, map toText args)

-- itの中身からRawTestを作る
makeRawTest
    :: forall l. Data l 
    => [T.Text]
    -> T.Text
    -> Exp l
    -> Maybe RawTest

makeRawTest groups name body = do
    (actual, assertion, expected) <- findAssertion body

    let (target, inputs) = getTargetInfo actual

    return RawTest
        { rawTestName         = name
        , rawTestGroup        = groups
        , rawTargetFunction   = target
        , rawInputValues      = inputs
        , rawExpectedValue    = Just (toText expected)
        , rawActualExpression = toText actual
        , rawAssertionType    = assertion
        }

-- describe / it をたどってテストを抽出
extractTests :: forall l. Data l => [T.Text] -> Exp l -> [RawTest]
extractTests groups exp =
    let (func, args) = unApp (desugarDollar exp)
    in
        case (getFuncName func, args) of

            -- describe "group" $ do ...
            (Just "describe", nameExp : body : _) ->
                case getString nameExp of
                    Just name ->
                        extractTests (groups ++ [name]) body

                    Nothing ->
                        concatMap (extractTests groups)
                                  (getDoExpressions body)

            -- it "test name" $ ...
            (Just "it", nameExp : body : _) ->
                case getString nameExp of
                    Just name ->
                        maybeToList (makeRawTest groups name body)

                    Nothing ->
                        []

            -- doブロックの中を調べる
            _ ->
                concatMap (extractTests groups)
                          (getDoExpressions exp)

-- Specの式から全テストを抽出
extractAllTests :: forall l. Data l => [Exp l] -> [RawTest]
extractAllTests = concatMap (extractTests [])