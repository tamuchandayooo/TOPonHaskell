
{-# LANGUAGE OverloadedStrings #-}

module Infrastructure.TestSummary where

import Language.Haskell.Exts

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Maybe as MM
import qualified Data.Map.Strict as Map

import Data.List (foldl')

import System.Exit (exitFailure)
import System.FilePath

import Text.Show.Pretty (ppShow)

import Domain.TestSummary
import Infrastructure.FileManager (fileOutput)
import Infrastructure.Logger


-- ========================================
-- メイン処理
-- ========================================

testSummary :: FilePath -> IO ()
testSummary path = do

    -- 元のソースコードを読み込む
    source <- TIO.readFile path
    -- 前回生成した要約コメントを除去
    let cleanSource = removeGeneratedSummaryComments source
    -- ソースコードをASTに変換
    let parseRes = parseFileContents (T.unpack cleanSource)

    decls <-
        case extractDecl parseRes of
            Right decl -> pure decl
            Left err -> do
                putErrorLog err
                exitFailure

    -- Specの右辺を取得
    let specExp = extractSpecRhs decls
    -- ソース位置付きのTestSummaryを取得
    let summaries = extractTestSummaryWithLocation specExp
    -- 元のファイルにコメントを挿入
    let annotatedSource =
            annotateSource cleanSource summaries
    -- 元のファイルを上書き
    TIO.writeFile path annotatedSource


testSummaryOutput :: FilePath -> IO ()
testSummaryOutput path = do

    -- 元のソースコードを読み込む
    source <- TIO.readFile path
    -- 前回生成した要約コメントを除去
    let cleanSource = removeGeneratedSummaryComments source
    -- ソースコードをASTに変換
    let parseRes = parseFileContents (T.unpack cleanSource)

    decls <-
        case extractDecl parseRes of
            Right decl -> pure decl
            Left err -> do
                putErrorLog err
                exitFailure

    -- Specの右辺を取得
    let specExp = extractSpecRhs decls
    -- ソース位置付きのTestSummaryを取得
    let summaries = extractTestSummaryWithLocation specExp
    -- 要約結果を出力
    fileOutput ((dropExtension path) ++ (T.unpack "Summary") ++ ".txt") $ (T.pack $ ppShow summaries)

-- ========================================
-- 生成コメントの識別子
-- ========================================

summaryBegin :: T.Text
summaryBegin = "-------------------------------------------------"

summaryEnd :: T.Text
summaryEnd = "-------------------------------------------------"


-- ========================================
-- 既存の生成コメントを除去
-- ========================================

removeGeneratedSummaryComments :: T.Text -> T.Text
removeGeneratedSummaryComments source =
    T.unlines $ removeBlocks (T.lines source)
  where
    removeBlocks [] = []

    removeBlocks (line : rest)
        | T.strip line == summaryBegin =
            removeBlocks (dropUntilEnd rest)

        | otherwise =
            line : removeBlocks rest

    dropUntilEnd [] = []

    dropUntilEnd (line : rest)
        | T.strip line == summaryEnd =
            rest

        | otherwise =
            dropUntilEnd rest


-- ========================================
-- ASTの宣言を取得
-- ========================================

extractDecl
    :: ParseResult (Module SrcSpanInfo)
    -> Either String [Decl SrcSpanInfo]

extractDecl parseResult =
    case parseResult of

        ParseOk (Module _ _ _ _ decls) ->
            Right decls

        ParseOk _ ->
            Left "not a Module"

        ParseFailed _ message ->
            Left message


-- ========================================
-- Spec型の宣言を取得
-- ========================================

extractSpecTypeIds :: [Decl l] -> [T.Text]
extractSpecTypeIds decls =
    MM.mapMaybe specType decls
  where
    specType decl =
        case decl of

            TypeSig _ [Ident _ name]
                (TyCon _ (UnQual _ (Ident _ "Spec"))) ->
                    Just $ T.pack name

            _ ->
                Nothing


-- ========================================
-- Specの右辺を取得
-- ========================================

extractOneRhs :: [T.Text] -> Decl l -> [Exp l]
extractOneRhs ids decl =
    MM.mapMaybe (rhs decl) ids
  where
    rhs decl name =
        case decl of

            PatBind _ (PVar _ (Ident _ varName)) patRhs _
                | T.pack varName == name ->

                    case getExpFromRhs patRhs of
                        Right exp -> Just exp
                        Left _    -> Nothing

            _ ->
                Nothing


getExpFromRhs :: Rhs l -> Either String (Exp l)
getExpFromRhs rhs =
    case rhs of

        UnGuardedRhs _ exp ->
            Right exp

        GuardedRhss _ _ ->
            Left "Guarded Rhs: unsupported format"


extractRhs :: [T.Text] -> [Decl l] -> [Exp l]
extractRhs ids decls =
    concatMap (extractOneRhs ids) decls


extractSpecRhs :: [Decl l] -> [Exp l]
extractSpecRhs decls =
    extractRhs (extractSpecTypeIds decls) decls


-- ========================================
-- ソース位置付きTestSummary
-- ========================================

data LocatedTestSummary = LocatedTestSummary
    { summaryLine :: Int
    , summaryData :: TestSummary
    } deriving (Show)


extractTestSummary :: [Exp SrcSpanInfo] -> [TestSummary]
extractTestSummary exps =
    map summaryData $
        extractTestSummaryWithLocation exps


extractTestSummaryWithLocation
    :: [Exp SrcSpanInfo]
    -> [LocatedTestSummary]

extractTestSummaryWithLocation =
    concatMap (extractHspecLocated [])


-- ========================================
-- Hspec構造の解析
-- ========================================

extractHspecLocated
    :: [T.Text]
    -> Exp SrcSpanInfo
    -> [LocatedTestSummary]

extractHspecLocated groups exp =
    case exp of

        -- 括弧
        Paren _ inner ->
            extractHspecLocated groups inner

        -- describe / context / it / specify
        InfixApp loc lhs qop rhs
            | isDollar qop ->

                case getFunctionCall lhs of

                    Just (name, args)

                        | name == "describe" ->
                            extractHspecLocated
                                (groups ++ [getLabel args])
                                rhs

                        | name == "context" ->
                            extractHspecLocated
                                (groups ++ [getLabel args])
                                rhs

                        | name == "it" ->
                            [LocatedTestSummary
                                (getStartLine loc)
                                (buildTestSummary
                                    groups
                                    (getLabel args)
                                    rhs)]

                        | name == "specify" ->
                            [LocatedTestSummary
                                (getStartLine loc)
                                (buildTestSummary
                                    groups
                                    (getLabel args)
                                    rhs)]

                    _ ->
                        extractHspecLocated groups lhs
                        ++ extractHspecLocated groups rhs

        -- doブロック
        Do _ stmts ->
            concatMap
                (extractHspecStmtLocated groups)
                stmts

        -- 関数適用
        App _ lhs rhs ->
            extractHspecLocated groups lhs
            ++ extractHspecLocated groups rhs

        _ ->
            []


-- ========================================
-- HspecのStmtを解析
-- ========================================

extractHspecStmtLocated
    :: [T.Text]
    -> Stmt SrcSpanInfo
    -> [LocatedTestSummary]

extractHspecStmtLocated groups stmt =
    case stmt of

        Qualifier _ exp ->
            extractHspecLocated groups exp

        Generator _ _ exp ->
            extractHspecLocated groups exp

        -- letの内部は通常テスト定義ではないため探索しない
        LetStmt _ _ ->
            []

        _ ->
            []


-- ========================================
-- ASTの開始行を取得
-- ========================================

getStartLine :: SrcSpanInfo -> Int
getStartLine =
    srcSpanStartLine . srcInfoSpan


-- ========================================
-- $ 演算子の判定
-- ========================================

isDollar :: QOp l -> Bool
isDollar qop =
    case qop of

        QVarOp _ (UnQual _ (Symbol _ "$")) ->
            True

        _ ->
            False


-- ========================================
-- 関数適用の分解
-- ========================================

getFunctionCall :: Exp l -> Maybe (String, [Exp l])
getFunctionCall exp =
    case exp of

        App _ lhs rhs -> do
            (name, args) <- getFunctionCall lhs
            pure (name, args ++ [rhs])

        Var _ qname ->
            Just (prettyPrint qname, [])

        _ ->
            Nothing


-- ========================================
-- Hspecのラベルを取得
-- ========================================

getLabel :: [Exp l] -> T.Text
getLabel args =
    case args of

        firstArg : _ ->
            case firstArg of

                Lit _ (String _ str _) ->
                    T.pack str

                _ ->
                    T.pack $ prettyPrint firstArg

        [] ->
            ""


-- ========================================
-- TestSummaryの生成
-- ========================================

buildTestSummary
    :: [T.Text]
    -> T.Text
    -> Exp l
    -> TestSummary

buildTestSummary groups label body =

    let
        (asserts, env) =
            collectBody [] body

        firstActual =
            case asserts of
                assertion : _ ->
                    getAssertionActual assertion

                [] ->
                    Nothing

        (target, args) =
            case firstActual of

                Just actual ->
                    getTargetInfo actual env

                Nothing ->
                    (Nothing, [])
    in

        TestSummary
            { testGroup = groups
            , testLabel = label
            , targetFunc = target
            , inputs = args
            , assertions = asserts
            }


-- ========================================
-- Assertionの左辺を取得
-- ========================================

getAssertionActual :: Assertion -> Maybe Expression
getAssertionActual assertion =
    case assertion of

        ShouldBe actual _ ->
            Just actual

        ShouldNotBe actual _ ->
            Just actual

        ShouldSatisfy actual _ ->
            Just actual

        ShouldThrow actual ->
            Just actual

        ShouldContain actual _ ->
            Just actual
        
        ShouldReturn actual _ ->
            Just actual


-- ========================================
-- targetFuncとinputsの取得
-- ========================================

getTargetInfo
    :: Expression
    -> VariableEnvironment l
    -> (Maybe T.Text, [Expression])

getTargetInfo expression _ =
  case expression of
    FunctionCall name args ->
      (Just name, args)

    Variable name ->
      (Just name, [])

    _ ->
      (Nothing, [])


-- ========================================
-- 変数環境
-- ========================================

type VariableEnvironment l = [(T.Text, Exp l)]


-- ========================================
-- Do文の解析
-- ========================================

collectBody
    :: VariableEnvironment l
    -> Exp l
    -> ([Assertion], VariableEnvironment l)

collectBody env exp =
    case exp of

        Do _ stmts ->
            foldl' collectStmt ([], env) stmts

        _ ->
            (collectAssertions env exp, env)


-- ========================================
-- Do文の各Stmtを解析
-- ========================================

collectStmt
    :: ([Assertion], VariableEnvironment l)
    -> Stmt l
    -> ([Assertion], VariableEnvironment l)

collectStmt (currentAssertions, env) stmt =
    case stmt of

        -- 通常の式
        Qualifier _ exp ->

            let
                newAssertions =
                    collectAssertions env exp
            in
                (currentAssertions ++ newAssertions, env)

        -- x <- action
        Generator _ pat exp ->

            let
                newEnv =
                    bindPattern env pat exp
            in
                (currentAssertions, newEnv)

        -- let x = value
        LetStmt _ binds ->

            case binds of

                BDecls _ decls ->

                    let
                        newEnv =
                            foldl' bindDeclaration env decls
                    in
                        (currentAssertions, newEnv)

                _ ->
                    (currentAssertions, env)

        _ ->
            (currentAssertions, env)


-- ========================================
-- Generator (<-) の変数を登録
-- ========================================

bindPattern
    :: VariableEnvironment l
    -> Pat l
    -> Exp l
    -> VariableEnvironment l

bindPattern env pat exp =
    case pat of

        PVar _ (Ident _ name) ->
            updateEnvironment env (T.pack name) exp

        _ ->
            env


-- ========================================
-- LetStmtの宣言を登録
-- ========================================

bindDeclaration
    :: VariableEnvironment l
    -> Decl l
    -> VariableEnvironment l

bindDeclaration env decl =
    case decl of

        PatBind _ (PVar _ (Ident _ name)) rhs _ ->

            case getExpFromRhs rhs of

                Right exp ->
                    updateEnvironment env (T.pack name) exp

                Left _ ->
                    env

        _ ->
            env


-- ========================================
-- 変数環境の更新
-- ========================================

updateEnvironment
    :: VariableEnvironment l
    -> T.Text
    -> Exp l
    -> VariableEnvironment l

updateEnvironment env name exp =
    (name, exp) :
        filter ((/= name) . fst) env


-- ========================================
-- Assertionの抽出
-- ========================================

collectAssertions
    :: VariableEnvironment l
    -> Exp l
    -> [Assertion]

collectAssertions env exp =
    case exp of

        -- Assertion演算子
        InfixApp _ lhs qop rhs ->

            case getOperatorName qop of

                Just "shouldBe" ->
                    [ShouldBe
                        (convertExpression env lhs)
                        (convertExpression env rhs)]

                Just "shouldNotBe" ->
                    [ShouldNotBe
                        (convertExpression env lhs)
                        (convertExpression env rhs)]

                Just "shouldSatisfy" ->
                    [ShouldSatisfy
                        (convertExpression env lhs)
                        (convertExpression env rhs)]

                Just "shouldThrow" ->
                    [ShouldThrow
                        (convertExpression env lhs)]

                Just "shouldContain" ->
                    [ShouldContain
                        (convertExpression env lhs)
                        (convertExpression env rhs)]

                Just "shouldReturn" ->
                    [ShouldReturn
                        (convertExpression env lhs)
                        (convertExpression env rhs)]
                _ ->
                    collectAssertions env lhs
                    ++ collectAssertions env rhs

        -- 括弧
        Paren _ inner ->
            collectAssertions env inner

        -- 関数適用
        App _ lhs rhs ->
            collectAssertions env lhs
            ++ collectAssertions env rhs

        -- 入れ子のdo
        Do _ stmts ->
            fst $ foldl' collectStmt ([], env) stmts

        _ ->
            []


-- ========================================
-- 演算子名の取得
-- ========================================

getOperatorName :: QOp l -> Maybe String
getOperatorName qop =
    case qop of

        QVarOp _ qname ->
            Just $ prettyPrint qname

        QConOp _ qname ->
            Just $ prettyPrint qname


-- ========================================
-- ASTからExpressionへの変換
-- ========================================

convertExpression
    :: VariableEnvironment l
    -> Exp l
    -> Expression

convertExpression env exp =
    convertExpressionWithEnv env [] exp


convertExpressionWithEnv
    :: VariableEnvironment l
    -> [T.Text]
    -> Exp l
    -> Expression

convertExpressionWithEnv env visited exp =
    case exp of

        -- リテラル
        Lit _ _ ->
            Literal $ T.pack $ prettyPrint exp

        -- 変数
        Var _ (UnQual _ (Ident _ name)) ->

            let
                textName = T.pack name
            in

                case lookup textName env of

                    Just value
                        | textName `notElem` visited ->

                            convertExpressionWithEnv
                                env
                                (textName : visited)
                                value

                    _ ->
                        Variable textName
        
        -- 被修飾名
        Var _ qName ->
            let name = T.pack (prettyPrint qName)
            in case lookup name env of
                Just value | name `notElem` visited ->
                    convertExpressionWithEnv env (name : visited) value
                _ ->
                    Variable name

        -- 関数適用
        App _ _ _ ->

            let
                (func, args) = flattenApp exp

                funcName =
                    T.pack $ prettyPrint func
            in

                FunctionCall
                    funcName
                    (map
                        (convertExpressionWithEnv env visited)
                        args)

        -- 括弧
        Paren _ inner ->
            convertExpressionWithEnv env visited inner

        -- その他の式
        _ ->
            RawExpression $ T.pack $ prettyPrint exp


-- ========================================
-- 関数適用を分解
-- ========================================

flattenApp :: Exp l -> (Exp l, [Exp l])
flattenApp exp =
    case exp of

        App _ lhs rhs ->

            let
                (func, args) =
                    flattenApp lhs
            in
                (func, args ++ [rhs])

        _ ->
            (exp, [])


-- ========================================
-- TestSummaryをコメントに変換
-- ========================================

renderTestSummary :: TestSummary -> [T.Text]
renderTestSummary summary =

    [ summaryBegin
    , "-- | TOP Test Summary"
    , "-- | Group      : " <>
        T.intercalate " / " (testGroup summary)
    , "-- | Label      : " <> testLabel summary
    , "-- | Target     : " <>
        maybe "Unknown" id (targetFunc summary)
    , "-- | Inputs     : " <>
        renderExpressions (inputs summary)
    , "-- | Assertions : "
    ]

    ++ map renderAssertionComment (assertions summary)

    ++ [summaryEnd]


-- ========================================
-- ExpressionをTextに変換
-- ========================================

renderExpression :: Expression -> T.Text
renderExpression expression =
    case expression of

        Literal value ->
            value

        Variable name ->
            name

        FunctionCall name args ->
            if null args
            then name
            else name <> " " <>
                T.intercalate " "
                    (map renderExpression args)

        RawExpression value ->
            value


renderExpressions :: [Expression] -> T.Text
renderExpressions =
    T.intercalate ", " . map renderExpression


-- ========================================
-- AssertionをTextに変換
-- ========================================

renderAssertionComment :: Assertion -> T.Text
renderAssertionComment assertion =
  let lines' = T.lines (renderAssertion assertion)
  in T.intercalate "\n"
       (map ("-- |   " <>) lines')

renderAssertion :: Assertion -> T.Text
renderAssertion assertion =
    case assertion of

        ShouldBe actual expected ->
            renderExpression actual
            <> " `shouldBe` "
            <> renderExpression expected

        ShouldNotBe actual expected ->
            renderExpression actual
            <> " `shouldNotBe` "
            <> renderExpression expected

        ShouldSatisfy actual predicate ->
            renderExpression actual
            <> " `shouldSatisfy` "
            <> renderExpression predicate

        ShouldThrow actual ->
            renderExpression actual
            <> " `shouldThrow` "

        ShouldContain actual expected ->
            renderExpression actual
            <> " `shouldContain` "
            <> renderExpression expected
            
        ShouldReturn actual expected ->
            renderExpression actual
            <> " `shouldReturn` "
            <> renderExpression expected


-- ========================================
-- 元のソースコードにコメントを挿入
-- ========================================

annotateSource
    :: T.Text
    -> [LocatedTestSummary]
    -> T.Text

annotateSource source summaries =

    let
        sourceLines =
            T.lines source

        annotations =
            foldl' insertAnnotation Map.empty summaries

        insertAnnotation annotationMap located =

            let
                lineNumber = summaryLine located

                commentLines =
                    renderTestSummary (summaryData located)
            in

                Map.insertWith
                    (flip (++))
                    lineNumber
                    commentLines
                    annotationMap

        annotatedLines =

            concat
                [ Map.findWithDefault [] lineNumber annotations
                    ++ [sourceLine]

                | (lineNumber, sourceLine) <-
                    zip [1..] sourceLines
                ]
    in

        T.unlines annotatedLines
