{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BlockArguments #-}

module Infrastructure.TestInfo where

import Control.Exception (evaluate)
import Data.Data (Data)
import Data.Generics (everywhere, everything, mkQ, mkT)
import Data.List (isInfixOf, nub)
import Data.Maybe (mapMaybe)
import qualified Data.Text as T
import Language.Haskell.Exts

import Domain.TestInfo


-------------------------------------------------
-- | Main
-------------------------------------------------

-- 指定したソースファイルにコメントを挿入して上書き
a :: FilePath -> IO ()
a = overwriteSourceFile

-------------------------------------------------
-- | AST Parsing
-------------------------------------------------

-- パース結果からDeclを取得
extractDecls
    :: ParseResult (Module l)
    -> Either String [Decl l]

extractDecls parseResult =
    case parseResult of
        ParseOk (Module _ _ _ _ decls) ->
            Right decls

        ParseOk _ ->
            Left "Not a Haskell module"

        ParseFailed _ _ ->
            Left "Parse failed"


-- RHSから式を取得
getExpFromRhs :: Rhs l -> Either String (Exp l)

getExpFromRhs rhs =
    case rhs of
        UnGuardedRhs _ exp ->
            Right exp

        GuardedRhss _ _ ->
            Left "Guarded RHS is not supported"


-- 指定した名前の宣言から式を取得
extractOneRhs :: [T.Text] -> Decl l -> [Exp l]

extractOneRhs ids decl =
    mapMaybe (rhs decl) ids
  where
    rhs declaration name =
        case declaration of
            PatBind _ (PVar _ (Ident _ varName)) patRhs _
                | T.pack varName == name ->
                    case getExpFromRhs patRhs of
                        Right exp -> Just exp
                        Left _    -> Nothing

            _ -> Nothing


-- 指定した識別子のRHSを取得
extractRhs :: [T.Text] -> [Decl l] -> [Exp l]

extractRhs ids decls =
    concatMap (extractOneRhs ids) decls


-- Spec型の宣言を取得
extractSpecRhs :: [Decl l] -> [Exp l]

extractSpecRhs decls =
    extractRhs (extractSpecTypeIds decls) decls


-- Spec型の変数名を取得
extractSpecTypeIds :: [Decl l] -> [T.Text]

extractSpecTypeIds decls =
    mapMaybe specType decls
  where
    specType decl =
        case decl of
            TypeSig _ [Ident _ name]
                (TyCon _ (UnQual _ (Ident _ "Spec"))) ->
                    Just (T.pack name)

            _ ->
                Nothing


-------------------------------------------------
-- | AST Utilities
-------------------------------------------------


-- InfixAppを関数適用(App)に変換
desugarInfixApp :: forall l. Data l => Exp l -> Exp l

desugarInfixApp =
    everywhere (mkT (rewriteInfixApp :: Exp l -> Exp l))
  where
    rewriteInfixApp :: Exp l -> Exp l

    rewriteInfixApp
        (InfixApp l lhs op rhs) =
            case op of

                -- $ は関数適用として変換
                QVarOp _ (UnQual _ (Symbol _ "$")) ->
                    App l lhs rhs

                -- その他の演算子は通常の関数適用に変換
                QVarOp _ qname ->
                    App l (App l (Var l qname) lhs) rhs

                QConOp _ qname ->
                    App l (App l (Con l qname) lhs) rhs

    rewriteInfixApp exp =
        exp


-- 関数適用を関数名と引数に分解
unApp :: forall l. Data l => Exp l -> (Exp l, [Exp l])

unApp exp =
    go [] (desugarInfixApp exp)
  where
    go args expression =
        case expression of
            App _ func arg ->
                go (arg : args) func

            Paren _ inner ->
                go args inner

            _ ->
                (expression, args)


-- 関数名を取得
getFuncName :: Exp l -> Maybe String

getFuncName exp =
    case exp of
        Var _ (UnQual _ (Ident _ name)) ->
            Just name
        Var _ (Qual _ (ModuleName _ moduleName) (Ident _ name)) ->
            Just $ moduleName ++ "." ++ name
        _ ->
            Nothing


-- ASTを文字列に変換
toText :: Exp l -> T.Text

toText =
    T.pack . prettyPrint


-- 文字列リテラルを取得
getString :: Exp l -> Maybe T.Text

getString exp =
    case exp of
        Lit _ (String _ str _) ->
            Just (T.pack str)

        _ ->
            Nothing


-- ASTの位置情報をSourceLocationに変換
getSourceLocation
    :: Exp SrcSpanInfo
    -> Maybe SourceLocation

getSourceLocation exp =
    case exp of
        Var loc _ ->
            makeLocation loc

        App loc _ _ ->
            makeLocation loc

        Paren loc _ ->
            makeLocation loc

        Do loc _ ->
            makeLocation loc

        _ ->
            Nothing
  where
    makeLocation info =
        let spanInfo = srcInfoSpan info
        in
            Just SourceLocation
                { sourceFile = T.pack (srcSpanFilename spanInfo)
                , sourceLine = srcSpanStartLine spanInfo
                , sourceColumn = srcSpanStartColumn spanInfo
                }


-------------------------------------------------
-- | Assertion Extraction
-------------------------------------------------

-- アサーションを取得
-- アサーションを取得
getAssertion
    :: Data l
    => Exp l
    -> Maybe (Exp l, AssertionType, Exp l)


getAssertion exp =
    let (func, args) = unApp exp
    in case (getFuncName func, args) of
        
        (Just "shouldBe", [lhs, rhs]) ->
            Just (lhs, ShouldBe, rhs)
            
        (Just "shouldNotBe", [lhs, rhs]) ->
            Just (lhs, ShouldNotBe, rhs)
            
        (Just "shouldSatisfy", [lhs, rhs]) ->
            Just (lhs, ShouldSatisfy, rhs)
            
        (Just "shouldThrow", [lhs, rhs]) ->
            Just (lhs, ShouldThrow, rhs)
            
        (Just "shouldReturn", [lhs, rhs]) ->
            Just (lhs, ShouldReturn, rhs)
            
        (Just "shouldContain", [lhs, rhs]) ->
            Just (lhs, ShouldContain, rhs)
            
        _ -> Nothing


-------------------------------------------------
-- | Variable Binding
-------------------------------------------------

-- 変数と式の対応
type VarEnv l = [(String, Exp l)]


-- 変数を式に置き換える
substVars
    :: forall l. Data l
    => VarEnv l
    -> Exp l
    -> Exp l

substVars env =
    everywhere (mkT (replaceVar :: Exp l -> Exp l))
  where
    replaceVar :: Exp l -> Exp l

    replaceVar (Var loc (UnQual _ (Ident _ name))) =
        case lookup name env of
            Just value ->
                value

            Nothing ->
                Var loc (UnQual loc (Ident loc name))

    replaceVar exp =
        exp


-- let文から変数と式を取得
getBindExpressions :: Binds l -> [(String, Exp l)]

getBindExpressions binds =
    case binds of
        BDecls _ decls ->
            concatMap getDeclExpressions decls

        IPBinds _ _ ->
            []


-- 宣言から変数と式を取得
getDeclExpressions :: Decl l -> [(String, Exp l)]

getDeclExpressions decl =
    case decl of
        PatBind _ (PVar _ (Ident _ name)) rhs _ ->
            case rhs of
                UnGuardedRhs _ exp ->
                    [(name, exp)]

                GuardedRhss _ _ ->
                    []

        _ ->
            []


-- pureの引数を取得（補助関数として保持）
getPureValue
    :: Data l
    => Exp l
    -> Maybe (Exp l)

getPureValue exp =
    let (func, args) = unApp exp
    in
        case (getFuncName func, args) of
            (Just "pure", [value]) ->
                Just value

            _ ->
                Nothing


-- Generatorから変数と式を取得
-- pureに限らず、x <- someFunction ... の右辺を記録する
getGeneratorBinding
    :: Data l
    => Stmt l
    -> Maybe (String, Exp l)

getGeneratorBinding stmt =
    case stmt of
        Generator _ (PVar _ (Ident _ name)) rhs ->
            Just (name, rhs)

        _ ->
            Nothing


-------------------------------------------------
-- | Assertion Traversal
-------------------------------------------------

-- 式の中からアサーションをすべて取得
collectAssertions
    :: Data l
    => VarEnv l
    -> Exp l
    -> [(Exp l, AssertionType, Exp l)]

collectAssertions env exp =
    case exp of
        Do _ stmts ->
            collectAssertionsFromStmts env stmts

        MDo _ stmts ->
            collectAssertionsFromStmts env stmts

        Paren _ inner ->
            collectAssertions env inner

        _ ->
            case getAssertion (substVars env exp) of
                Just assertion ->
                    [assertion]

                Nothing ->
                    []


-- Statementを順番に調べる
collectAssertionsFromStmts
    :: Data l
    => VarEnv l
    -> [Stmt l]
    -> [(Exp l, AssertionType, Exp l)]

collectAssertionsFromStmts _ [] =
    []

collectAssertionsFromStmts env (stmt : rest) =
    case stmt of

        -- 通常の式・アサーション
        Qualifier _ exp ->
            collectAssertions env exp
            ++ collectAssertionsFromStmts env rest

        -- x <- function ...
        Generator _ _ _ ->
            let newEnv =
                    case getGeneratorBinding stmt of
                        Just (name, value) ->
                            (name, substVars env value) : env

                        Nothing ->
                            env
            in
                collectAssertionsFromStmts newEnv rest

        -- let x = ...
        LetStmt _ binds ->
            let newBindings =
                    map
                        (\(name, value) ->
                            (name, substVars env value))
                        (getBindExpressions binds)

                newEnv = newBindings ++ env
            in
                collectAssertionsFromStmts newEnv rest

        -- rec
        RecStmt _ innerStmts ->
            collectAssertionsFromStmts env innerStmts
            ++ collectAssertionsFromStmts env rest

        _ ->
            collectAssertionsFromStmts env rest


-------------------------------------------------
-- | Test Information
-------------------------------------------------

-- 関数名と入力値を取得
getTargetInfo
    :: Data l
    => Exp l
    -> (Maybe T.Text, [T.Text])

getTargetInfo exp =
    let (func, args) = unApp exp
        name = T.pack <$> getFuncName func
    in
        (name, map toText args)


-- 式の中に含まれる関数適用を収集（重複は除去）
collectFunctionCalls
    :: forall l. Data l
    => Exp l
    -> [T.Text]

collectFunctionCalls exp =
    nub $
        everything (++) (mkQ [] (getCall :: Exp l -> [T.Text]))
            (desugarInfixApp exp)
  where
    getCall :: Exp l -> [T.Text]

    getCall node =
        case node of
            App _ _ _ ->
                let (func, _) = unApp node
                in
                    maybe [] (\name -> [T.pack name])
                        (getFuncName func)

            _ ->
                []



-- Assertion対象の最外側の関数をTarget、
-- その式の内側に含まれる関数をRelatedとして取得
getTargetAndRelated
    :: Data l
    => Exp l
    -> (Maybe T.Text, [T.Text])

getTargetAndRelated exp =
    let (target, _) = getTargetInfo exp
        calls = collectFunctionCalls exp
        related =
            case target of
                Just name -> filter (/= name) calls
                Nothing  -> calls
    in
        (target, related)


-- AssertionTypeからTestCategoryを決定
getCategory :: AssertionType -> TestCategory

getCategory assertion =
    case assertion of
        ShouldThrow ->
            ErrorCase

        ShouldSatisfy ->
            PredicateCase

        ShouldContain ->
            CollectionCase

        _ ->
            UnknownCase


-- テストケースを生成

-- アサーション単位でテスト情報を生成
makeRawTests
    :: Data l
    => [T.Text]
    -> T.Text
    -> Maybe SourceLocation
    -> Exp l
    -> [TestCase]

makeRawTests groups name location body =
    map makeTest assertions
  where
    -- テスト本体からアサーションをすべて取得
    -- 1つのitに複数のアサーションがある場合も個別に取得する
    assertions =
        collectAssertions [] body

    -- 1つのアサーションから1つのTestCaseを生成
    makeTest (actual, assertion, expected) =
        let (target, inputs) =
                getTargetInfo actual

            (_, related) =
                getTargetAndRelated actual
        in
            TestCase
                { testGroup = groups
                , testName = name
                , targetFunction = target
                , relatedFunctions = related
                , inputValues = inputs
                , actualExpression = toText actual
                , expectedValue = Just (toText expected)
                , assertionType = assertion
                , testCategory = getCategory assertion
                , testPurpose = name
                , sourceLocation = location
                }


-------------------------------------------------
-- | Hspec Extraction
-------------------------------------------------

-- doブロックの中から式を取得
getDoExpressions :: Exp l -> [Exp l]

getDoExpressions exp =
    case exp of
        Do _ stmts ->
            [e | Qualifier _ e <- stmts]

        MDo _ stmts ->
            [e | Qualifier _ e <- stmts]

        Paren _ inner ->
            getDoExpressions inner

        _ ->
            []


-- describe / it / specifyを再帰的に解析
extractTests
    :: [T.Text]
    -> Exp SrcSpanInfo
    -> [TestCase]

extractTests groups exp =
    let (func, args) =
            unApp exp
    in
        case (getFuncName func, args) of

            -- describe "Group" $ do ...
            (Just "describe", nameExp : body : _) ->
                case getString nameExp of
                    Just name ->
                        extractTests (groups ++ [name]) body

                    Nothing ->
                        concatMap
                            (extractTests groups)
                            (getDoExpressions body)
            
            -- context "Group" $ do ...
            (Just "context", nameExp : body : _) ->
                case getString nameExp of
                    Just name ->
                        extractTests (groups ++ [name]) body

                    Nothing ->
                        concatMap
                            (extractTests groups)
                            (getDoExpressions body)

            -- it "Test name" $ do ...
            (Just "it", nameExp : body : _) ->
                case getString nameExp of
                    Just name ->
                        makeRawTests
                            groups
                            name
                            (getSourceLocation exp)
                            body

                    Nothing ->
                        []

            -- specify "Test name" $ do ...
            (Just "specify", nameExp : body : _) ->
                case getString nameExp of
                    Just name ->
                        makeRawTests
                            groups
                            name
                            (getSourceLocation exp)
                            body

                    Nothing ->
                        []

            -- doブロックの中を調べる
            _ ->
                concatMap
                    (extractTests groups)
                    (getDoExpressions exp)


-- Specからすべてのテストを取得
extractAllTests
    :: [Exp SrcSpanInfo]
    -> [TestCase]

extractAllTests =
    concatMap (extractTests [])


-------------------------------------------------
-- | Summary Comment Generation
-------------------------------------------------

-- コメントの最大幅
maxCommentWidth :: Int

maxCommentWidth = 80


-- フィールド名の最大幅
fieldNameWidth :: Int

fieldNameWidth = 10


-- テストグループを文字列に変換
renderGroup :: [T.Text] -> T.Text

renderGroup =
    T.intercalate " / "


-- Maybe Textを文字列に変換
renderMaybe :: Maybe T.Text -> T.Text

renderMaybe value =
    case value of
        Just text ->
            text

        Nothing ->
            "Unknown"


-- リストを文字列に変換
renderInputs :: [T.Text] -> T.Text

renderInputs =
    T.intercalate ", "


-- 長い単語を指定幅以下の文字列に分割
splitLongWord :: Int -> String -> [String]

splitLongWord width str
    | width <= 0 = [str]
    | length str <= width = [str]
    | otherwise =
        let (first, rest) = splitAt width str
        in first : splitLongWord width rest


-- 文字列を指定幅で折り返す
wrapText :: Int -> T.Text -> [T.Text]

wrapText width text
    | T.null text =
        [""]

    | width <= 0 =
        [text]

    | otherwise =
        map T.pack (packWords chunks)
  where
    wordsList =
        words (T.unpack text)

    chunks =
        concatMap (splitLongWord width) wordsList

    packWords [] =
        [""]

    packWords (word:rest) =
        go word rest

    go current [] =
        [current]

    go current (word:rest)
        | length current + 1 + length word <= width =
            go (current ++ " " ++ word) rest

        | otherwise =
            current : go word rest


-- 1つのフィールドを複数行のコメントに変換
renderCommentField
    :: Int
    -> String
    -> T.Text
    -> [String]

renderCommentField indent label value =
    zipWith (++) prefixes wrapped
  where
    indentText =
        replicate (max 0 indent) ' '

    fieldPrefix =
        indentText
        ++ "-- | "
        ++ label
        ++ replicate (max 0 (fieldNameWidth - length label)) ' '
        ++ " : "

    continuationPrefix =
        indentText
        ++ "-- | "
        ++ replicate fieldNameWidth ' '
        ++ "   "

    availableWidth =
        max 1 (maxCommentWidth - length fieldPrefix)

    wrapped =
        map T.unpack (wrapText availableWidth value)

    prefixes =
        fieldPrefix : repeat continuationPrefix


-- TestCaseをコメント行に変換
renderTestComment :: Int -> TestCase -> [String]

renderTestComment column test =
    indentLine separator
    : indentLine "-- | TOP Test Summary"
    : concatMap renderField fields
    ++ [indentLine separator]
  where
    indent =
        max 0 (column - 1)

    indentLine line =
        replicate indent ' ' ++ line

    separator =
        "-------------------------------------------------"

    fields =
        [ ("Group", renderGroup (testGroup test))
        , ("Label", testName test)
        , ("Function", renderMaybe (targetFunction test))
        , ("Related", renderInputs (relatedFunctions test))
        , ("Input", renderInputs (inputValues test))
        , ("Expected", renderMaybe (expectedValue test))
        , ("Assertion", T.pack (show (assertionType test)))
        , ("Expression", actualExpression test)
        ]

    renderField (label, value) =
        renderCommentField indent label value
        

-- TestCaseをHaskellコメント文字列に変換
renderTestSummary :: TestCase -> String

renderTestSummary =
    unlines . renderTestComment 1


-------------------------------------------------
-- | Remove Old Summary Comments
-------------------------------------------------

-- 既存のTOP Test Summaryコメントを削除
removeOldComments :: [String] -> [String]

removeOldComments = go
  where
    go [] = []

    go (line:marker:rest)
        | "TOP Test Summary" `isInfixOf` marker
        , "-------------------------------------------------" `isInfixOf` line =
            go (dropUntilEnd rest)

    go (line:rest) =
        line : go rest

    dropUntilEnd [] = []

    dropUntilEnd (line:rest)
        | "-------------------------------------------------" `isInfixOf` line =
            rest

        | otherwise =
            dropUntilEnd rest


-------------------------------------------------
-- | Insert Summary Comments
-------------------------------------------------

-- テスト開始行の直前にコメントを挿入
insertComments :: [TestCase] -> [String] -> [String]

insertComments tests sourceLines =
    concatMap insertAtLine (zip [1..] sourceLines)
  where
    comments =
        [ (sourceLine loc,
            renderTestComment (sourceColumn loc) test)
        | test <- tests
        , Just loc <- [sourceLocation test]
        ]

    insertAtLine (lineNo, line) =
        let matchingComments =
                concat
                    [ commentLines
                    | (targetLine, commentLines) <- comments
                    , targetLine == lineNo
                    ]
        in
            matchingComments ++ [line]


-------------------------------------------------
-- | Overwrite Source File
-------------------------------------------------

-- 元のソースファイルにコメントを挿入して上書き
overwriteSourceFile :: FilePath -> IO ()

overwriteSourceFile filePath = do

    putStrLn "1. Reading source file..."

    source <- readFile filePath

    -- 遅延読み込みを完了させる
    _ <- evaluate (length source)

    -- 古い要約コメントを削除
    let originalLines =
            removeOldComments (lines source)

    let cleanSource =
            unlines originalLines

    putStrLn "2. Parsing source file..."

    let parseMode =
            defaultParseMode
                { parseFilename = filePath }

    case parseFileContentsWithMode parseMode cleanSource of

        ParseOk (Module _ _ _ _ decls) -> do

            putStrLn "3. Extracting test cases..."

            let specExpressions =
                    extractSpecRhs decls

            let tests =
                    extractAllTests specExpressions

            putStrLn "4. Inserting summary comments..."

            let updatedLines =
                    insertComments tests originalLines

            let updatedSource =
                    unlines updatedLines

            -- 書き込み前に生成結果を評価
            _ <- evaluate (length updatedSource)

            -- 元ファイルを上書き
            writeFile filePath updatedSource

            putStrLn "TOP Test Summary updated successfully."

            putStrLn $
                "Updated test cases: " ++ show (length tests)

            putStrLn $
                "Output: " ++ filePath

        ParseOk _ ->
            putStrLn "Error: Not a Haskell module."

        ParseFailed loc message ->
            putStrLn $
                "Parse error: " ++ show loc ++ " " ++ message
