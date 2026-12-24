{-# LANGUAGE OverloadedStrings #-}
module EvalRunner where

import Domain.TestInfo
import Infrastructure.TestInfo
import Language.Haskell.Exts

import qualified Data.Text as T
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Control.Monad (forM)

-- 評価対象の29ファイル
evaluationFiles :: [(String, FilePath)]
evaluationFiles =
    [ ("F01", "eval/01_numeric_calculator/NumericCalculator/test/AcceptanceSpec.hs")
    , ("F02", "eval/01_numeric_calculator/NumericCalculator/test/NumericCalculatorSpec.hs")
    , ("F03", "eval/02_string_processing/StringProcessingUtil/test/AcceptanceSpec.hs")
    , ("F04", "eval/02_string_processing/StringProcessingUtil/test/StringProcessingUtilSpec.hs")
    , ("F05", "eval/03_list_operations/HaskellListProcessing/test/AcceptanceSpec.hs")
    , ("F06", "eval/03_list_operations/HaskellListProcessing/test/ListProcessingSpec.hs")
    , ("F07", "eval/04_date_time/DateTimeUtility/test/AcceptanceSpec.hs")
    , ("F08", "eval/04_date_time/DateTimeUtility/test/CoreSpec.hs")
    , ("F09", "eval/04_date_time/DateTimeUtility/test/UtilsSpec.hs")
    , ("F10", "eval/05_csv_tool/CSVProcessor/test/AcceptanceSpec.hs")
    , ("F11", "eval/05_csv_tool/CSVProcessor/test/CSVProcessorSpec.hs")
    , ("F12", "eval/05_csv_tool/CSVProcessor/test/CSVReaderSpec.hs")
    , ("F13", "eval/05_csv_tool/CSVProcessor/test/CSVUtilsSpec.hs")
    , ("F14", "eval/05_csv_tool/CSVProcessor/test/CSVWriterSpec.hs")
    , ("F15", "eval/06_json_tool/JsonProcessingUtility/test/AcceptanceSpec.hs")
    , ("F16", "eval/06_json_tool/JsonProcessingUtility/test/JsonProcessingUtilitySpec.hs")
    , ("F17", "eval/07_parser_library/ExpressionEvaluator/test/AcceptanceSpec.hs")
    , ("F18", "eval/07_parser_library/ExpressionEvaluator/test/ExpressionEvaluatorSpec.hs")
    , ("F19", "eval/07_parser_library/ExpressionEvaluator/test/ExpressionParserSpec.hs")
    , ("F20", "eval/08_personal_finance/PersonalFinanceTracker/test/AcceptanceSpec.hs")
    , ("F21", "eval/08_personal_finance/PersonalFinanceTracker/test/PersonalFinanceTrackerSpec.hs")
    , ("F22", "eval/09_library_management/PersonalLibraryManager/test/AcceptanceSpec.hs")
    , ("F23", "eval/09_library_management/PersonalLibraryManager/test/LibraryManagerSpec.hs")
    , ("F24", "eval/10_task_manager/TaskManager/test/AcceptanceSpec.hs")
    , ("F25", "eval/10_task_manager/TaskManager/test/TaskManagerSpec.hs")
    , ("F26", "eval/11_maze_solver/MazeSolverLib/test/AcceptanceSpec.hs")
    , ("F27", "eval/11_maze_solver/MazeSolverLib/test/MazeSolverLibSpec.hs")
    , ("F28", "eval/12_rest_api/NoteManagerService/test/AcceptanceSpec.hs")
    , ("F29", "eval/12_rest_api/NoteManagerService/test/NoteManagerServiceSpec.hs")
    ]

-- パーサー設定
evaluationMode :: ParseMode
evaluationMode = defaultParseMode
    { extensions =
        glasgowExts ++ [EnableExtension BlockArguments]
    }

-- CSV用エスケープ
csvEscape :: String -> String
csvEscape s =
    "\"" ++ concatMap escape s ++ "\""
  where
    escape '"' = "\"\""
    escape c   = [c]

-- Maybe Textを文字列に変換
maybeText :: Maybe T.Text -> String
maybeText = maybe "" T.unpack

-- SourceLocationから行番号を取得
getLineNumber :: TestCase -> String
getLineNumber tc =
    maybe "" (show . sourceLine) (sourceLocation tc)

getColumnNumber :: TestCase -> String
getColumnNumber tc =
    maybe "" (show . sourceColumn) (sourceLocation tc)

-- TestCaseをCSVの1行に変換
testToCsv :: String -> TestCase -> String
testToCsv fileID tc =
    intercalate "," (map csvEscape fields)
  where
    fields =
        [ fileID
        , getLineNumber tc
        , getColumnNumber tc
        , T.unpack (T.intercalate " / " (testGroup tc))
        , T.unpack (testName tc)
        , maybeText (targetFunction tc)
        , T.unpack (T.intercalate " | " (inputValues tc))
        , T.unpack (actualExpression tc)
        , maybeText (expectedValue tc)
        , show (assertionType tc)
        , show (testCategory tc)
        , T.unpack (testPurpose tc)
        ]

-- 1ファイルを解析してTestCaseを取得
extractFromFile
    :: FilePath
    -> IO (Either String [TestCase])
extractFromFile path = do
    parsed <- parseFileWithMode evaluationMode path

    case parsed of
        ParseFailed loc msg ->
            return (Left (show loc ++ ": " ++ msg))

        ParseOk _ ->
            case extractDecls parsed of
                Left err ->
                    return (Left err)

                Right decls ->
                    return (Right
                        (extractAllTests (extractSpecRhs decls)))

-- 29ファイルを一括処理
runEvaluation :: IO ()
runEvaluation = do

    results <- forM evaluationFiles $ \(fileID, path) -> do
        putStrLn ("Processing " ++ fileID ++ ": " ++ path)

        result <- extractFromFile path

        case result of
            Left err -> do
                putStrLn ("  ERROR: " ++ err)
                return (fileID, path, Left err)

            Right tests -> do
                putStrLn
                    ("  Extracted: " ++ show (length tests))
                return (fileID, path, Right tests)

    -- CSVヘッダー
    let header =
            "FileID,sourceLine,sourceColumn,testGroup,testName,"
            ++ "targetFunction,inputValues,actualExpression,"
            ++ "expectedValue,assertionType,testCategory,testPurpose"

    -- 成功したファイルのテストケースをCSV化
    let rows =
            [ testToCsv fileID tc
            | (fileID, _, Right tests) <- results
            , tc <- tests
            ]

    writeFile "program_output.csv"
        (unlines (header : rows))

    -- エラー情報を保存
    let errors =
            [ fileID ++ "," ++ path ++ "\n" ++ err
            | (fileID, path, Left err) <- results
            ]

    writeFile "program_output_errors.txt"
        (unlines errors)

    -- 最終集計
    let successCount =
            length [() | (_, _, Right _) <- results]

        errorCount =
            length [() | (_, _, Left _) <- results]

        testCount =
            sum [length tests | (_, _, Right tests) <- results]

    putStrLn "-----------------------------"
    putStrLn ("Successful files: " ++ show successCount)
    putStrLn ("Failed files: " ++ show errorCount)
    putStrLn ("Total extracted tests: " ++ show testCount)
    putStrLn "Output: program_output.csv"
    putStrLn "Errors: program_output_errors.txt"
