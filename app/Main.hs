{-# LANGUAGE OverloadedStrings #-}

import Control.Concurrent (threadDelay, forkIO)
import Data.Char (isDigit, toLower)
import System.Environment (getArgs)
import System.Exit (exitWith, exitFailure)
import System.Posix.Signals (signalProcessGroup, sigKILL)
import System.Posix.Process (getProcessGroupIDOf)
import System.Process (createProcess, proc, waitForProcess, terminateProcess, 
                      std_in, std_out, std_err, create_group, StdStream(Inherit), 
                      delegate_ctlc, getPid)
import Text.Read (readMaybe)

-- 単位付き文字列をマイクロ秒に変換
parseToMicroseconds :: String -> Maybe Int
parseToMicroseconds s = 
    let (numStr, unit) = span isDigit s
    in do
        num <- readMaybe numStr :: Maybe Int
        case map toLower unit of
            "ms" -> Just (num * 1000)
            "s"  -> Just (num * 1000000)
            "m"  -> Just (num * 60000000)
            "h"  -> Just (num * 3600000000)
            "d"  -> Just (num * 86400000000)
            ""   -> Just (num * 1000000) -- デフォルトは秒
            _    -> Nothing

main :: IO ()
main = do
    args <- getArgs
    case args of
        (durStr : cmdName : cmdArgs) -> do
            case parseToMicroseconds durStr of
                Nothing -> putStrLn "Invalid duration" >> exitFailure
                Just microsecs -> runTimeout microsecs cmdName cmdArgs
        _ -> putStrLn "Usage: mtimeout <duration> <command> [args...]" >> exitFailure

runTimeout :: Int -> String -> [String] -> IO ()
runTimeout microsecs cmd args = do
    -- プロセス設定: 新しいプロセスグループを作成し、出力を継承する
    let pSpec = (proc cmd args) 
                { std_in = Inherit, std_out = Inherit, std_err = Inherit
                , create_group = True     -- これが Go の Setpgid: true に相当
                , delegate_ctlc = True    -- Ctrl-C を子プロセスに任せる
                }

    (_, _, _, ph) <- createProcess pSpec

    -- タイムアウト監視スレッド
    _ <- forkIO $ do
        threadDelay microsecs
        -- タイムアウトしたらプロセスグループ全体に SIGKILL を送る
        -- (負のPIDを指定するのと同等)
        maybePid <- getPid ph >>= traverse getProcessGroupIDOf
        case maybePid of
            Just pgid -> signalProcessGroup sigKILL pgid
            Nothing   -> terminateProcess ph

    -- 終了を待機
    exitCode <- waitForProcess ph
    exitWith exitCode

-- プロセスハンドルからグループIDを取得するためのヘルパー（Unix用）
-- 簡易的にプロセスの終了コードを確認して終了する