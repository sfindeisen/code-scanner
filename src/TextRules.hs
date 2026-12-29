{-# LANGUAGE OverloadedStrings #-}
-- | Rules for the text of any file, whatever its language.
module TextRules
    ( TextRule (..), checkText, contentFindings, credentials, cryptoMiner, directionControl
    , downloadToShell, dropSite, encodedPowershell, invisibleRun, offScreen, persistence
    , publicAddress, reverseShell
    ) where

import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

import File
import Pattern
import Report

data TextRule = TextRule Severity String String Pattern

-- * Patterns

downloadToShell, reverseShell, encodedPowershell, cryptoMiner, dropSite, publicAddress, credentials
    , persistence, invisibleRun, directionControl, offScreen :: Pattern

downloadToShell = anyOf
    [ wordEdge <> download <> wordEdge <> skipTo 500 "\n|" <> blanks 20
        <> optional ("sudo" <> char blank <> blanks 19)
        <> anyOf [shell, "python" <> optional "3", "perl", "node"] <> wordEdge
    , wordEdge <> anyOf [shell, "eval", "source"] <> wordEdge
        <> upTo 50 (`notElem` ['$', '<', '`', '\n'])
        <> anyOf ["$(", "<(", "`"] <> blanks 20 <> download <> wordEdge ]
  where
    download = anyOf ["curl", "wget"]
    shell = optional (anyOf ["ba", "da", "k", "z"]) <> "sh"

reverseShell = anyOf
    [ notAfter wordly <> "/dev/" <> anyOf ["tcp", "udp"] <> "/" <> char (not . isSpace)
    , wordEdge <> anyOf ["nc", "ncat", "netcat"] <> wordEdge <> upTo 80 (`notElem` ['|', ';', '\n'])
        <> char blank <> "-" <> upTo 5 isAsciiLower <> "e" <> wordEdge ]

encodedPowershell = wordEdge <> ignoringCase "powershell" <> optional (ignoringCase ".exe") <> wordEdge
    <> upTo 200 (/= '\n') <> char blank <> ignoringCase "-e"
    <> optional (anyOf [ignoringCase "nc", ignoringCase "ncodedcommand"]) <> char blank

cryptoMiner = wordEdge <> anyOf
    [ ignoringCase "stratum+" <> anyOf [ignoringCase "tcp", ignoringCase "ssl"] <> "://"
    , ignoringCase "xmrig" <> wordEdge ]

dropSite = wordEdge <> anyOf (map ignoringCase
    [ "discord.com/api/webhooks", "discordapp.com/api/webhooks", "api.telegram.org/bot"
    , "webhook.site", "pastebin.com/raw", "transfer.sh", "file.io", "jsonkeeper.com"
    , "api.npoint.io", "ngrok.app", "ngrok.dev", "ngrok.io", "ngrok-free.app", "ngrok-free.dev"
    , "ngrok-free.io", "pipedream.net", "oast.fun", "oast.live", "oast.me", "oast.online"
    , "oast.pro", "oast.site", "trycloudflare.com" ]) <> wordEdge

publicAddress = anyOf ["://", lineStart] <> computed isDigit readPublicAddress
    <> anyOf [lineEnd, char (`elem` [':', '/'])]

credentials = anyOf
    [ hidden [ "ssh", "aws", "gnupg", "kube", "azure", "netrc", "pypirc", "git-credentials"
             , "docker/config.json", "config/gcloud", "config/google-chrome", "config/chromium"
             , "config/solana", "mozilla/firefox", "electrum", "ethereum", "bitcoin" ]
    , notAfter wordly <> "/etc/shadow" <> wordEdge
    , wordEdge <> anyOf ["Login Data", "wallet.dat"] <> wordEdge
    , wordEdge <> "id_" <> anyOf ["rsa", "ed25519", "ecdsa"] <> wordEdge ]

persistence = anyOf
    [ hidden [ "bashrc", "bash_profile", "profile", "zshrc", "config/autostart"
             , "config/systemd/user" ]
    , notAfter wordly <> "/etc/" <> anyOf
        [ "crontab", "cron." <> char wordly <> upTo 9 wordly, "systemd/system", "profile.d", "rc.local"
        , "ld.so.preload", "sudoers" ] <> wordEdge
    , wordEdge <> "crontab" <> char blank <> blanks 19 <> "-"
    , wordEdge <> anyOf ["authorized_keys", "LD_PRELOAD"] <> wordEdge ]

-- | A hidden file or directory of the home directory.
hidden :: [Pattern] -> Pattern
hidden names = after (`elem` ("\n\t \"'/\\~" :: String)) <> "." <> anyOf names
    <> notBefore (\c -> wordly c || c == '-')

-- Emoji join a few of these; a payload or a hidden instruction needs a long run.
invisibleRun = atLeast 8 $ \c -> c >= '\x200b' && (c <= '\x200f' || c >= '\x2060' && c <= '\x2064'
    || c >= '\xfe00' && c <= '\xfe0f' || c >= '\xe0000' && c <= '\xe01ef')

directionControl = char $ \c -> c >= '\x202a' && c <= '\x202e' || c >= '\x2066' && c <= '\x2069'

-- Two blanks in a row are rare enough to measure the run only after them.
offScreen = notAfter isSpace <> char blank <> char blank <> atLeast 148 blank <> char (not . isSpace)

-- | Drop an IPv4 address of a public host from the front of the text.
readPublicAddress :: Text -> Maybe Text
readPublicAddress t = do
    (a, r1) <- octet t
    (b, r2) <- T.stripPrefix "." r1 >>= octet
    (c, r3) <- T.stripPrefix "." r2 >>= octet
    (_, rest) <- T.stripPrefix "." r3 >>= octet
    if isReserved a b c then Nothing else Just rest
  where
    octet :: Text -> Maybe (Int, Text)
    octet r
        | T.null digits || T.length digits > 3 || value > 255 = Nothing
        | T.length digits > 1 && T.head digits == '0' = Nothing
        | otherwise = Just (value, rest)
      where
        (digits, rest) = T.span isDigit r
        value = read (T.unpack digits)

    isReserved :: Int -> Int -> Int -> Bool
    isReserved a b c = a `elem` [0, 10, 127] || a >= 240 || (a, b) `elem` [(169, 254), (192, 168)]
        || a == 100 && b >= 64 && b < 128 || a == 172 && b >= 16 && b < 32
        || a == 198 && b `elem` [18, 19]
        || (a, b, c) `elem` [(192, 0, 0), (192, 0, 2), (198, 51, 100), (203, 0, 113)]

-- * Rules

contentRules, hiddenRules :: [(Pattern, TextRule)]
contentRules = map keyed
    [ TextRule HIGH "download-to-shell" "runs a download" downloadToShell
    , TextRule HIGH "reverse-shell" "may open a remote shell" reverseShell
    , TextRule HIGH "encoded-command" "encoded PowerShell command" encodedPowershell
    , TextRule HIGH "crypto-miner" "cryptocurrency mining" cryptoMiner
    , TextRule MEDIUM "drop-site" "service often used to deliver payloads or collect stolen data" dropSite
    , TextRule MEDIUM "ip-address" "hard-coded public IP address" publicAddress
    , TextRule MEDIUM "credentials" "names a place where secrets are kept" credentials
    , TextRule MEDIUM "persistence" "names a place that starts programs or grants access" persistence ]
hiddenRules = map keyed
    [ TextRule HIGH "hidden-text" "long run of invisible characters" invisibleRun
    , TextRule HIGH "hidden-text" "direction controls disguise what the code says" directionControl
    , TextRule HIGH "hidden-text" "content pushed off-screen by spaces" offScreen ]

keyed :: TextRule -> (Pattern, TextRule)
keyed r@(TextRule _ _ _ p) = (p, r)

findings :: FilePath -> [Match TextRule] -> [Finding]
findings name found =
    [ Finding s r name m (Just at) quoted | Match (TextRule s r m _) at quoted <- found ]

searchContent, searchHidden, searchAll :: Text -> [Match TextRule]
searchContent = search contentRules
searchHidden = search hiddenRules
searchAll = search (hiddenRules ++ contentRules)

contentFindings :: FilePath -> Text -> [Finding]
contentFindings name = findings name . searchContent

checkText :: File -> [Finding]
checkText file
    | not (isText file) = []
    | isDocumentation =
        -- It does not run, and install instructions often pipe to a shell. Hidden
        -- text stays severe: it targets readers and AI agents.
        findings name (searchHidden (text file))
            ++ [f { severity = LOW } | f <- contentFindings name (text file)]
    | otherwise = findings name (searchAll (text file))
  where
    name = filePath file
    isDocumentation = suffix name `elem` [".md", ".rst", ".txt", ".html"]
