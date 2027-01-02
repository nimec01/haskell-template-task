{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RankNTypes #-}

module Haskell.Template.Helper (
  parse,
  rejectParse,
  bloc,
  encodeToYaml,
  extractModuleNameFromSource,
) where

import Data.Aeson (ToJSON)
import Data.List.Extra (takeEnd)
import qualified Data.Text as T (unpack)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.Lazy (pack)
import Data.Yaml.Pretty (defConfig, encodePretty, setConfCompare)
import Language.Haskell.Exts (
  Extension,
  Module,
  ParseMode (..),
  ParseResult (..),
  SrcLoc (..),
  SrcSpanInfo,
  defaultParseMode,
  parseModuleWithMode,
  readExtensions,
 )
import Text.PrettyPrint.Leijen.Text (Doc, text, vcat)
import Text.Regex.PCRE.Heavy (re, scan)

parse
  :: Monad m
  => (forall a. Doc -> m a)
  -> [Extension]
  -> String
  -> m (Module SrcSpanInfo)
parse reject exts' m = case readExtensions m of
  Nothing -> reject "cannot parse LANGUAGE pragmas at top of file"
  Just (_, exts) ->
    let parseMode =
          defaultParseMode {
            extensions = exts ++ exts'
            }
    in case parseModuleWithMode parseMode m of
         ParseOk a -> return a
         ParseFailed loc _ ->
           rejectParse reject m loc

rejectParse :: (Doc -> t) -> String -> SrcLoc -> t
rejectParse reject m loc =
  let
    (lPre, _) = splitAt (srcLine loc) $ lines m
    lPre' = takeEnd 3 lPre
    tag = replicate (srcColumn loc - 1) '.' ++ "^"
  in
    reject $
      vcat
        [ "Syntax error (your submission is no Haskell program):"
        , bloc $ lPre' ++ [tag]
        ]

bloc :: [String] -> Doc
bloc codeLines =
  let dash = text $ pack $ '+' : replicate 30 '-'
  in vcat [dash, vcat $ map (text . pack . ("| " ++)) codeLines, dash]

encodeToYaml :: ToJSON a => a -> String
encodeToYaml = T.unpack . decodeUtf8Lenient . encodePretty (setConfCompare compare defConfig)

extractModuleNameFromSource :: String -> String
extractModuleNameFromSource source = case scan moduleNameRegex source of
  ((_, [modName]) : _) -> modName
  _ -> "Main"
  where
    moduleNameRegex = [re|(?m)^\s*module\s+([A-Z][A-Za-z0-9_']*(\.[A-Z][A-Za-z0-9_']*)*)|]
