module Common where

import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec

type Parser = Parsec Void T.Text

unsafeParse ::
  (VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Parsec e s a -> s -> a
unsafeParse p s =
  case runParser p "<input>" s of
    Right x -> x
    Left e -> error (errorBundlePretty e)

parseFile ::
  (ShowErrorComponent e) =>
  Parsec e T.Text a -> FilePath -> IO a
parseFile p path = do
  contents <- readFile path
  pure $ unsafeParse p (T.pack contents)
