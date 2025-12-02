module Common where

import Data.Text qualified as T
import Text.Megaparsec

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
