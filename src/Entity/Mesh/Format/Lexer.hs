{-# LANGUAGE OverloadedStrings #-}
module Entity.Mesh.Format.Lexer where


import Data.Text (Text)
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

type Parser m = ParsecT Void Text m

ws :: Parser m ()
ws = L.space space1 (L.skipLineComment "#") empty

lexeme :: Parser m a -> Parser m a
lexeme = L.lexeme ws

symbol :: Text -> Parser m Text
symbol = L.symbol ws

vFloat :: Parser m Float
vFloat = hspace *> (L.signed (pure ()) (try L.float <|> L.decimal) )<* hspace