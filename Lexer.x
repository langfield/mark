-- vim: set filetype=alex :
{
module Lexer (Token (..), lexer) where
}

%wrapper "basic"

tokens :-
  $white+       ;
  "SELECT"      { \_ -> Select }
  "FROM"        { \_ -> From }
  "WHERE"       { \_ -> Where }
  "OR"          { \_ -> Or }
  "("           { \_ -> OpenParen }
  ")"           { \_ -> CloseParen }
  ","           { \_ -> Comma }
  "*"           { \_ -> Star }
  "="           { \_ -> Equals }
  "!="          { \_ -> NotEquals }
  "'"           { \_ -> Quote }
  [a-z0-9]+     { \s -> Name s }

{
lexer :: String -> [Token]
lexer = alexScanTokens

data Token = Select | From | Where | Or | OpenParen | CloseParen | Equals | NotEquals | Quote | Name String | Comma | Star deriving Show
}
