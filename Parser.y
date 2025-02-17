-- vim: set filetype=happy :
{
module Parser (Select (..), parseError, parser) where

import Lexer (Token (..))
}

%name parser
%tokentype { Token }
%error { parseError }
%token
  select        { Select }
  from          { From }
  where         { Where }
  or            { Or }
  "("           { OpenParen} 
  ")"           { CloseParen }
  "="           { Equals }
  "!="          { NotEquals }
  "'"           { Quote }
  ","           { Comma }
  "*"           { Star }
  name          { Name $$ }


-- SELECT col1, col2, col3 FROM table
-- SELECT * FROM table WHERE (c = 'Hello') OR d != 'Goodbye'

%%

Sql : select ColumnList from name where Where { Columns $2 $4 $6 }
    | select "*" from name where Where        { Everything $4 $6 }

ColumnList : name                     { [ $1 ] }
           | ColumnList "," name      { $3 : $1 }

Where : Relation                      { [ $1 ] }
      | Where "OR" Relation           { $3 : $1 }

Relation : name BinOp Literal         { Relation $1 $2 $3 }
         | "(" name BinOp Literal ")" { Relation $2 $3 $4 }

BinOp : "="                           { EqOp }
      | "!="                          { NEqOp }

Literal : "'" name "'"                { $2 }

{
data BinOp = EqOp | NEqOp deriving (Eq, Ord, Show)
data Relation = Relation String BinOp String deriving (Eq, Ord, Show)
data Select = Everything String Where | Columns [String] String Where deriving (Eq, Ord, Show)

parseError :: [Token] -> a
parseError ts = error ("Can't parse tokens: " ++ show (take 10 ts))
}
