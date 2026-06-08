module Ast where


type Ast = [Statement]
data Statement
    = Create Expression Type (Maybe Statement)
    | Condition Statement Statement Statement
    | Expression Expression
    | In Expression Expression
    | Loop Statement Statement
    deriving (Show, Eq)
data Expression
    = Address Expression
    | Arithmetic String
    | Bitwise String
    | Chain Expression Expression
    | Comparison String
    | Identifier String
    | Indexing Expression Expression
    | Integer Int
    | Logical String
    | Module Expression Expression
    | Pop Statement
    deriving (Show, Eq)
data Type
    = U1
    | U2
    | U4
    | U8
    | Array Type Expression
    deriving (Show, Eq)