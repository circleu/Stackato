module Ast where


type Ast = [Statement]
data Statement
    = Create Expression Type (Maybe Expression)
    | Condition Expression Expression Expression
    | Expression Expression
    | Loop Expression Expression
    deriving (Show, Eq)
data Expression
    = Address Expression
    | Arithmetic String
    | Bitwise String
    | Chain Expression Expression
    | Comparison String
    | Identifier String
    | In Expression Expression
    | Indexing Expression Expression
    | Integer Int
    | Logical String
    | Module Expression Expression
    | Pop Expression
    | Reference Expression
    deriving (Show, Eq)
data Type
    = U1
    | U2
    | U4
    | U8
    | Array Type Expression
    deriving (Show, Eq)