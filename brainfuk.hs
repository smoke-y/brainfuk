import Data.Char (chr, ord)

data Statement
    = Next Bool
    | Prev Bool
    | Inc  Bool
    | Dec  Bool
    | LSta Bool
    | LEnd Bool
    | Inp  Bool
    | Out  Bool
    deriving Show

data Prog
    = Statements [Statement]
    deriving Show

parse :: String -> Prog
parseInternal :: [Statement] -> String -> [Statement]

parseInternal acc str =
    case str of
        [] -> acc
        (x:xs) ->
            case x of
                '>' -> parseInternal (Next True : acc) xs
                '<' -> parseInternal (Prev True : acc) xs
                '+' -> parseInternal (Inc  True : acc) xs
                '-' -> parseInternal (Dec  True : acc) xs
                '[' -> parseInternal (LSta True : acc) xs
                ']' -> parseInternal (LEnd True : acc) xs
                ',' -> parseInternal (Inp  True : acc) xs
                '.' -> parseInternal (Out  True : acc) xs

parse =  Statements . reverse . parseInternal []

type Tape = [Int]
type State = (Tape, Int, Int)

initState :: State
initState = (replicate 30000 0, 0, 0)

getCell :: State -> Int
getCell (tape, dp, _) = tape !! dp

setCell :: State -> Int -> State
setCell (tape, dp, ip) val = (left ++ [val] ++ right, dp, ip)
  where
    (left, _:right) = splitAt dp tape

execStatement :: [Statement] -> State -> IO State
execStatement stmts state@(tape, dp, ip)
    | ip >= length stmts = return state
    | otherwise = case stmts !! ip of
        Next _ -> return (tape, dp+1, ip+1)
        Prev _ -> return (tape, dp-1, ip+1)
        Inc  _ -> return $ setCell (tape, dp, ip+1) (getCell state + 1)
        Dec  _ -> return $ setCell (tape, dp, ip+1) (getCell state - 1)
        LSta _ -> if getCell state == 0
                  then return (tape, dp, findEnd stmts ip + 1)
                  else return (tape, dp, ip + 1)
        LEnd _ -> if getCell state /= 0
                  then return (tape, dp, findSta stmts ip + 1)
                  else return (tape, dp, ip + 1)
        Out _  -> do
                    putChar (chr (getCell state + (ord '0')))
                    return (tape, dp, ip + 1)
        Inp _  -> do
                    c <- getChar
                    return $ setCell (tape, dp, ip + 1) (ord c - ord '0')

findSta :: [Statement] -> Int -> Int
findSta stmts ip = go (ip-1) 1
    where
        go i 0 = i+1
        go i d = case stmts !! i of
            LSta _ -> go (i-1) (d-1)
            LEnd _ -> go (i-1) (d+1)
            _      -> go (i-1) d

findEnd stmts ip = go (ip+1) 1
    where
        go i 0 = i-1
        go i d = case stmts !! i of
            LSta _ -> go (i+1) (d+1)
            LEnd _ -> go (i+1) (d-1)
            _      -> go (i+1) d

run (Statements stmts) = runLoop stmts initState
  where
    runLoop stmts state@(_, _, ip)
        | ip >= length stmts = return state
        | otherwise = do
            newState <- execStatement stmts state
            runLoop stmts newState

main = do
    let prog = parse ",[>++<-]>."
    run prog
    putStrLn ""
