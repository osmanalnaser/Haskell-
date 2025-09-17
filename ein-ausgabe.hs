import System.IO 
import Data.Char 


main :: IO () 
main = do 
    
    content <- readFile "one-hit-wonder.txt"
    putStr "Wählen Sie einen Gesangsstil: "
    style <- getLine
    putStr "Wie ist Ihr Name?"
    name <- getLine 
    putStrLn "Hier ist Ihr Lied: "
    let newSong = sing style (change name content)
    putStr newSong 

sing :: String -> String -> String 
sing style lyrics | style == "laut" = [toUpper c | c <- lyrics]
                  | style == "leise" = [toLower c | c <- lyrics]
                  | otherwise = lyrics 

change :: String -> String -> String
change name song = unlines [unwords [
                        if w == "Macarena" then name else w | w <- words l 
                            ] | l <- lines song]

main2 :: IO () 
main2 = do 
    putStr "Deutsches Wort: "
    deutsch <- getLine 
    putStr "Bairisches Wort: "
    bairisch <- getLine 
    if null deutsch || null bairisch 
        then putStrLn "Auf Wiedersehen"
        else do 
            putStrLn $ "'" ++ deutsch ++ "' heisst auf Bairisch '" ++ bairisch ++ "'"

main3 :: IO () 
main3 = do 
    hSetBuffering stdout NoBuffering 
    file <- openFile "woerterbuch.txt" AppendMode 
    promptForTranslations file 
    hClose file 

promptForTranslations :: Handle -> IO () 
promptForTranslations file = do 
    putStr "Deutsches Wort: "
    deutsch <- getLine 
    putStr "Bairisches Wort: "
    bairisch <- getLine 
    if null deutsch || null bairisch 
    then putStrLn "Auf Wiedersehen"
    else do 
        putStrLn $ "'" ++ deutsch ++ "' heisst auf Bairisch '" ++ bairisch ++ "'"
        hPrint file (deutsch, bairisch)
        promptForTranslations file 



            