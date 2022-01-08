init_getline :: IO String
init_getline = do
                str <- getLine
                return str

parseArgs :: IO [String]
parseArgs =  do
        str <- getLine
        return $ words str