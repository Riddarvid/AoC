module Utils.Split (splitOn) where

-- If the first or last element is delim, then there will be an empty list at the start or the end.
-- Similarly, if there are two delims next to each other, that will result in an empty list between them.
splitOn :: (a -> Bool) -> [a] -> [[a]]
splitOn isDelim = go
  where
    go xs = case xs of
      [] -> [[]]
      _ -> case end of
        [] -> [start]
        (_ : end') -> start : go end'
      where
        (start, end) = spanDelim xs
    spanDelim = span $ not . isDelim