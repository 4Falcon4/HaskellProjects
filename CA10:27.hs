-- Define data structures.

type Name = String
type Grades = [Double]
type Student = (Name, Grades)

 

-- Implement the following functions:

average :: Grades -> Double
average xs =
  case xs of
    [] -> 0
    _  -> sum xs / fromIntegral (length xs)
-- Use case expressions to handle pattern matching on lists (return 0 if []).

letterGrade :: Double -> String
letterGrade x
    | x >= 90 = "A"
    | x >= 80 = "B"
    | x >= 70 = "C"
    | x >= 60 = "D"
    | otherwise = "F"
-- Use guards for A/B/C/D/F mapping.

studentSummary :: Student -> String
studentSummary (name, grades) =
  name ++ ": Average = " ++ show avg ++ ", Grade = " ++ grade
  where
    avg = average grades
    grade = letterGrade avg

-- Use where binding to compute average and letter grade.

classAverage :: [Student] -> Double
classAverage students = 
    gsum / fromIntegral gtotal
    where
      gsum = 
        case students of
        [] -> 0
        ((_, grades)) -> sum grades
      gtotal =
        case students of
        [] -> 0
        ((_, grades)) -> length grades

-- Use recursion to compute overall class average.


main :: IO ()
main = do
    let students = [ ("Alice", [80, 90]), ("Bob", [95, 90]), ("Carol", [70, 90, 100]) ]
    mapM_ (putStrLn . studentSummary) students
    putStrLn $ "Class average: " ++ show (classAverage students)