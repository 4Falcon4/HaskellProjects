type Name = String
type Department = String
type Salary = Double
type Employee = (Name, Department, Salary)

 

-- Implement the following functions:
filterByDepartment :: Department -> [Employee] -> [Employee]
filterByDepartment dep ems =
    case ems of
        [] -> []
        e:ex | let (_,d,_) = e, d == dep -> [e] ++ filterByDepartment dep ex
             | otherwise -> []
        

    --  Filters employees in a given department. Use anonymous functions.
-- averageSalary :: [Employee] -> Salary

--     --  Uses map to extract salaries, then computes average. Use anonymous functions.
-- highEarners :: Salary -> [Employee] -> [Name]

--     --  Returns names of employees earning above a given salary. You can use filter, map, anonymous functions and composition.
-- departmentSummary :: [Employee] -> [(Department, Salary)]

    --  Returns a list of pairs of each department and its average salary.



-- Add the following main() function to the end of your code. 
main :: IO ()
main = do
    let employees = [ ("Alice", "Engineering", 105000),
            ("Bob", "Engineering", 98000),
            ("Carol", "HR", 75000),
            ("Dave", "Marketing", 67000),
            ("Eve", "HR", 53000),
            ("Fred", "Marketing", 81000)]
    let eng = filterByDepartment "Engineering" employees
    putStrLn $ "Engineering average salary: " ++ show (eng)
    -- putStrLn $ "Engineering average salary: " ++ show (averageSalary eng)
    -- putStrLn $ "Engineering high earners: " ++ show (highEarners 100000 eng)
    -- putStrLn "Department summaries:"
    -- mapM_ (\(d, avg) -> putStrLn (d ++ ": " ++ show avg)) (departmentSummary employees)