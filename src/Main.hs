module Main where

data Object = Object [Int] deriving (Show) deriving (Eq)
data Function = Func Object Object deriving (Show)
data Space =
    Obj Object 
    | Fn Function
    deriving (Show)
data Interval =  I Space Space deriving (Show)
myobject_a :: Object
myobject_a = Object [1,2,3,4] 
myobject_b :: Object
myobject_b = Object [2,3,4,5]

myfunc :: Function
myfunc = Func myobject_a myobject_b

myspace :: Space
myspace = Fn myfunc

myobject_c :: Object
myobject_c = Object [4,3,2,1] 
myobject_d :: Object
myobject_d = Object [5,4,3,2]

myfunc1 :: Function
myfunc1 = Func myobject_c myobject_d

myspace1 :: Space
myspace1 = Fn myfunc1

myInterval :: Interval
myInterval = I myspace myspace1

check_object :: Object -> Object -> Bool
check_object (Object set) (Object set1) = if length set == length set1 then True else False

check_space :: Space -> Space -> Bool
check_space (Fn _) (Fn _)  = True
check_space (Fn _) (Obj _) = False
check_space (Obj _) (Obj _) = True
check_space (Obj _) (Fn _) = False

check_interval :: Interval -> Bool
check_interval (I space1 space2) = check_space space1 space2 

is_equal_none_space :: Space -> Space -> Bool
is_equal_none_space (Obj set) (Obj set1) = if set == set1 then True else False
is_equal_none_space (Fn _) (Fn _) = False
is_equal_none_space (Fn _) (Obj _) = False
is_equal_none_space (Obj _) (Fn _) = False

main :: IO ()
main = do
    print (check_object myobject_a myobject_b)
    print (check_object myobject_c myobject_d)
    print (check_space myspace myspace1)
    print (check_interval myInterval)
    print myInterval
