module Main where

data Object = Str String | Int Int
data Function = Func Object Object
data Space = Obj Object | Fn Function
data Interval =  I Space Space
myobject_a :: Object
myobject_a = Str "a"
myobject_b :: Object
myobject_b = Str "b"

myfunc :: Function
myfunc = Func myobject_a myobject_b

myspace1 :: Space
myspace1 = Fn myfunc

myspace2 :: Space
myspace2 = Obj myobject_a

check_space :: Space -> Space -> Bool
check_space (Fn _) (Fn _)  = True
check_space (Fn _) (Obj _) = False
check_space (Obj _) (Obj _) = True
check_space (Obj _) (Fn _) = False

main :: IO ()
main = print (check_space myspace1 myspace2)
