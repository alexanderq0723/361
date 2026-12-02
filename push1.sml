map;

fun f(x) = if x=0 then 1 else 5;
map f [1,2,4];

map f;

datatype 'a BinaryTree = btempty
| bt of 'a * 'a BinaryTree * 'a BinaryTree;

(** empty tree**)
btempty;

val t1=bt(1,btempty,btempty);

val t2 = bt(2, bt(3, btempty, btempty), bt(4,btempty, btempty));


val Expression = bt("+",bt("*",bt("+",bt("2",btempty,btempty),bt("5",btempty,btempty) ),bt("*",bt("3",btempty,btempty),bt("4",btempty,btempty) ) ),bt("*",bt("1",btempty,btempty),bt("6",btempty,btempty) ) );

val Expression = bt ("+",bt ("*",bt #,bt #),bt ("*",bt #,bt #)) : string BinaryTree

inorder(Expression);

val it = ["2","+","5","*","3","*","4","+","1","*","6"]

preorder(Expression);

val it = ["+","*","+","2","5","*","3","4","*","1","6"]

postorder(Expression);
val it = ["2","5","+","3","4","*","*","1","6","*","+"]