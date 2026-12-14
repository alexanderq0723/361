fun double(x) = 2*x;

double(4);
double(0);
double(5-12);

fun factorial(x) = if x=0 then 1 else x*factorial(x-1);

factorial(5);
factorial(0);
factorial(20);

fun gcd(m,n):int = if m=n then n else if m>n then gcd(m-n,n) else gcd(m,n-m);

gcd(10,5);
gcd(3,4);
gcd(20,40);
gcd(7,21);

fun concat(x,y) = if x=[] then y else hd(x)::concat(tl(x),y);
concat([1,2],[3,4,5]);
concat([12,2,20,54,72],[20,40,68,67]);
concat([1],[]);
concat([],[]);

fun length(L) = if (L=nil) then 0 else 1+length(tl(L));

length([1,2,3,4,5]);
length([]);

fun doubleall(L) = if L=[] then [] else (2*hd(L))::doubleall(tl(L));

doubleall([1,2,3,4,5]);
doubleall([]);

fun reverse(L) = if L = nil then nil else reverse(tl(L)) @ [hd(L)];

reverse([1,2,3,4,5]);
reverse([]);

fun apply(f,L) = if (L=[]) then [] else f(hd(L))::(apply(f,tl(L)));

fun square(x) = (x:int)*x;
apply(square,[2,3,4]);
val it = [4,9,16] : int list;

apply(double,[1,3,5,7]);

fun exp(x,0) = 1
| exp(x,y) = x * exp(x,y-1);

fun exp1 x 0 = 1
| exp1 x y = x * exp1 x y-1;

exp(2,2);

exp1(2);

datatype Nat = Zero | Suc of Nat;

fun plus n Zero = n
  | plus n (Suc(p)) = Suc(plus n p);


plus (Suc(Zero)) (Suc(Zero));

plus (Suc(Suc(Zero))) (Suc(Suc(Zero)));


fun times n Zero = Zero
| times n (Suc(p)) = plus (times n p) n ;

times (Suc(Zero)) (Suc(Zero));

fun natint Zero = 0
| natint (Suc(n)) = natint(n) + 1;

natint(Suc(Suc(Suc(Zero))));

fun intnat 0 = Zero
| intnat n = Suc(intnat(n-1));

intnat(3);



(* Binary tree processing *)

datatype 'a BinaryTree = btempty |
bt of 'a * 'a BinaryTree * 'a BinaryTree;

fun left_subtree btempty = btempty
  | left_subtree (bt(_, left, _)) = left;

fun right_subtree btempty = btempty
  | right_subtree (bt(_, _, right)) = right;

exception label_has_nil_argument;

fun label btempty = raise label_has_nil_argument
  | label (bt(value, _, _)) = value;


(* Sample binary trees *)

val Tree =
    bt(2, btempty,
      bt(3, btempty,
        bt(7,
          bt(6,
            bt(5, btempty, btempty),
            btempty),
          bt(8, btempty, btempty))));

val Tree1 = bt(3, btempty, btempty);

val Tree2 =
    bt(5, bt(1, btempty, btempty), btempty);

val Tree3 =
    bt(7,
      bt(4, btempty, btempty),
      bt(12, btempty, btempty));

val Tree4 =
    bt("*",
      bt("/",
        bt("-", bt("7", btempty, btempty),
               bt("a", btempty, btempty)),
        bt("5", btempty, btempty)),
      bt("exp",
        bt("+", bt("a", btempty, btempty),
               bt("b", btempty, btempty)),
        bt("3", btempty, btempty)));

val Expression =
    bt("+",
      bt("*",
        bt("+",
          bt("2", btempty, btempty),
          bt("5", btempty, btempty)),
        bt("*",
          bt("3", btempty, btempty),
          bt("4", btempty, btempty))),
      bt("*",
        bt("1", btempty, btempty),
        bt("6", btempty, btempty)));


(* Functions *)

fun lookup (btempty, x) = false
  | lookup (bt(root:int, left, right), x:int) =
      if x = root then true
      else if x <= root then lookup(left, x)
      else lookup(right, x);


fun inorder (btempty) = []
  | inorder (bt(root:'a, left, right)) =
      inorder(left) @ (root :: inorder(right));


fun preorder (btempty) = []
  | preorder (bt(root:'a, left, right)) =
      root :: (preorder(left) @ preorder(right));


fun postorder (btempty) = []
  | postorder (bt(root:'a, left, right)) =
      postorder(left) @ postorder(right) @ [root];


lookup(Tree, 6);       (* true *)
lookup(Tree, 1);       (* false *)
lookup(Tree, 8);       (* true *)
lookup(Tree, 9);       (* false *)
lookup(btempty, 6);    (* false *)

inorder Tree;
(* [2,3,5,6,7,8] *)

preorder Tree;
(* [2,3,7,6,5,8] *)

postorder Tree;
(* [5,6,8,7,3,2] *)

inorder Expression;
(* ["2","5","+","3","4","*","*","1","6","*","+"] *)

preorder Expression;
(* ["+","*","+","2","5","*","3","4","*","1","6"] *)

postorder Expression;
(* ["2","5","+","3","4","*","*","1","6","*","+"] *)

lookup(Tree1, 3);      (* true *)
lookup(Tree1, 2);      (* false *)

lookup(Tree2, 5);      (* true *)
lookup(Tree2, 1);      (* true *)
lookup(Tree2, 3);      (* false *)

lookup(Tree3, 7);      (* true *)
lookup(Tree3, 4);      (* true *)
lookup(Tree3, 12);     (* true *)
lookup(Tree3, 9);      (* false *)

lookup(btempty, 6);    (* false *)
lookup(btempty, 0);    (* false *)

inorder Tree1;
(* [3] *)

inorder Tree2;
(* [1,5] *)

inorder Tree3;
(* [4,7,12] *)

inorder Tree4;
(* ["7","-","a","/","5","*","a","+","b","exp","3"] *)

preorder Tree1;
(* [3] *)

preorder Tree2;
(* [5,1] *)

preorder Tree3;
(* [7,4,12] *)

preorder Tree4;
(* ["*","/","-","7","a","5","exp","+","a","b","3"] *)

postorder Tree1;
(* [3] *)

postorder Tree2;
(* [1,5] *)

postorder Tree3;
(* [4,12,7] *)

postorder Tree4;
(* ["7","a","-","5","/","a","b","+","3","exp","*"] *)

inorder btempty;
(* [] *)

preorder btempty;
(* [] *)

postorder btempty;
(* [] *)

label Tree;
(* 2 *)

label Tree1;
(* 3 *)

label Tree2;
(* 5 *)

label Tree3;
(* 7 *)

label Tree4;
(* "*" *)

label Expression;

label btempty; 
(* label_has_nil_argument *)


