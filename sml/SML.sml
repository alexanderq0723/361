fun double(x) = 2*x;

fun factorial(x) =
    if x=0 then 1
    else x*factorial(x-1);

fun gcd(m,n):int =
    if m=n then n
    else if m>n then gcd(m-n,n)
    else gcd(m,n-m);

fun concat(x,y) =
    if x=[] then y
    else hd(x)::concat(tl(x),y);

fun length(L) =
    if L=nil then 0
    else 1+length(tl(L));

fun doubleall(L) =
    if L=[] then []
    else (2*hd(L))::doubleall(tl(L));

fun reverse(L) =
    if L=nil then nil
    else reverse(tl(L)) @ [hd(L)];

fun apply(f,L) =
    if L=[] then []
    else f(hd(L))::apply(f,tl(L));

fun square(x) = (x:int)*x;

fun exp(x,0) = 1
  | exp(x,y) = x * exp(x,y-1);

fun exp1 x 0 = 1
  | exp1 x y = x * exp1 x (y-1);

datatype Nat = Zero | Suc of Nat;

fun plus n Zero = n
  | plus n (Suc(p)) = Suc(plus n p);

fun times n Zero = Zero
  | times n (Suc(p)) = plus (times n p) n;

fun natint Zero = 0
  | natint (Suc(n)) = natint(n) + 1;

fun intnat 0 = Zero
  | intnat n = Suc(intnat(n-1));

(* Binary tree processing *)

datatype 'a BinaryTree =
    btempty
  | bt of 'a * 'a BinaryTree * 'a BinaryTree;

fun left_subtree btempty = btempty
  | left_subtree (bt(_, left, _)) = left;

fun right_subtree btempty = btempty
  | right_subtree (bt(_, _, right)) = right;

exception label_has_nil_argument;

fun label btempty = raise label_has_nil_argument
  | label (bt(value, _, _)) = value;

fun lookup (btempty, x) = false
  | lookup (bt(root:int, left, right), x:int) =
      if x = root then true
      else if x <= root then lookup(left, x)
      else lookup(right, x);

fun inorder btempty = []
  | inorder (bt(root:'a, left, right)) =
      inorder(left) @ (root :: inorder(right));

fun preorder btempty = []
  | preorder (bt(root:'a, left, right)) =
      root :: (preorder(left) @ preorder(right));

fun postorder btempty = []
  | postorder (bt(root:'a, left, right)) =
      postorder(left) @ postorder(right) @ [root];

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


(* Testing *)

double(4);
(* 8 *)

double(0);
(* 0 *)

double(5-12);
(* ~14 *)

double(~3);
(* ~6 *)

double(100);
(* 200 *)

factorial(5);
(* 120 *)

factorial(0);
(* 1 *)

factorial(20);
(* overflow error *)

factorial(1);
(* 1 *)

factorial(3);
(* 6 *)

factorial(7);
(* 5040 *)

gcd(10,5);
(* 5 *)

gcd(3,4);
(* 1 *)

gcd(20,40);
(* 20 *)

gcd(7,21);
(* 7 *)

gcd(12,18);
(* 6 *)

gcd(100,25);
(* 25 *)

gcd(17,17);
(* 17 *)

gcd(9,28);
(* 1 *)

concat([1,2],[3,4,5]);
(* [1,2,3,4,5] *)

concat([12,2,20,54,72],[20,40,68,67]);
(* [12,2,20,54,72,20,40,68,67] *)

concat([1],[]);
(* [1] *)

concat([],[]);
(* [] *)

concat([],[1,2,3]);
(* [1,2,3] *)

concat([5,6],[7]);
(* [5,6,7] *)

length([1,2,3,4,5]);
(* 5 *)

length([]);
(* 0 *)

length([1]);
(* 1 *)

length([10,20]);
(* 2 *)

length([1,2,3,4,5,6,7,8,9,10]);
(* 10 *)

doubleall([1,2,3,4,5]);
(* [2,4,6,8,10] *)

doubleall([]);
(* [] *)

doubleall([0]);
(* [0] *)

doubleall([10]);
(* [20] *)

doubleall([~1,~2,~3]);
(* [~2,~4,~6] *)

doubleall([5,0,~5]);
(* [10,0,~10] *)

reverse([1,2,3,4,5]);
(* [5,4,3,2,1] *)

reverse([]);
(* [] *)

reverse([1]);
(* [1] *)

reverse([10,20]);
(* [20,10] *)

reverse([1,2,3,4,5,6]);
(* [6,5,4,3,2,1] *)

square(2);
(* 4 *)

square(3);
(* 9 *)

square(0);
(* 0 *)

square(~4);
(* 16 *)

square(10);
(* 100 *)

apply(square,[2,3,4]);
(* [4,9,16] *)

apply(double,[1,3,5,7]);
(* [2,6,10,14] *)

apply(square,[]);
(* [] *)

apply(double,[0]);
(* [0] *)

apply(square,[0,1,2,3,4]);
(* [0,1,4,9,16] *)

apply(double,[~1,~2,~3]);
(* [~2,~4,~6] *)

exp(2,2);
(* 4 *)

exp(2,0);
(* 1 *)

exp(2,3);
(* 8 *)

exp(3,2);
(* 9 *)

exp(5,3);
(* 125 *)

exp(10,1);
(* 10 *)

exp(7,0);
(* 1 *)

exp1 2 2;
(* 4 *)

exp1 2 0;
(* 1 *)

exp1 2 3;
(* 8 *)

exp1 3 2;
(* 9 *)

exp1 5 3;
(* 125 *)

exp1 10 1;
(* 10 *)

plus (Suc(Zero)) (Suc(Zero));
(* Suc(Suc(Zero)) *)

plus (Suc(Suc(Zero))) (Suc(Suc(Zero)));
(* Suc(Suc(Suc(Suc(Zero)))) *)

plus Zero Zero;
(* Zero *)

plus Zero (Suc(Zero));
(* Suc(Zero) *)

plus (Suc(Suc(Zero))) Zero;
(* Suc(Suc(Zero)) *)

plus (Suc(Suc(Suc(Zero)))) (Suc(Zero));
(* Suc(Suc(Suc(Suc(Zero)))) *)

times (Suc(Zero)) (Suc(Zero));
(* Suc(Zero) *)

times (Suc(Suc(Zero))) (Suc(Suc(Zero)));
(* Suc(Suc(Suc(Suc(Zero)))) *)

times (Suc(Zero)) Zero;
(* Zero *)

times Zero (Suc(Zero));
(* Zero *)

times (Suc(Suc(Suc(Zero)))) (Suc(Suc(Zero)));
(* Suc(Suc(Suc(Suc(Suc(Suc(Zero)))))) *)

times (Suc(Suc(Zero))) (Suc(Suc(Suc(Zero))));
(* Suc(Suc(Suc(Suc(Suc(Suc(Zero)))))) *)

natint(Zero);
(* 0 *)

natint(Suc(Suc(Suc(Zero))));
(* 3 *)

natint(Suc(Zero));
(* 1 *)

natint(Suc(Suc(Zero)));
(* 2 *)

natint(Suc(Suc(Suc(Suc(Suc(Zero))))));
(* 5 *)

intnat(0);
(* Zero *)

intnat(3);
(* Suc(Suc(Suc(Zero))) *)

intnat(1);
(* Suc(Zero) *)

intnat(2);
(* Suc(Suc(Zero)) *)

intnat(5);
(* Suc(Suc(Suc(Suc(Suc(Zero))))) *)

left_subtree Tree;
(* btempty *)

left_subtree Tree1;
(* btempty *)

left_subtree Tree2;
(* bt(1,btempty,btempty) *)

left_subtree Tree3;
(* bt(4,btempty,btempty) *)

left_subtree btempty;
(* btempty *)

right_subtree Tree;
(* bt(3,btempty,bt(7,...)) *)

right_subtree Tree1;
(* btempty *)

right_subtree Tree2;
(* btempty *)

right_subtree Tree3;
(* bt(12,btempty,btempty) *)

right_subtree btempty;
(* btempty *)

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
(* "+" *)

label btempty;
(* label_has_nil_argument *)

lookup(Tree, 6);
(* true *)

lookup(Tree, 1);
(* false *)

lookup(Tree, 8);
(* true *)

lookup(Tree, 9);
(* false *)

lookup(btempty, 6);
(* false *)

lookup(Tree1, 3);
(* true *)

lookup(Tree1, 2);
(* false *)

lookup(Tree2, 5);
(* true *)

lookup(Tree2, 1);
(* true *)

lookup(Tree2, 3);
(* false *)

lookup(Tree3, 7);
(* true *)

lookup(Tree3, 4);
(* true *)

lookup(Tree3, 12);
(* true *)

lookup(Tree3, 9);
(* false *)

lookup(btempty, 0);
(* false *)

inorder Tree;
(* [2,3,5,6,7,8] *)

inorder Expression;
(* ["2","5","+","3","4","*","*","1","6","*","+"] *)

inorder Tree1;
(* [3] *)

inorder Tree2;
(* [1,5] *)

inorder Tree3;
(* [4,7,12] *)

inorder Tree4;
(* ["7","-","a","/","5","*","a","+","b","exp","3"] *)

inorder btempty;
(* [] *)

preorder Tree;
(* [2,3,7,6,5,8] *)

preorder Expression;
(* ["+","*","+","2","5","*","3","4","*","1","6"] *)

preorder Tree1;
(* [3] *)

preorder Tree2;
(* [5,1] *)

preorder Tree3;
(* [7,4,12] *)

preorder Tree4;
(* ["*","/","-","7","a","5","exp","+","a","b","3"] *)

preorder btempty;
(* [] *)

postorder Tree;
(* [5,6,8,7,3,2] *)

postorder Expression;
(* ["2","5","+","3","4","*","*","1","6","*","+"] *)

postorder Tree1;
(* [3] *)

postorder Tree2;
(* [1,5] *)

postorder Tree3;
(* [4,12,7] *)

postorder Tree4;
(* ["7","a","-","5","/","a","b","+","3","exp","*"] *)

postorder btempty;
(* [] *)
