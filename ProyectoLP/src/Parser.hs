{-# OPTIONS_GHC -w #-}
module Parser where

import Lexer

import Data.List
import qualified Data.Array as Happy_Data_Array
import qualified Data.Bits as Bits
import Control.Applicative(Applicative(..))
import Control.Monad (ap)

-- parser produced by Happy Version 1.20.1.1

data HappyAbsSyn t4 t5 t6 t7 t8 t9 t10 t11
	= HappyTerminal (Token)
	| HappyErrorToken Prelude.Int
	| HappyAbsSyn4 t4
	| HappyAbsSyn5 t5
	| HappyAbsSyn6 t6
	| HappyAbsSyn7 t7
	| HappyAbsSyn8 t8
	| HappyAbsSyn9 t9
	| HappyAbsSyn10 t10
	| HappyAbsSyn11 t11

happyExpList :: Happy_Data_Array.Array Prelude.Int Prelude.Int
happyExpList = Happy_Data_Array.listArray (0,110) ([14336,4096,0,8,0,0,0,0,0,0,0,0,0,0,0,63488,57343,92,56,16,14336,4096,0,56,16,0,4096,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,16,14336,4096,0,0,16,0,0,0,0,256,14336,4096,0,32,0,0,0,1,56,16,0,8192,0,0,32,0,8192,0,0,0,0,0,0,0,0,0,0,0,0,32,8192,0,0,0,32,8192,0,0,56,16,0,8192,0,56,16,14336,4096,0,0,16,0,8192,0,0,0,14336,4096,0,56,16,14336,4096,0,0,32,0,0,2,0,32,0,0,0,0,8192,0,0,2,0,256,14336,4096,0,0,0,0,0,1,0,0,0,0,0,0,32,0,0,0,0,32,0,0,0,0
	])

{-# NOINLINE happyExpListPerState #-}
happyExpListPerState st =
    token_strs_expected
  where token_strs = ["error","%dummy","%start_parser","SASA","OP1","OP2","args","LET","defs","encabezado","condiciones","num","bool","id","'+'","'-'","'*'","'/'","add1","sub1","sqrt","expt","'<'","'>'","'='","not","or","and","'('","')'","let","letStar","'['","']'","lambda","if","cond","else","letrec","%eof"]
        bit_start = st Prelude.* 40
        bit_end = (st Prelude.+ 1) Prelude.* 40
        read_bit = readArrayBit happyExpList
        bits = Prelude.map read_bit [bit_start..bit_end Prelude.- 1]
        bits_indexed = Prelude.zip bits [0..39]
        token_strs_expected = Prelude.concatMap f bits_indexed
        f (Prelude.False, _) = []
        f (Prelude.True, nr) = [token_strs Prelude.!! nr]

action_0 (12) = happyShift action_2
action_0 (13) = happyShift action_4
action_0 (14) = happyShift action_5
action_0 (29) = happyShift action_6
action_0 (4) = happyGoto action_3
action_0 _ = happyFail (happyExpListPerState 0)

action_1 (12) = happyShift action_2
action_1 _ = happyFail (happyExpListPerState 1)

action_2 _ = happyReduce_1

action_3 (40) = happyAccept
action_3 _ = happyFail (happyExpListPerState 3)

action_4 _ = happyReduce_2

action_5 _ = happyReduce_3

action_6 (12) = happyShift action_2
action_6 (13) = happyShift action_4
action_6 (14) = happyShift action_5
action_6 (15) = happyShift action_11
action_6 (16) = happyShift action_12
action_6 (17) = happyShift action_13
action_6 (18) = happyShift action_14
action_6 (19) = happyShift action_15
action_6 (20) = happyShift action_16
action_6 (21) = happyShift action_17
action_6 (22) = happyShift action_18
action_6 (23) = happyShift action_19
action_6 (24) = happyShift action_20
action_6 (25) = happyShift action_21
action_6 (26) = happyShift action_22
action_6 (27) = happyShift action_23
action_6 (28) = happyShift action_24
action_6 (29) = happyShift action_6
action_6 (31) = happyShift action_25
action_6 (32) = happyShift action_26
action_6 (35) = happyShift action_27
action_6 (36) = happyShift action_28
action_6 (37) = happyShift action_29
action_6 (39) = happyShift action_30
action_6 (4) = happyGoto action_7
action_6 (5) = happyGoto action_8
action_6 (6) = happyGoto action_9
action_6 (8) = happyGoto action_10
action_6 _ = happyFail (happyExpListPerState 6)

action_7 (12) = happyShift action_2
action_7 (13) = happyShift action_4
action_7 (14) = happyShift action_5
action_7 (29) = happyShift action_6
action_7 (4) = happyGoto action_35
action_7 (7) = happyGoto action_38
action_7 _ = happyFail (happyExpListPerState 7)

action_8 (12) = happyShift action_2
action_8 (13) = happyShift action_4
action_8 (14) = happyShift action_5
action_8 (29) = happyShift action_6
action_8 (4) = happyGoto action_37
action_8 _ = happyFail (happyExpListPerState 8)

action_9 (12) = happyShift action_2
action_9 (13) = happyShift action_4
action_9 (14) = happyShift action_5
action_9 (29) = happyShift action_6
action_9 (4) = happyGoto action_35
action_9 (7) = happyGoto action_36
action_9 _ = happyFail (happyExpListPerState 9)

action_10 (29) = happyShift action_34
action_10 _ = happyFail (happyExpListPerState 10)

action_11 _ = happyReduce_15

action_12 _ = happyReduce_16

action_13 _ = happyReduce_17

action_14 _ = happyReduce_18

action_15 _ = happyReduce_11

action_16 _ = happyReduce_12

action_17 _ = happyReduce_13

action_18 _ = happyReduce_24

action_19 _ = happyReduce_19

action_20 _ = happyReduce_20

action_21 _ = happyReduce_21

action_22 _ = happyReduce_14

action_23 _ = happyReduce_22

action_24 _ = happyReduce_23

action_25 _ = happyReduce_27

action_26 _ = happyReduce_28

action_27 (29) = happyShift action_33
action_27 _ = happyFail (happyExpListPerState 27)

action_28 (12) = happyShift action_2
action_28 (13) = happyShift action_4
action_28 (14) = happyShift action_5
action_28 (29) = happyShift action_6
action_28 (4) = happyGoto action_32
action_28 _ = happyFail (happyExpListPerState 28)

action_29 (29) = happyShift action_31
action_29 _ = happyFail (happyExpListPerState 29)

action_30 _ = happyReduce_29

action_31 (33) = happyShift action_49
action_31 (11) = happyGoto action_48
action_31 _ = happyFail (happyExpListPerState 31)

action_32 (12) = happyShift action_2
action_32 (13) = happyShift action_4
action_32 (14) = happyShift action_5
action_32 (29) = happyShift action_6
action_32 (4) = happyGoto action_47
action_32 _ = happyFail (happyExpListPerState 32)

action_33 (14) = happyShift action_46
action_33 (10) = happyGoto action_45
action_33 _ = happyFail (happyExpListPerState 33)

action_34 (33) = happyShift action_44
action_34 (9) = happyGoto action_43
action_34 _ = happyFail (happyExpListPerState 34)

action_35 (12) = happyShift action_2
action_35 (13) = happyShift action_4
action_35 (14) = happyShift action_5
action_35 (29) = happyShift action_6
action_35 (4) = happyGoto action_35
action_35 (7) = happyGoto action_42
action_35 _ = happyReduce_25

action_36 (30) = happyShift action_41
action_36 _ = happyFail (happyExpListPerState 36)

action_37 (30) = happyShift action_40
action_37 _ = happyFail (happyExpListPerState 37)

action_38 (30) = happyShift action_39
action_38 _ = happyFail (happyExpListPerState 38)

action_39 _ = happyReduce_8

action_40 _ = happyReduce_4

action_41 _ = happyReduce_5

action_42 _ = happyReduce_26

action_43 (30) = happyShift action_56
action_43 _ = happyFail (happyExpListPerState 43)

action_44 (14) = happyShift action_55
action_44 _ = happyFail (happyExpListPerState 44)

action_45 (30) = happyShift action_54
action_45 _ = happyFail (happyExpListPerState 45)

action_46 (14) = happyShift action_46
action_46 (10) = happyGoto action_53
action_46 _ = happyReduce_32

action_47 (12) = happyShift action_2
action_47 (13) = happyShift action_4
action_47 (14) = happyShift action_5
action_47 (29) = happyShift action_6
action_47 (4) = happyGoto action_52
action_47 _ = happyFail (happyExpListPerState 47)

action_48 (30) = happyShift action_51
action_48 _ = happyFail (happyExpListPerState 48)

action_49 (12) = happyShift action_2
action_49 (13) = happyShift action_4
action_49 (14) = happyShift action_5
action_49 (29) = happyShift action_6
action_49 (4) = happyGoto action_50
action_49 _ = happyFail (happyExpListPerState 49)

action_50 (12) = happyShift action_2
action_50 (13) = happyShift action_4
action_50 (14) = happyShift action_5
action_50 (29) = happyShift action_6
action_50 (4) = happyGoto action_62
action_50 _ = happyFail (happyExpListPerState 50)

action_51 (29) = happyShift action_61
action_51 _ = happyFail (happyExpListPerState 51)

action_52 (30) = happyShift action_60
action_52 _ = happyFail (happyExpListPerState 52)

action_53 _ = happyReduce_33

action_54 (12) = happyShift action_2
action_54 (13) = happyShift action_4
action_54 (14) = happyShift action_5
action_54 (29) = happyShift action_6
action_54 (4) = happyGoto action_59
action_54 _ = happyFail (happyExpListPerState 54)

action_55 (12) = happyShift action_2
action_55 (13) = happyShift action_4
action_55 (14) = happyShift action_5
action_55 (29) = happyShift action_6
action_55 (4) = happyGoto action_58
action_55 _ = happyFail (happyExpListPerState 55)

action_56 (12) = happyShift action_2
action_56 (13) = happyShift action_4
action_56 (14) = happyShift action_5
action_56 (29) = happyShift action_6
action_56 (4) = happyGoto action_57
action_56 _ = happyFail (happyExpListPerState 56)

action_57 (30) = happyShift action_67
action_57 _ = happyFail (happyExpListPerState 57)

action_58 (34) = happyShift action_66
action_58 _ = happyFail (happyExpListPerState 58)

action_59 (30) = happyShift action_65
action_59 _ = happyFail (happyExpListPerState 59)

action_60 _ = happyReduce_9

action_61 (38) = happyShift action_64
action_61 _ = happyFail (happyExpListPerState 61)

action_62 (34) = happyShift action_63
action_62 _ = happyFail (happyExpListPerState 62)

action_63 (33) = happyShift action_49
action_63 (11) = happyGoto action_70
action_63 _ = happyReduce_34

action_64 (12) = happyShift action_2
action_64 (13) = happyShift action_4
action_64 (14) = happyShift action_5
action_64 (29) = happyShift action_6
action_64 (4) = happyGoto action_69
action_64 _ = happyFail (happyExpListPerState 64)

action_65 _ = happyReduce_7

action_66 (33) = happyShift action_44
action_66 (9) = happyGoto action_68
action_66 _ = happyReduce_30

action_67 _ = happyReduce_6

action_68 _ = happyReduce_31

action_69 (30) = happyShift action_71
action_69 _ = happyFail (happyExpListPerState 69)

action_70 _ = happyReduce_35

action_71 (30) = happyShift action_72
action_71 _ = happyFail (happyExpListPerState 71)

action_72 _ = happyReduce_10

happyReduce_1 = happySpecReduce_1  4 happyReduction_1
happyReduction_1 (HappyTerminal (TokenNum happy_var_1))
	 =  HappyAbsSyn4
		 (NumS happy_var_1
	)
happyReduction_1 _  = notHappyAtAll 

happyReduce_2 = happySpecReduce_1  4 happyReduction_2
happyReduction_2 (HappyTerminal (TokenBool happy_var_1))
	 =  HappyAbsSyn4
		 (BooleanS happy_var_1
	)
happyReduction_2 _  = notHappyAtAll 

happyReduce_3 = happySpecReduce_1  4 happyReduction_3
happyReduction_3 (HappyTerminal (TokenId happy_var_1))
	 =  HappyAbsSyn4
		 (IdS happy_var_1
	)
happyReduction_3 _  = notHappyAtAll 

happyReduce_4 = happyReduce 4 4 happyReduction_4
happyReduction_4 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyAbsSyn5  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (Op1S happy_var_2 happy_var_3
	) `HappyStk` happyRest

happyReduce_5 = happyReduce 4 4 happyReduction_5
happyReduction_5 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	(HappyAbsSyn6  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (Op2S happy_var_2 happy_var_3
	) `HappyStk` happyRest

happyReduce_6 = happyReduce 7 4 happyReduction_6
happyReduction_6 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_6) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn9  happy_var_4) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn8  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (LetS happy_var_2 happy_var_4 happy_var_6
	) `HappyStk` happyRest

happyReduce_7 = happyReduce 7 4 happyReduction_7
happyReduction_7 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_6) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn10  happy_var_4) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (FunS happy_var_4 happy_var_6
	) `HappyStk` happyRest

happyReduce_8 = happyReduce 4 4 happyReduction_8
happyReduction_8 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	(HappyAbsSyn4  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (AppFunS happy_var_2 happy_var_3
	) `HappyStk` happyRest

happyReduce_9 = happyReduce 6 4 happyReduction_9
happyReduction_9 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_5) `HappyStk`
	(HappyAbsSyn4  happy_var_4) `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (IfS happy_var_3 happy_var_4 happy_var_5
	) `HappyStk` happyRest

happyReduce_10 = happyReduce 10 4 happyReduction_10
happyReduction_10 (_ `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn4  happy_var_8) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn11  happy_var_4) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (CondS happy_var_4 happy_var_8
	) `HappyStk` happyRest

happyReduce_11 = happySpecReduce_1  5 happyReduction_11
happyReduction_11 _
	 =  HappyAbsSyn5
		 ("add1"
	)

happyReduce_12 = happySpecReduce_1  5 happyReduction_12
happyReduction_12 _
	 =  HappyAbsSyn5
		 ("sub1"
	)

happyReduce_13 = happySpecReduce_1  5 happyReduction_13
happyReduction_13 _
	 =  HappyAbsSyn5
		 ("sqrt"
	)

happyReduce_14 = happySpecReduce_1  5 happyReduction_14
happyReduction_14 _
	 =  HappyAbsSyn5
		 ("not"
	)

happyReduce_15 = happySpecReduce_1  6 happyReduction_15
happyReduction_15 _
	 =  HappyAbsSyn6
		 ("+"
	)

happyReduce_16 = happySpecReduce_1  6 happyReduction_16
happyReduction_16 _
	 =  HappyAbsSyn6
		 ("-"
	)

happyReduce_17 = happySpecReduce_1  6 happyReduction_17
happyReduction_17 _
	 =  HappyAbsSyn6
		 ("*"
	)

happyReduce_18 = happySpecReduce_1  6 happyReduction_18
happyReduction_18 _
	 =  HappyAbsSyn6
		 ("/"
	)

happyReduce_19 = happySpecReduce_1  6 happyReduction_19
happyReduction_19 _
	 =  HappyAbsSyn6
		 ("<"
	)

happyReduce_20 = happySpecReduce_1  6 happyReduction_20
happyReduction_20 _
	 =  HappyAbsSyn6
		 (">"
	)

happyReduce_21 = happySpecReduce_1  6 happyReduction_21
happyReduction_21 _
	 =  HappyAbsSyn6
		 ("="
	)

happyReduce_22 = happySpecReduce_1  6 happyReduction_22
happyReduction_22 _
	 =  HappyAbsSyn6
		 ("or"
	)

happyReduce_23 = happySpecReduce_1  6 happyReduction_23
happyReduction_23 _
	 =  HappyAbsSyn6
		 ("and"
	)

happyReduce_24 = happySpecReduce_1  6 happyReduction_24
happyReduction_24 _
	 =  HappyAbsSyn6
		 ("expt"
	)

happyReduce_25 = happySpecReduce_1  7 happyReduction_25
happyReduction_25 (HappyAbsSyn4  happy_var_1)
	 =  HappyAbsSyn7
		 ([happy_var_1]
	)
happyReduction_25 _  = notHappyAtAll 

happyReduce_26 = happySpecReduce_2  7 happyReduction_26
happyReduction_26 (HappyAbsSyn7  happy_var_2)
	(HappyAbsSyn4  happy_var_1)
	 =  HappyAbsSyn7
		 (happy_var_1:happy_var_2
	)
happyReduction_26 _ _  = notHappyAtAll 

happyReduce_27 = happySpecReduce_1  8 happyReduction_27
happyReduction_27 _
	 =  HappyAbsSyn8
		 ("let"
	)

happyReduce_28 = happySpecReduce_1  8 happyReduction_28
happyReduction_28 _
	 =  HappyAbsSyn8
		 ("let*"
	)

happyReduce_29 = happySpecReduce_1  8 happyReduction_29
happyReduction_29 _
	 =  HappyAbsSyn8
		 ("letrec"
	)

happyReduce_30 = happyReduce 4 9 happyReduction_30
happyReduction_30 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyTerminal (TokenId happy_var_2)) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn9
		 ([(happy_var_2,happy_var_3)]
	) `HappyStk` happyRest

happyReduce_31 = happyReduce 5 9 happyReduction_31
happyReduction_31 ((HappyAbsSyn9  happy_var_5) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyTerminal (TokenId happy_var_2)) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn9
		 ((happy_var_2,happy_var_3) : happy_var_5
	) `HappyStk` happyRest

happyReduce_32 = happySpecReduce_1  10 happyReduction_32
happyReduction_32 (HappyTerminal (TokenId happy_var_1))
	 =  HappyAbsSyn10
		 ([happy_var_1]
	)
happyReduction_32 _  = notHappyAtAll 

happyReduce_33 = happySpecReduce_2  10 happyReduction_33
happyReduction_33 (HappyAbsSyn10  happy_var_2)
	(HappyTerminal (TokenId happy_var_1))
	 =  HappyAbsSyn10
		 (happy_var_1:happy_var_2
	)
happyReduction_33 _ _  = notHappyAtAll 

happyReduce_34 = happyReduce 4 11 happyReduction_34
happyReduction_34 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyAbsSyn4  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn11
		 ([(happy_var_2, happy_var_3)]
	) `HappyStk` happyRest

happyReduce_35 = happyReduce 5 11 happyReduction_35
happyReduction_35 ((HappyAbsSyn11  happy_var_5) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyAbsSyn4  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn11
		 ((happy_var_2,happy_var_3): happy_var_5
	) `HappyStk` happyRest

happyNewToken action sts stk [] =
	action 40 40 notHappyAtAll (HappyState action) sts stk []

happyNewToken action sts stk (tk:tks) =
	let cont i = action i i tk (HappyState action) sts stk tks in
	case tk of {
	TokenNum happy_dollar_dollar -> cont 12;
	TokenBool happy_dollar_dollar -> cont 13;
	TokenId happy_dollar_dollar -> cont 14;
	TokenSuma -> cont 15;
	TokenResta -> cont 16;
	TokenMultiplicacion -> cont 17;
	TokenDivision -> cont 18;
	TokenSumaUno -> cont 19;
	TokenRestaUno -> cont 20;
	TokenRaiz -> cont 21;
	TokenExpt -> cont 22;
	TokenMenorQue -> cont 23;
	TokenMayorQue -> cont 24;
	TokenIgual -> cont 25;
	TokenNot -> cont 26;
	TokenOr -> cont 27;
	TokenAnd -> cont 28;
	TokenPA -> cont 29;
	TokenPC -> cont 30;
	TokenLet -> cont 31;
	TokenLetStar -> cont 32;
	TokenCA -> cont 33;
	TokenCC -> cont 34;
	TokenLambda -> cont 35;
	TokenIf -> cont 36;
	TokenCond -> cont 37;
	TokenElse -> cont 38;
	TokenLetrec -> cont 39;
	_ -> happyError' ((tk:tks), [])
	}

happyError_ explist 40 tk tks = happyError' (tks, explist)
happyError_ explist _ tk tks = happyError' ((tk:tks), explist)

newtype HappyIdentity a = HappyIdentity a
happyIdentity = HappyIdentity
happyRunIdentity (HappyIdentity a) = a

instance Prelude.Functor HappyIdentity where
    fmap f (HappyIdentity a) = HappyIdentity (f a)

instance Applicative HappyIdentity where
    pure  = HappyIdentity
    (<*>) = ap
instance Prelude.Monad HappyIdentity where
    return = pure
    (HappyIdentity p) >>= q = q p

happyThen :: () => HappyIdentity a -> (a -> HappyIdentity b) -> HappyIdentity b
happyThen = (Prelude.>>=)
happyReturn :: () => a -> HappyIdentity a
happyReturn = (Prelude.return)
happyThen1 m k tks = (Prelude.>>=) m (\a -> k a tks)
happyReturn1 :: () => a -> b -> HappyIdentity a
happyReturn1 = \a tks -> (Prelude.return) a
happyError' :: () => ([(Token)], [Prelude.String]) -> HappyIdentity a
happyError' = HappyIdentity Prelude.. (\(tokens, _) -> parseError tokens)
parser tks = happyRunIdentity happySomeParser where
 happySomeParser = happyThen (happyParse action_0 tks) (\x -> case x of {HappyAbsSyn4 z -> happyReturn z; _other -> notHappyAtAll })

happySeq = happyDontSeq


parseError :: [Token] -> a
parseError x = error "Parse error"

data SASA = NumS Double
        | BooleanS Bool
        | IdS String
        | Op1S String SASA
        | Op2S String [SASA]
        | LetS String [(String,SASA)] SASA
        | FunS [String] SASA
        | AppFunS SASA [SASA]
        | IfS SASA SASA SASA
        | CondS [(SASA,SASA)] SASA
 
instance Show SASA where
  show (NumS x) = show x
  show (BooleanS True) = "#t"
  show (BooleanS False) = "#f"
  show (IdS s) = s
  show (Op1S "add1" sasa) = "(add1 " ++ show sasa ++ ")"
  show (Op1S "sub1" sasa) = "(sub1 " ++ show sasa ++ ")"
  show (Op1S "sqrt" sasa) = "(sqrt " ++ show sasa ++ ")"
  show (Op1S "not" sasa) = "(not " ++ show sasa ++ ")"
  show (Op2S "+" sasa) = "(+ " ++ showLista sasa ++ ")"
  show (Op2S "-" sasa) = "(- " ++ showLista sasa ++ ")"
  show (Op2S "*" sasa) = "(* " ++ showLista sasa ++ ")"
  show (Op2S "/" sasa) = "(/ " ++ showLista sasa ++ ")"
  show (Op2S "=" sasa) = "(= " ++ showLista sasa ++ ")"
  show (Op2S "<" sasa) = "(< " ++ showLista sasa ++ ")"
  show (Op2S ">" sasa) = "(> " ++ showLista sasa ++ ")"
  show (Op2S "or" sasa) = "(or " ++ showLista sasa ++ ")"
  show (Op2S "and" sasa) = "(and " ++ showLista sasa ++ ")"
  show (Op2S "expt" sasa) = "(expt " ++ showLista sasa ++ ")"
  show (LetS "letrec" valor cuerpo) = "(letrec (" ++ showD valor ++ ") " ++ show cuerpo ++ ")"
  show (LetS "let" valor cuerpo) = "(let (" ++ showD valor ++ ") " ++ show cuerpo ++ ")"
  show (LetS "let*" valor cuerpo) = "(let* (" ++ showD valor ++ ") " ++ show cuerpo ++ ")"

  show (FunS f sasa) = "(lambda (" ++ showVar f ++ ") " ++ show sasa ++ ")"
  show (AppFunS sasa sasa2) = "(" ++ show sasa ++ " " ++ showLista sasa2 ++ ")"
  show (IfS sasa sasa2 sasa3) = "(if " ++ show sasa ++ " " ++ show sasa2 ++ " " ++ show sasa3 ++ ")"
  show (CondS xs sasa) = "(cond (" ++ showCond xs ++ ")" ++ " (else " ++  show sasa ++ ")" ++ ")"

showLista :: [SASA] -> String
showLista [x] = show x
showLista [x,y] = show x ++ " " ++ show y
showLista (x:xs) = show x ++ " " ++ showLista xs

showD :: [(String, SASA)] -> String
showD [(s,sasa)] = "[" ++ s ++ " " ++ show sasa ++ "]"
showD ((a,b):xs) = "[" ++ a ++ " " ++ show b ++ "]" ++ " " ++showD xs

showVar :: [String] -> String
showVar [x] = x
showVar (x:xs) = x ++ " " ++ showVar xs

showCond :: [(SASA,SASA)] -> String
showCond [(sasa,sasa2)] = "[" ++ show sasa ++ " " ++ show sasa2  ++ "]"
showCond ((sasa,sasa2):xs) = "[" ++ show sasa ++ " " ++ show sasa2  ++ "] " ++ showCond xs
{-# LINE 1 "templates/GenericTemplate.hs" #-}
-- $Id: GenericTemplate.hs,v 1.26 2005/01/14 14:47:22 simonmar Exp $










































data Happy_IntList = HappyCons Prelude.Int Happy_IntList








































infixr 9 `HappyStk`
data HappyStk a = HappyStk a (HappyStk a)

-----------------------------------------------------------------------------
-- starting the parse

happyParse start_state = happyNewToken start_state notHappyAtAll notHappyAtAll

-----------------------------------------------------------------------------
-- Accepting the parse

-- If the current token is ERROR_TOK, it means we've just accepted a partial
-- parse (a %partial parser).  We must ignore the saved token on the top of
-- the stack in this case.
happyAccept (1) tk st sts (_ `HappyStk` ans `HappyStk` _) =
        happyReturn1 ans
happyAccept j tk st sts (HappyStk ans _) = 
         (happyReturn1 ans)

-----------------------------------------------------------------------------
-- Arrays only: do the next action









































indexShortOffAddr arr off = arr Happy_Data_Array.! off


{-# INLINE happyLt #-}
happyLt x y = (x Prelude.< y)






readArrayBit arr bit =
    Bits.testBit (indexShortOffAddr arr (bit `Prelude.div` 16)) (bit `Prelude.mod` 16)






-----------------------------------------------------------------------------
-- HappyState data type (not arrays)



newtype HappyState b c = HappyState
        (Prelude.Int ->                    -- token number
         Prelude.Int ->                    -- token number (yes, again)
         b ->                           -- token semantic value
         HappyState b c ->              -- current state
         [HappyState b c] ->            -- state stack
         c)



-----------------------------------------------------------------------------
-- Shifting a token

happyShift new_state (1) tk st sts stk@(x `HappyStk` _) =
     let i = (case x of { HappyErrorToken (i) -> i }) in
--     trace "shifting the error token" $
     new_state i i tk (HappyState (new_state)) ((st):(sts)) (stk)

happyShift new_state i tk st sts stk =
     happyNewToken new_state ((st):(sts)) ((HappyTerminal (tk))`HappyStk`stk)

-- happyReduce is specialised for the common cases.

happySpecReduce_0 i fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happySpecReduce_0 nt fn j tk st@((HappyState (action))) sts stk
     = action nt j tk st ((st):(sts)) (fn `HappyStk` stk)

happySpecReduce_1 i fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happySpecReduce_1 nt fn j tk _ sts@(((st@(HappyState (action))):(_))) (v1`HappyStk`stk')
     = let r = fn v1 in
       happySeq r (action nt j tk st sts (r `HappyStk` stk'))

happySpecReduce_2 i fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happySpecReduce_2 nt fn j tk _ ((_):(sts@(((st@(HappyState (action))):(_))))) (v1`HappyStk`v2`HappyStk`stk')
     = let r = fn v1 v2 in
       happySeq r (action nt j tk st sts (r `HappyStk` stk'))

happySpecReduce_3 i fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happySpecReduce_3 nt fn j tk _ ((_):(((_):(sts@(((st@(HappyState (action))):(_))))))) (v1`HappyStk`v2`HappyStk`v3`HappyStk`stk')
     = let r = fn v1 v2 v3 in
       happySeq r (action nt j tk st sts (r `HappyStk` stk'))

happyReduce k i fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happyReduce k nt fn j tk st sts stk
     = case happyDrop (k Prelude.- ((1) :: Prelude.Int)) sts of
         sts1@(((st1@(HappyState (action))):(_))) ->
                let r = fn stk in  -- it doesn't hurt to always seq here...
                happyDoSeq r (action nt j tk st1 sts1 r)

happyMonadReduce k nt fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happyMonadReduce k nt fn j tk st sts stk =
      case happyDrop k ((st):(sts)) of
        sts1@(((st1@(HappyState (action))):(_))) ->
          let drop_stk = happyDropStk k stk in
          happyThen1 (fn stk tk) (\r -> action nt j tk st1 sts1 (r `HappyStk` drop_stk))

happyMonad2Reduce k nt fn (1) tk st sts stk
     = happyFail [] (1) tk st sts stk
happyMonad2Reduce k nt fn j tk st sts stk =
      case happyDrop k ((st):(sts)) of
        sts1@(((st1@(HappyState (action))):(_))) ->
         let drop_stk = happyDropStk k stk





             _ = nt :: Prelude.Int
             new_state = action

          in
          happyThen1 (fn stk tk) (\r -> happyNewToken new_state sts1 (r `HappyStk` drop_stk))

happyDrop (0) l = l
happyDrop n ((_):(t)) = happyDrop (n Prelude.- ((1) :: Prelude.Int)) t

happyDropStk (0) l = l
happyDropStk n (x `HappyStk` xs) = happyDropStk (n Prelude.- ((1)::Prelude.Int)) xs

-----------------------------------------------------------------------------
-- Moving to a new state after a reduction









happyGoto action j tk st = action j j tk (HappyState action)


-----------------------------------------------------------------------------
-- Error recovery (ERROR_TOK is the error token)

-- parse error if we are in recovery and we fail again
happyFail explist (1) tk old_st _ stk@(x `HappyStk` _) =
     let i = (case x of { HappyErrorToken (i) -> i }) in
--      trace "failing" $ 
        happyError_ explist i tk

{-  We don't need state discarding for our restricted implementation of
    "error".  In fact, it can cause some bogus parses, so I've disabled it
    for now --SDM

-- discard a state
happyFail  ERROR_TOK tk old_st CONS(HAPPYSTATE(action),sts) 
                                                (saved_tok `HappyStk` _ `HappyStk` stk) =
--      trace ("discarding state, depth " ++ show (length stk))  $
        DO_ACTION(action,ERROR_TOK,tk,sts,(saved_tok`HappyStk`stk))
-}

-- Enter error recovery: generate an error token,
--                       save the old token and carry on.
happyFail explist i tk (HappyState (action)) sts stk =
--      trace "entering error recovery" $
        action (1) (1) tk (HappyState (action)) sts ((HappyErrorToken (i)) `HappyStk` stk)

-- Internal happy errors:

notHappyAtAll :: a
notHappyAtAll = Prelude.error "Internal Happy error\n"

-----------------------------------------------------------------------------
-- Hack to get the typechecker to accept our action functions







-----------------------------------------------------------------------------
-- Seq-ing.  If the --strict flag is given, then Happy emits 
--      happySeq = happyDoSeq
-- otherwise it emits
--      happySeq = happyDontSeq

happyDoSeq, happyDontSeq :: a -> b -> b
happyDoSeq   a b = a `Prelude.seq` b
happyDontSeq a b = b

-----------------------------------------------------------------------------
-- Don't inline any functions from the template.  GHC has a nasty habit
-- of deciding to inline happyGoto everywhere, which increases the size of
-- the generated parser quite a bit.









{-# NOINLINE happyShift #-}
{-# NOINLINE happySpecReduce_0 #-}
{-# NOINLINE happySpecReduce_1 #-}
{-# NOINLINE happySpecReduce_2 #-}
{-# NOINLINE happySpecReduce_3 #-}
{-# NOINLINE happyReduce #-}
{-# NOINLINE happyMonadReduce #-}
{-# NOINLINE happyGoto #-}
{-# NOINLINE happyFail #-}

-- end of Happy Template.
