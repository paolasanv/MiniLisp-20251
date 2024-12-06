{-# OPTIONS_GHC -w #-}
module Parser where

import Lexer

import Data.List
import qualified Data.Array as Happy_Data_Array
import qualified Data.Bits as Bits
import Control.Applicative(Applicative(..))
import Control.Monad (ap)

-- parser produced by Happy Version 1.20.1.1

data HappyAbsSyn t4 t5 t6 t7 t8 t9 t10 t11 t12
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
	| HappyAbsSyn12 t12

happyExpList :: Happy_Data_Array.Array Prelude.Int Prelude.Int
happyExpList = Happy_Data_Array.listArray (0,188) ([61440,32769,0,0,16,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,61440,65535,65254,127,496,128,0,61440,32769,0,0,496,128,0,0,32768,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,128,0,61440,32769,0,0,0,128,0,0,0,0,0,128,0,0,61440,32769,0,0,496,128,0,61440,32769,0,0,496,128,0,61440,32769,0,0,496,128,0,61440,32769,0,0,496,128,0,61440,32769,0,0,496,128,0,61440,32769,0,0,496,128,0,61440,32769,0,0,496,128,0,61440,32769,0,0,0,256,0,61440,32769,0,0,0,256,0,0,0,1,0,0,256,0,0,0,1,0,0,256,0,0,0,1,0,496,128,0,0,0,1,0,0,256,0,32768,0,0,0,0,2048,0,61440,32769,0,0,64,0,0,0,0,8,0,0,256,0,0,0,1,0,0,256,0,0,0,0,0,0,0,0,0,0,0,0,0,256,0,16384,0,0,0,0,256,0,16384,0,0,0,496,128,0,0,0,1,0,496,128,0,0,0,0,0,0,0,0,0,0,0,0,0,256,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,0,0,256,0,0,0,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,496,128,0,0,32768,0,0,0,256,0,0,0,0,0,496,128,0,61440,32769,0,0,496,128,0,0,0,1,0,0,4096,0,0,0,1,0,0,0,0,0,0,256,0,0,4096,0,0,0,8,0,496,128,0,0,0,0,0,0,2048,0,0,0,0,0,0,0,0,0,0,1,0,0,0,0,0,0,1,0,0,0,0,0
	])

{-# NOINLINE happyExpListPerState #-}
happyExpListPerState st =
    token_strs_expected
  where token_strs = ["error","%dummy","%start_parser","SASA","OP1","OP2","args","LET","defs","encabezado","condiciones","caracteres","num","bool","id","char","null","'+'","'-'","'*'","'/'","add1","sub1","sqrt","expt","'<'","'>'","'='","not","or","and","'('","')'","let","letStar","'['","']'","lambda","if","cond","else","letrec","string","list","cons","length","head","tail","append","reverse","strAppend","list2str","stringref","map","filter","%eof"]
        bit_start = st Prelude.* 56
        bit_end = (st Prelude.+ 1) Prelude.* 56
        read_bit = readArrayBit happyExpList
        bits = Prelude.map read_bit [bit_start..bit_end Prelude.- 1]
        bits_indexed = Prelude.zip bits [0..55]
        token_strs_expected = Prelude.concatMap f bits_indexed
        f (Prelude.False, _) = []
        f (Prelude.True, nr) = [token_strs Prelude.!! nr]

action_0 (13) = happyShift action_2
action_0 (14) = happyShift action_4
action_0 (15) = happyShift action_5
action_0 (16) = happyShift action_6
action_0 (17) = happyShift action_7
action_0 (32) = happyShift action_8
action_0 (4) = happyGoto action_3
action_0 _ = happyFail (happyExpListPerState 0)

action_1 (13) = happyShift action_2
action_1 _ = happyFail (happyExpListPerState 1)

action_2 _ = happyReduce_1

action_3 (56) = happyAccept
action_3 _ = happyFail (happyExpListPerState 3)

action_4 _ = happyReduce_2

action_5 _ = happyReduce_3

action_6 _ = happyReduce_4

action_7 _ = happyReduce_5

action_8 (13) = happyShift action_2
action_8 (14) = happyShift action_4
action_8 (15) = happyShift action_5
action_8 (16) = happyShift action_6
action_8 (17) = happyShift action_7
action_8 (18) = happyShift action_13
action_8 (19) = happyShift action_14
action_8 (20) = happyShift action_15
action_8 (21) = happyShift action_16
action_8 (22) = happyShift action_17
action_8 (23) = happyShift action_18
action_8 (24) = happyShift action_19
action_8 (25) = happyShift action_20
action_8 (26) = happyShift action_21
action_8 (27) = happyShift action_22
action_8 (28) = happyShift action_23
action_8 (29) = happyShift action_24
action_8 (30) = happyShift action_25
action_8 (31) = happyShift action_26
action_8 (32) = happyShift action_8
action_8 (34) = happyShift action_27
action_8 (35) = happyShift action_28
action_8 (38) = happyShift action_29
action_8 (39) = happyShift action_30
action_8 (40) = happyShift action_31
action_8 (42) = happyShift action_32
action_8 (43) = happyShift action_33
action_8 (44) = happyShift action_34
action_8 (45) = happyShift action_35
action_8 (46) = happyShift action_36
action_8 (47) = happyShift action_37
action_8 (48) = happyShift action_38
action_8 (49) = happyShift action_39
action_8 (50) = happyShift action_40
action_8 (51) = happyShift action_41
action_8 (52) = happyShift action_42
action_8 (53) = happyShift action_43
action_8 (54) = happyShift action_44
action_8 (55) = happyShift action_45
action_8 (4) = happyGoto action_9
action_8 (5) = happyGoto action_10
action_8 (6) = happyGoto action_11
action_8 (8) = happyGoto action_12
action_8 _ = happyFail (happyExpListPerState 8)

action_9 (13) = happyShift action_2
action_9 (14) = happyShift action_4
action_9 (15) = happyShift action_5
action_9 (16) = happyShift action_6
action_9 (17) = happyShift action_7
action_9 (32) = happyShift action_8
action_9 (4) = happyGoto action_50
action_9 (7) = happyGoto action_67
action_9 _ = happyFail (happyExpListPerState 9)

action_10 (13) = happyShift action_2
action_10 (14) = happyShift action_4
action_10 (15) = happyShift action_5
action_10 (16) = happyShift action_6
action_10 (17) = happyShift action_7
action_10 (32) = happyShift action_8
action_10 (4) = happyGoto action_66
action_10 _ = happyFail (happyExpListPerState 10)

action_11 (13) = happyShift action_2
action_11 (14) = happyShift action_4
action_11 (15) = happyShift action_5
action_11 (16) = happyShift action_6
action_11 (17) = happyShift action_7
action_11 (32) = happyShift action_8
action_11 (4) = happyGoto action_50
action_11 (7) = happyGoto action_65
action_11 _ = happyFail (happyExpListPerState 11)

action_12 (32) = happyShift action_64
action_12 _ = happyFail (happyExpListPerState 12)

action_13 _ = happyReduce_30

action_14 _ = happyReduce_31

action_15 _ = happyReduce_32

action_16 _ = happyReduce_33

action_17 _ = happyReduce_26

action_18 _ = happyReduce_27

action_19 _ = happyReduce_28

action_20 _ = happyReduce_39

action_21 _ = happyReduce_34

action_22 _ = happyReduce_35

action_23 _ = happyReduce_36

action_24 _ = happyReduce_29

action_25 _ = happyReduce_37

action_26 _ = happyReduce_38

action_27 _ = happyReduce_42

action_28 _ = happyReduce_43

action_29 (32) = happyShift action_63
action_29 _ = happyFail (happyExpListPerState 29)

action_30 (13) = happyShift action_2
action_30 (14) = happyShift action_4
action_30 (15) = happyShift action_5
action_30 (16) = happyShift action_6
action_30 (17) = happyShift action_7
action_30 (32) = happyShift action_8
action_30 (4) = happyGoto action_62
action_30 _ = happyFail (happyExpListPerState 30)

action_31 (32) = happyShift action_61
action_31 _ = happyFail (happyExpListPerState 31)

action_32 _ = happyReduce_44

action_33 (16) = happyShift action_60
action_33 (12) = happyGoto action_59
action_33 _ = happyFail (happyExpListPerState 33)

action_34 (13) = happyShift action_2
action_34 (14) = happyShift action_4
action_34 (15) = happyShift action_5
action_34 (16) = happyShift action_6
action_34 (17) = happyShift action_7
action_34 (32) = happyShift action_8
action_34 (4) = happyGoto action_50
action_34 (7) = happyGoto action_58
action_34 _ = happyFail (happyExpListPerState 34)

action_35 (13) = happyShift action_2
action_35 (14) = happyShift action_4
action_35 (15) = happyShift action_5
action_35 (16) = happyShift action_6
action_35 (17) = happyShift action_7
action_35 (32) = happyShift action_8
action_35 (4) = happyGoto action_57
action_35 _ = happyFail (happyExpListPerState 35)

action_36 (13) = happyShift action_2
action_36 (14) = happyShift action_4
action_36 (15) = happyShift action_5
action_36 (16) = happyShift action_6
action_36 (17) = happyShift action_7
action_36 (32) = happyShift action_8
action_36 (4) = happyGoto action_56
action_36 _ = happyFail (happyExpListPerState 36)

action_37 (13) = happyShift action_2
action_37 (14) = happyShift action_4
action_37 (15) = happyShift action_5
action_37 (16) = happyShift action_6
action_37 (17) = happyShift action_7
action_37 (32) = happyShift action_8
action_37 (4) = happyGoto action_55
action_37 _ = happyFail (happyExpListPerState 37)

action_38 (13) = happyShift action_2
action_38 (14) = happyShift action_4
action_38 (15) = happyShift action_5
action_38 (16) = happyShift action_6
action_38 (17) = happyShift action_7
action_38 (32) = happyShift action_8
action_38 (4) = happyGoto action_54
action_38 _ = happyFail (happyExpListPerState 38)

action_39 (13) = happyShift action_2
action_39 (14) = happyShift action_4
action_39 (15) = happyShift action_5
action_39 (16) = happyShift action_6
action_39 (17) = happyShift action_7
action_39 (32) = happyShift action_8
action_39 (4) = happyGoto action_50
action_39 (7) = happyGoto action_53
action_39 _ = happyFail (happyExpListPerState 39)

action_40 (13) = happyShift action_2
action_40 (14) = happyShift action_4
action_40 (15) = happyShift action_5
action_40 (16) = happyShift action_6
action_40 (17) = happyShift action_7
action_40 (32) = happyShift action_8
action_40 (4) = happyGoto action_52
action_40 _ = happyFail (happyExpListPerState 40)

action_41 (13) = happyShift action_2
action_41 (14) = happyShift action_4
action_41 (15) = happyShift action_5
action_41 (16) = happyShift action_6
action_41 (17) = happyShift action_7
action_41 (32) = happyShift action_8
action_41 (4) = happyGoto action_50
action_41 (7) = happyGoto action_51
action_41 _ = happyFail (happyExpListPerState 41)

action_42 (13) = happyShift action_2
action_42 (14) = happyShift action_4
action_42 (15) = happyShift action_5
action_42 (16) = happyShift action_6
action_42 (17) = happyShift action_7
action_42 (32) = happyShift action_8
action_42 (4) = happyGoto action_49
action_42 _ = happyFail (happyExpListPerState 42)

action_43 (13) = happyShift action_2
action_43 (14) = happyShift action_4
action_43 (15) = happyShift action_5
action_43 (16) = happyShift action_6
action_43 (17) = happyShift action_7
action_43 (32) = happyShift action_8
action_43 (4) = happyGoto action_48
action_43 _ = happyFail (happyExpListPerState 43)

action_44 (13) = happyShift action_2
action_44 (14) = happyShift action_4
action_44 (15) = happyShift action_5
action_44 (16) = happyShift action_6
action_44 (17) = happyShift action_7
action_44 (32) = happyShift action_8
action_44 (4) = happyGoto action_47
action_44 _ = happyFail (happyExpListPerState 44)

action_45 (13) = happyShift action_2
action_45 (14) = happyShift action_4
action_45 (15) = happyShift action_5
action_45 (16) = happyShift action_6
action_45 (17) = happyShift action_7
action_45 (32) = happyShift action_8
action_45 (4) = happyGoto action_46
action_45 _ = happyFail (happyExpListPerState 45)

action_46 (13) = happyShift action_2
action_46 (14) = happyShift action_4
action_46 (15) = happyShift action_5
action_46 (16) = happyShift action_6
action_46 (17) = happyShift action_7
action_46 (32) = happyShift action_8
action_46 (4) = happyGoto action_92
action_46 _ = happyFail (happyExpListPerState 46)

action_47 (13) = happyShift action_2
action_47 (14) = happyShift action_4
action_47 (15) = happyShift action_5
action_47 (16) = happyShift action_6
action_47 (17) = happyShift action_7
action_47 (32) = happyShift action_8
action_47 (4) = happyGoto action_91
action_47 _ = happyFail (happyExpListPerState 47)

action_48 (13) = happyShift action_2
action_48 (14) = happyShift action_4
action_48 (15) = happyShift action_5
action_48 (16) = happyShift action_6
action_48 (17) = happyShift action_7
action_48 (32) = happyShift action_8
action_48 (4) = happyGoto action_90
action_48 _ = happyFail (happyExpListPerState 48)

action_49 (33) = happyShift action_89
action_49 _ = happyFail (happyExpListPerState 49)

action_50 (13) = happyShift action_2
action_50 (14) = happyShift action_4
action_50 (15) = happyShift action_5
action_50 (16) = happyShift action_6
action_50 (17) = happyShift action_7
action_50 (32) = happyShift action_8
action_50 (4) = happyGoto action_50
action_50 (7) = happyGoto action_88
action_50 _ = happyReduce_40

action_51 (33) = happyShift action_87
action_51 _ = happyFail (happyExpListPerState 51)

action_52 (33) = happyShift action_86
action_52 _ = happyFail (happyExpListPerState 52)

action_53 (33) = happyShift action_85
action_53 _ = happyFail (happyExpListPerState 53)

action_54 (33) = happyShift action_84
action_54 _ = happyFail (happyExpListPerState 54)

action_55 (33) = happyShift action_83
action_55 _ = happyFail (happyExpListPerState 55)

action_56 (33) = happyShift action_82
action_56 _ = happyFail (happyExpListPerState 56)

action_57 (13) = happyShift action_2
action_57 (14) = happyShift action_4
action_57 (15) = happyShift action_5
action_57 (16) = happyShift action_6
action_57 (17) = happyShift action_7
action_57 (32) = happyShift action_8
action_57 (4) = happyGoto action_81
action_57 _ = happyFail (happyExpListPerState 57)

action_58 (33) = happyShift action_80
action_58 _ = happyFail (happyExpListPerState 58)

action_59 (33) = happyShift action_79
action_59 _ = happyFail (happyExpListPerState 59)

action_60 (16) = happyShift action_60
action_60 (12) = happyGoto action_78
action_60 _ = happyReduce_51

action_61 (36) = happyShift action_77
action_61 (11) = happyGoto action_76
action_61 _ = happyFail (happyExpListPerState 61)

action_62 (13) = happyShift action_2
action_62 (14) = happyShift action_4
action_62 (15) = happyShift action_5
action_62 (16) = happyShift action_6
action_62 (17) = happyShift action_7
action_62 (32) = happyShift action_8
action_62 (4) = happyGoto action_75
action_62 _ = happyFail (happyExpListPerState 62)

action_63 (15) = happyShift action_74
action_63 (10) = happyGoto action_73
action_63 _ = happyFail (happyExpListPerState 63)

action_64 (36) = happyShift action_72
action_64 (9) = happyGoto action_71
action_64 _ = happyFail (happyExpListPerState 64)

action_65 (33) = happyShift action_70
action_65 _ = happyFail (happyExpListPerState 65)

action_66 (33) = happyShift action_69
action_66 _ = happyFail (happyExpListPerState 66)

action_67 (33) = happyShift action_68
action_67 _ = happyFail (happyExpListPerState 67)

action_68 _ = happyReduce_10

action_69 _ = happyReduce_6

action_70 _ = happyReduce_7

action_71 (33) = happyShift action_103
action_71 _ = happyFail (happyExpListPerState 71)

action_72 (15) = happyShift action_102
action_72 _ = happyFail (happyExpListPerState 72)

action_73 (33) = happyShift action_101
action_73 _ = happyFail (happyExpListPerState 73)

action_74 (15) = happyShift action_74
action_74 (10) = happyGoto action_100
action_74 _ = happyReduce_47

action_75 (13) = happyShift action_2
action_75 (14) = happyShift action_4
action_75 (15) = happyShift action_5
action_75 (16) = happyShift action_6
action_75 (17) = happyShift action_7
action_75 (32) = happyShift action_8
action_75 (4) = happyGoto action_99
action_75 _ = happyFail (happyExpListPerState 75)

action_76 (33) = happyShift action_98
action_76 _ = happyFail (happyExpListPerState 76)

action_77 (13) = happyShift action_2
action_77 (14) = happyShift action_4
action_77 (15) = happyShift action_5
action_77 (16) = happyShift action_6
action_77 (17) = happyShift action_7
action_77 (32) = happyShift action_8
action_77 (4) = happyGoto action_97
action_77 _ = happyFail (happyExpListPerState 77)

action_78 _ = happyReduce_52

action_79 _ = happyReduce_13

action_80 _ = happyReduce_14

action_81 (33) = happyShift action_96
action_81 _ = happyFail (happyExpListPerState 81)

action_82 _ = happyReduce_16

action_83 _ = happyReduce_17

action_84 _ = happyReduce_18

action_85 _ = happyReduce_19

action_86 _ = happyReduce_20

action_87 _ = happyReduce_21

action_88 _ = happyReduce_41

action_89 _ = happyReduce_22

action_90 (33) = happyShift action_95
action_90 _ = happyFail (happyExpListPerState 90)

action_91 (33) = happyShift action_94
action_91 _ = happyFail (happyExpListPerState 91)

action_92 (33) = happyShift action_93
action_92 _ = happyFail (happyExpListPerState 92)

action_93 _ = happyReduce_25

action_94 _ = happyReduce_24

action_95 _ = happyReduce_23

action_96 _ = happyReduce_15

action_97 (13) = happyShift action_2
action_97 (14) = happyShift action_4
action_97 (15) = happyShift action_5
action_97 (16) = happyShift action_6
action_97 (17) = happyShift action_7
action_97 (32) = happyShift action_8
action_97 (4) = happyGoto action_109
action_97 _ = happyFail (happyExpListPerState 97)

action_98 (32) = happyShift action_108
action_98 _ = happyFail (happyExpListPerState 98)

action_99 (33) = happyShift action_107
action_99 _ = happyFail (happyExpListPerState 99)

action_100 _ = happyReduce_48

action_101 (13) = happyShift action_2
action_101 (14) = happyShift action_4
action_101 (15) = happyShift action_5
action_101 (16) = happyShift action_6
action_101 (17) = happyShift action_7
action_101 (32) = happyShift action_8
action_101 (4) = happyGoto action_106
action_101 _ = happyFail (happyExpListPerState 101)

action_102 (13) = happyShift action_2
action_102 (14) = happyShift action_4
action_102 (15) = happyShift action_5
action_102 (16) = happyShift action_6
action_102 (17) = happyShift action_7
action_102 (32) = happyShift action_8
action_102 (4) = happyGoto action_105
action_102 _ = happyFail (happyExpListPerState 102)

action_103 (13) = happyShift action_2
action_103 (14) = happyShift action_4
action_103 (15) = happyShift action_5
action_103 (16) = happyShift action_6
action_103 (17) = happyShift action_7
action_103 (32) = happyShift action_8
action_103 (4) = happyGoto action_104
action_103 _ = happyFail (happyExpListPerState 103)

action_104 (33) = happyShift action_114
action_104 _ = happyFail (happyExpListPerState 104)

action_105 (37) = happyShift action_113
action_105 _ = happyFail (happyExpListPerState 105)

action_106 (33) = happyShift action_112
action_106 _ = happyFail (happyExpListPerState 106)

action_107 _ = happyReduce_11

action_108 (41) = happyShift action_111
action_108 _ = happyFail (happyExpListPerState 108)

action_109 (37) = happyShift action_110
action_109 _ = happyFail (happyExpListPerState 109)

action_110 (36) = happyShift action_77
action_110 (11) = happyGoto action_117
action_110 _ = happyReduce_49

action_111 (13) = happyShift action_2
action_111 (14) = happyShift action_4
action_111 (15) = happyShift action_5
action_111 (16) = happyShift action_6
action_111 (17) = happyShift action_7
action_111 (32) = happyShift action_8
action_111 (4) = happyGoto action_116
action_111 _ = happyFail (happyExpListPerState 111)

action_112 _ = happyReduce_9

action_113 (36) = happyShift action_72
action_113 (9) = happyGoto action_115
action_113 _ = happyReduce_45

action_114 _ = happyReduce_8

action_115 _ = happyReduce_46

action_116 (33) = happyShift action_118
action_116 _ = happyFail (happyExpListPerState 116)

action_117 _ = happyReduce_50

action_118 (33) = happyShift action_119
action_118 _ = happyFail (happyExpListPerState 118)

action_119 _ = happyReduce_12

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

happyReduce_4 = happySpecReduce_1  4 happyReduction_4
happyReduction_4 (HappyTerminal (TokenChar happy_var_1))
	 =  HappyAbsSyn4
		 (CharS happy_var_1
	)
happyReduction_4 _  = notHappyAtAll 

happyReduce_5 = happySpecReduce_1  4 happyReduction_5
happyReduction_5 _
	 =  HappyAbsSyn4
		 (NullS
	)

happyReduce_6 = happyReduce 4 4 happyReduction_6
happyReduction_6 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyAbsSyn5  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (Op1S happy_var_2 happy_var_3
	) `HappyStk` happyRest

happyReduce_7 = happyReduce 4 4 happyReduction_7
happyReduction_7 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	(HappyAbsSyn6  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (Op2S happy_var_2 happy_var_3
	) `HappyStk` happyRest

happyReduce_8 = happyReduce 7 4 happyReduction_8
happyReduction_8 (_ `HappyStk`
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

happyReduce_9 = happyReduce 7 4 happyReduction_9
happyReduction_9 (_ `HappyStk`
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

happyReduce_10 = happyReduce 4 4 happyReduction_10
happyReduction_10 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	(HappyAbsSyn4  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (AppFunS happy_var_2 happy_var_3
	) `HappyStk` happyRest

happyReduce_11 = happyReduce 6 4 happyReduction_11
happyReduction_11 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_5) `HappyStk`
	(HappyAbsSyn4  happy_var_4) `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (IfS happy_var_3 happy_var_4 happy_var_5
	) `HappyStk` happyRest

happyReduce_12 = happyReduce 10 4 happyReduction_12
happyReduction_12 (_ `HappyStk`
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

happyReduce_13 = happyReduce 4 4 happyReduction_13
happyReduction_13 (_ `HappyStk`
	(HappyAbsSyn12  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (StringS happy_var_3
	) `HappyStk` happyRest

happyReduce_14 = happyReduce 4 4 happyReduction_14
happyReduction_14 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (ListS happy_var_3
	) `HappyStk` happyRest

happyReduce_15 = happyReduce 5 4 happyReduction_15
happyReduction_15 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_4) `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (ConsS happy_var_3 happy_var_4
	) `HappyStk` happyRest

happyReduce_16 = happyReduce 4 4 happyReduction_16
happyReduction_16 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (LengthS happy_var_3
	) `HappyStk` happyRest

happyReduce_17 = happyReduce 4 4 happyReduction_17
happyReduction_17 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (HeadS happy_var_3
	) `HappyStk` happyRest

happyReduce_18 = happyReduce 4 4 happyReduction_18
happyReduction_18 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (TailS happy_var_3
	) `HappyStk` happyRest

happyReduce_19 = happyReduce 4 4 happyReduction_19
happyReduction_19 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (ListAppendS happy_var_3
	) `HappyStk` happyRest

happyReduce_20 = happyReduce 4 4 happyReduction_20
happyReduction_20 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (ReverseS happy_var_3
	) `HappyStk` happyRest

happyReduce_21 = happyReduce 4 4 happyReduction_21
happyReduction_21 (_ `HappyStk`
	(HappyAbsSyn7  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (StrAppendS happy_var_3
	) `HappyStk` happyRest

happyReduce_22 = happyReduce 4 4 happyReduction_22
happyReduction_22 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (List2StrS happy_var_3
	) `HappyStk` happyRest

happyReduce_23 = happyReduce 5 4 happyReduction_23
happyReduction_23 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_4) `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (StringRefS happy_var_3 happy_var_4
	) `HappyStk` happyRest

happyReduce_24 = happyReduce 5 4 happyReduction_24
happyReduction_24 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_4) `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (MapS happy_var_3 happy_var_4
	) `HappyStk` happyRest

happyReduce_25 = happyReduce 5 4 happyReduction_25
happyReduction_25 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_4) `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	_ `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn4
		 (FilterS happy_var_3 happy_var_4
	) `HappyStk` happyRest

happyReduce_26 = happySpecReduce_1  5 happyReduction_26
happyReduction_26 _
	 =  HappyAbsSyn5
		 ("add1"
	)

happyReduce_27 = happySpecReduce_1  5 happyReduction_27
happyReduction_27 _
	 =  HappyAbsSyn5
		 ("sub1"
	)

happyReduce_28 = happySpecReduce_1  5 happyReduction_28
happyReduction_28 _
	 =  HappyAbsSyn5
		 ("sqrt"
	)

happyReduce_29 = happySpecReduce_1  5 happyReduction_29
happyReduction_29 _
	 =  HappyAbsSyn5
		 ("not"
	)

happyReduce_30 = happySpecReduce_1  6 happyReduction_30
happyReduction_30 _
	 =  HappyAbsSyn6
		 ("+"
	)

happyReduce_31 = happySpecReduce_1  6 happyReduction_31
happyReduction_31 _
	 =  HappyAbsSyn6
		 ("-"
	)

happyReduce_32 = happySpecReduce_1  6 happyReduction_32
happyReduction_32 _
	 =  HappyAbsSyn6
		 ("*"
	)

happyReduce_33 = happySpecReduce_1  6 happyReduction_33
happyReduction_33 _
	 =  HappyAbsSyn6
		 ("/"
	)

happyReduce_34 = happySpecReduce_1  6 happyReduction_34
happyReduction_34 _
	 =  HappyAbsSyn6
		 ("<"
	)

happyReduce_35 = happySpecReduce_1  6 happyReduction_35
happyReduction_35 _
	 =  HappyAbsSyn6
		 (">"
	)

happyReduce_36 = happySpecReduce_1  6 happyReduction_36
happyReduction_36 _
	 =  HappyAbsSyn6
		 ("="
	)

happyReduce_37 = happySpecReduce_1  6 happyReduction_37
happyReduction_37 _
	 =  HappyAbsSyn6
		 ("or"
	)

happyReduce_38 = happySpecReduce_1  6 happyReduction_38
happyReduction_38 _
	 =  HappyAbsSyn6
		 ("and"
	)

happyReduce_39 = happySpecReduce_1  6 happyReduction_39
happyReduction_39 _
	 =  HappyAbsSyn6
		 ("expt"
	)

happyReduce_40 = happySpecReduce_1  7 happyReduction_40
happyReduction_40 (HappyAbsSyn4  happy_var_1)
	 =  HappyAbsSyn7
		 ([happy_var_1]
	)
happyReduction_40 _  = notHappyAtAll 

happyReduce_41 = happySpecReduce_2  7 happyReduction_41
happyReduction_41 (HappyAbsSyn7  happy_var_2)
	(HappyAbsSyn4  happy_var_1)
	 =  HappyAbsSyn7
		 (happy_var_1:happy_var_2
	)
happyReduction_41 _ _  = notHappyAtAll 

happyReduce_42 = happySpecReduce_1  8 happyReduction_42
happyReduction_42 _
	 =  HappyAbsSyn8
		 ("let"
	)

happyReduce_43 = happySpecReduce_1  8 happyReduction_43
happyReduction_43 _
	 =  HappyAbsSyn8
		 ("let*"
	)

happyReduce_44 = happySpecReduce_1  8 happyReduction_44
happyReduction_44 _
	 =  HappyAbsSyn8
		 ("letrec"
	)

happyReduce_45 = happyReduce 4 9 happyReduction_45
happyReduction_45 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyTerminal (TokenId happy_var_2)) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn9
		 ([(happy_var_2,happy_var_3)]
	) `HappyStk` happyRest

happyReduce_46 = happyReduce 5 9 happyReduction_46
happyReduction_46 ((HappyAbsSyn9  happy_var_5) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyTerminal (TokenId happy_var_2)) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn9
		 ((happy_var_2,happy_var_3) : happy_var_5
	) `HappyStk` happyRest

happyReduce_47 = happySpecReduce_1  10 happyReduction_47
happyReduction_47 (HappyTerminal (TokenId happy_var_1))
	 =  HappyAbsSyn10
		 ([happy_var_1]
	)
happyReduction_47 _  = notHappyAtAll 

happyReduce_48 = happySpecReduce_2  10 happyReduction_48
happyReduction_48 (HappyAbsSyn10  happy_var_2)
	(HappyTerminal (TokenId happy_var_1))
	 =  HappyAbsSyn10
		 (happy_var_1:happy_var_2
	)
happyReduction_48 _ _  = notHappyAtAll 

happyReduce_49 = happyReduce 4 11 happyReduction_49
happyReduction_49 (_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyAbsSyn4  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn11
		 ([(happy_var_2, happy_var_3)]
	) `HappyStk` happyRest

happyReduce_50 = happyReduce 5 11 happyReduction_50
happyReduction_50 ((HappyAbsSyn11  happy_var_5) `HappyStk`
	_ `HappyStk`
	(HappyAbsSyn4  happy_var_3) `HappyStk`
	(HappyAbsSyn4  happy_var_2) `HappyStk`
	_ `HappyStk`
	happyRest)
	 = HappyAbsSyn11
		 ((happy_var_2,happy_var_3): happy_var_5
	) `HappyStk` happyRest

happyReduce_51 = happySpecReduce_1  12 happyReduction_51
happyReduction_51 (HappyTerminal (TokenChar happy_var_1))
	 =  HappyAbsSyn12
		 ([happy_var_1]
	)
happyReduction_51 _  = notHappyAtAll 

happyReduce_52 = happySpecReduce_2  12 happyReduction_52
happyReduction_52 (HappyAbsSyn12  happy_var_2)
	(HappyTerminal (TokenChar happy_var_1))
	 =  HappyAbsSyn12
		 (happy_var_1:happy_var_2
	)
happyReduction_52 _ _  = notHappyAtAll 

happyNewToken action sts stk [] =
	action 56 56 notHappyAtAll (HappyState action) sts stk []

happyNewToken action sts stk (tk:tks) =
	let cont i = action i i tk (HappyState action) sts stk tks in
	case tk of {
	TokenNum happy_dollar_dollar -> cont 13;
	TokenBool happy_dollar_dollar -> cont 14;
	TokenId happy_dollar_dollar -> cont 15;
	TokenChar happy_dollar_dollar -> cont 16;
	TokenListNull -> cont 17;
	TokenSuma -> cont 18;
	TokenResta -> cont 19;
	TokenMultiplicacion -> cont 20;
	TokenDivision -> cont 21;
	TokenSumaUno -> cont 22;
	TokenRestaUno -> cont 23;
	TokenRaiz -> cont 24;
	TokenExpt -> cont 25;
	TokenMenorQue -> cont 26;
	TokenMayorQue -> cont 27;
	TokenIgual -> cont 28;
	TokenNot -> cont 29;
	TokenOr -> cont 30;
	TokenAnd -> cont 31;
	TokenPA -> cont 32;
	TokenPC -> cont 33;
	TokenLet -> cont 34;
	TokenLetStar -> cont 35;
	TokenCA -> cont 36;
	TokenCC -> cont 37;
	TokenLambda -> cont 38;
	TokenIf -> cont 39;
	TokenCond -> cont 40;
	TokenElse -> cont 41;
	TokenLetrec -> cont 42;
	TokenString -> cont 43;
	TokenList -> cont 44;
	TokenCons -> cont 45;
	TokenListLength -> cont 46;
	TokenHead -> cont 47;
	TokenTail -> cont 48;
	TokenListAppend -> cont 49;
	TokenReverse -> cont 50;
	TokenStrAppend -> cont 51;
	TokenList2Str -> cont 52;
	TokenStrRef -> cont 53;
	TokenMap -> cont 54;
	TokenFilter -> cont 55;
	_ -> happyError' ((tk:tks), [])
	}

happyError_ explist 56 tk tks = happyError' (tks, explist)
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
        | CharS Char
        | StringS String
        | NullS
        | Op1S String SASA
        | Op2S String [SASA]
        | LetS String [(String,SASA)] SASA
        | FunS [String] SASA
        | AppFunS SASA [SASA]
        | IfS SASA SASA SASA
        | CondS [(SASA,SASA)] SASA
        | StrAppendS [SASA]
        | StringRefS SASA SASA
        | ListS [SASA]
        | ConsS SASA SASA
        | LengthS SASA
        | HeadS SASA
        | TailS SASA
        | ListAppendS [SASA]
        | ReverseS SASA
        | List2StrS SASA
        | MapS SASA SASA
        | FilterS SASA SASA
        deriving (Show,Eq)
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
