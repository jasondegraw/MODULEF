      SUBROUTINE POLIC2(IAC,SEG,MAT)
      INTEGER IAC
      EXTERNAL SEG
      REAL MAT(4,4)
C
C
C*******************************************************************
C
      INTEGER IV,IX1,IY1,IX2,IY2,ICO,DEBCAR,K
      REAL P1(3),P2(3),PC(3)
      INTEGER C(163)
      INTEGER ID(128)
C
C*******************************************************************
C
C     ***** EACH WORD IN THE C TABLE CONTAINS A 15 BIT INTEGER.
C     ***** THIS INTEGER REPRESENTS THE COORDINATES AND INSTRUCTIONS
C     ***** FOR TWO CS. IN THE CODED FORM, THIS APPEARS AS 4
C     ***** DIGITS AND TWO LETTERS CORRESPONDING TO X1, Y1, X2, Y2,
C     ***** OP1, AND OP2 (POST-FIX NOTATION). FOR EXAMPLE, 4003DM
C     ***** MEANS DRAW TO 4,0 THEN MOVE TO 0,3. AN E CODE MEANS
C     ***** END-OF-CHARACTER AND IMPLIES A DRAW TO THAT LOCATION.
C     ***** THE C WORDS ARE ACTUALLY PACKED AS FOLLOWS:
C     *****    BITS 01-03   Y2
C     *****    BITS 04-06   X2
C     *****    BITS 07-09   Y1
C     *****    BITS 10-12   X1
C     *****    BITS 13-15   OP CODE
C
C     ***** THE OP CODE IS A SINGLE DIGIT REPRESENTING THE TWO
C     ***** OPERATIONS AS FOLLOWS:
C     *****    MD = 0 = MOVE AND DRAW
C     *****    DM = 1 = DRAW AND MOVE
C     *****    DD = 2 = DRAW AND DRAW
C     *****    DE = 3 = DRAW, DRAW AND STOP
C     *****    ME = 4 = MOVE, DRAW AND STOP
C     *****    EE = 5 = DRAW AND STOP
C     *****    EM = 6 = MOVE AND STOP
C
C     ***** UPPER CASE A  ( 7 POINTS)
C     ***** 0617DD 3746DD 4003DM 4300EE
C
      DATA C (  1) /  8591/
      DATA C (  2) / 10214/
      DATA C (  3) /  6147/
      DATA C (  4) / 22720/
C
C     ***** UPPER CASE B  (11 POINTS)
C     ***** 0737DD 4645DD 3404DD 3443MD 4130DD 0000EE
C
      DATA C (  5) /  8671/
      DATA C (  6) / 10661/
      DATA C (  7) /  9988/
      DATA C (  8) /  1827/
      DATA C (  9) / 10328/
      DATA C ( 10) / 20480/
C
C     ***** UPPER CASE C   ( 8 POINTS)
C     ***** 4637MD 1706DD 0110DD 3041DE
C
      DATA C ( 11) /  2463/
      DATA C ( 12) /  9158/
      DATA C ( 13) /  8264/
      DATA C ( 14) / 13857/
C
C     ***** UPPER CASE D   ( 6 POINTS)
C     ***** 0737DD 4641DD 3000DE
C
      DATA C ( 15) /  8671/
      DATA C ( 16) / 10657/
      DATA C ( 17) / 13824/
C
C     ***** UPPER CASE E   ( 6 POINTS)
C     ***** 0747DD 0434MD 0040ME
C
      DATA C ( 18) /  8679/
      DATA C ( 19) /   284/
      DATA C ( 20) / 16416/
C
C     ***** UPPER CASE F   ( 4 POINTS)
C     ***** 0747DD 0434ME
C
      DATA C ( 21) /  8679/
      DATA C ( 22) / 16668/
C
C     ***** UPPER CASE G   (10 POINTS)
C     ***** 4637MD 1706DD 0110DD 3041DD 4323DE
C
      DATA C ( 23) /  2463/
      DATA C ( 24) /  9158/
      DATA C ( 25) /  8264/
      DATA C ( 26) /  9761/
      DATA C ( 27) / 14547/
C
C     ***** UPPER CASE H  ( 5 POINTS)
C     ***** 0703DM 4347DM 4000EE
C
      DATA C ( 28) /  4547/
      DATA C ( 29) / 6375/
      DATA C ( 30) / 22528/
C
C     ***** UPPER CASE I  ( 6 POINTS)
C     ***** 0747MD 2720MD 0040ME
C
      DATA C ( 31) /   487/
      DATA C ( 32) /  1488/
      DATA C ( 33) / 16416/
C
C     ***** UPPER CASE J   ( 6 POINTS)
C     ***** 0201MD 1030DD 4147DE
C
      DATA C ( 34) /   129/
      DATA C ( 35) /  8728/
      DATA C ( 36) / 14439/
C
C     ***** UPPER CASE K   ( 5 POINTS)
C     ***** 0703DM 4714DM 4000EE
C
      DATA C ( 37) /  4547/
      DATA C ( 38) /  6604/
      DATA C ( 39) / 22528/
C
C     ***** UPPER CASE L   ( 3 POINTS)
C     ***** 0700MD 4000EE
C
      DATA C ( 40) /   448/
      DATA C ( 41) / 22528/
C
C     ***** UPPER CASE M   ( 4 POINTS)
C     ***** 0722DD 4740DE
C
      DATA C ( 42) /  8658/
      DATA C ( 43) / 14816/
C
C     ***** UPPER CASE N   ( 3 POINTS)
C     ***** 0740DD 4700EE
C
      DATA C ( 44) /  8672/
      DATA C ( 45) / 22976/
C
C     ***** UPPER CASE O   (11 POINTS)
C     ***** 0601MD 1737DD 4641DD 3010DD 0100EE
C
      DATA C ( 46) /   70/
      DATA C ( 47) /  9183/
      DATA C ( 48) / 10657/
      DATA C ( 49) /  9736/
      DATA C ( 50) / 20544/
C
C     ***** UPPER CASE P  ( 6 POINTS)
C     ***** 0737DD 4644DD 3303DE
C
      DATA C ( 51) /  8671/
      DATA C ( 52) / 10660/
      DATA C ( 53) / 14019/
C
C     ***** UPPER CASE Q   (11 POINTS)
C     ***** 0106MD 1737DD 4641DD 3010DD 0122DM 4000EE
C
      DATA C ( 54) /    70/
      DATA C ( 55) /  9183/
      DATA C ( 56) / 10657/
      DATA C ( 57) /  9736/
      DATA C ( 58) /  4178/
      DATA C ( 59) / 22528/
C     ***** UPPER CASE R   ( 8 POINTS)
C     ***** 0737DD 4644DD 3303DD 3340ME
C
      DATA C ( 60) /  8671/
      DATA C ( 61) / 10660/
      DATA C ( 62) /  9923/
      DATA C ( 63) / 18144/
C
C     ***** UPPER CASE S   (12 POINTS)
C     ***** 0110MD 3041DD 4334DD 1405DD 0617DD 3746DE
C
      DATA C ( 64) /    72/
      DATA C ( 65) /  9761/
      DATA C ( 66) / 10460/
      DATA C ( 67) /  8965/
      DATA C ( 68) /  8591/
      DATA C ( 69) / 14310/
C
C     ***** UPPER CASE T   ( 3 POINTS)
C     ***** 0747MD 2720ME
C
      DATA C ( 70) /   487/
      DATA C ( 71) / 17872/
C
C     ***** UPPER CASE U   ( 6 POINTS)
C     ***** 0701MD 1030DD 4147DE
C
      DATA C ( 72) /   449/
      DATA C ( 73) /  8728/
      DATA C ( 74) / 14439/
C
C     ***** UPPER CASE V   ( 3 POINTS)
C     ***** 0720MD 4700EE
C
      DATA C ( 75) /   464/
      DATA C ( 76) / 22976/
C
C     ***** UPPER CASE W   ( 5 POINTS)
C     ***** 0700MD 2340DD 4700EE
C
      DATA C ( 77) /   448/
      DATA C ( 78) /  9440/
      DATA C ( 79) / 22976/
C
C     ***** UPPER CASE X   ( 3 POINTS)
C     ***** 4707DM 4000EE
C
      DATA C ( 80) /  6599/
      DATA C ( 81) / 22528/
C
C     ***** UPPER CASE Y   ( 5 POINTS)
C     ***** 0723MD 4723DM 2000EE
C
      DATA C ( 82) /   467/
      DATA C ( 83) /  6611/
      DATA C ( 84) / 21504/
C
C     ***** UPPER CASE Z  ( 6 POINTS)
C     ***** 0444MD 0747MD 0040DE
C
      DATA C ( 85) /   292/
      DATA C ( 86) /   487/
      DATA C ( 87) / 12320/
C
C     ***** THE DIGIT  0   ( 9 POINTS)
C     ***** 0304MD 1737DD 4443DD 3010DD 0300EE
C
      DATA C ( 88) /   196/
      DATA C ( 89) /  9183/
      DATA C ( 90) / 10531/
      DATA C ( 91) /  9736/
      DATA C ( 92) / 20672/
C
C     ***** THE DIGIT  1   ( 5 POINTS)
C     ***** 1627MD 2010DM 3000EE
C
      DATA C ( 93) /   919/
      DATA C ( 94) /  5128/
      DATA C ( 95) / 22016/
C
C     ***** THE DIGIT  2   ( 8 POINTS)
C     ***** 0617MD 3746DD 4401DD 0040DE
C
      DATA C ( 96) /   399/
      DATA C ( 97) / 10214/
      DATA C ( 98) / 10497/
      DATA C ( 99) / 12320/
C
C     ***** THE DIGIT  3   (13 POINTS)
C     ***** 0617MD 3746DD 4534DD 1434DM 4341DD 3010DD 0100EE
C
      DATA C (100) /   399/
      DATA C (101) / 10214/
      DATA C (102) / 10588/
      DATA C (103) /  4892/
      DATA C (104) / 10465/
      DATA C (105) /  9736/
      DATA C (106) / 20544/
C
C     ***** THE DIGIT  4   ( 5 POINTS)
C     ***** 4303MD 0437DD 3000EE
C
      DATA C (107) /  2243/
      DATA C (108) /  8479/
      DATA C (109) / 22016/
C
C     ***** THE DIGIT  5   ( 9 POINTS)
C     ***** 0110MD 3041DD 4334DD 0407DD 4700EE
C
      DATA C (110) /    72/
      DATA C (111) /  9761/
      DATA C (112) / 10460/
      DATA C (113) /  8455/
      DATA C (114) / 22976/
C
C     ***** THE DIGIT  6   (12 POINTS)
C     ***** 0314MD 3443DD 4130DD 1001DD 0617DD 3746DE
C
      DATA C (115) /   204/
      DATA C (116) / 10019/
      DATA C (117) / 10328/
      DATA C (118) /  8705/
      DATA C (119) /  8591/
      DATA C (120) / 14310/
C
C     ***** THE DIGIT  7   ( 3 POINTS)
C     ***** 0747MD 1000EE
C
      DATA C (121) /   487/
      DATA C (122) / 20992/
C
C     ***** THE DIGIT  8   (16 POINTS)
C     ***** 1405MD 0617DD 3746DD 4534DD 1403DD 0110DD 3041DD 4334DE
C
      DATA C (123) /   773/
      DATA C (124) /  8591/
      DATA C (125) / 10214/
      DATA C (126) / 10588/
      DATA C (127) /  8963/
      DATA C (128) /  8264/
      DATA C (129) /  9761/
      DATA C (130) / 14556/
C
C     ***** THE DIGIT  9   (12 POINTS)
C     ***** 0110MD 3041DD 4637DD 1706DD 0413DD 3344DE
C
      DATA C (131) /    72/
      DATA C (132) /  9761/
      DATA C (133) / 10655/
      DATA C (134) /  9158/
      DATA C (135) /  8459/
      DATA C (136) / 14052/
C
C     ***** THE SYMBOL +   ( 4 POINTS)
C     ***** 0343MD 2521ME
C
      DATA C (137) /   227/
      DATA C (138) / 17745/
C
C     ***** THE SYMBOL -   ( 2 POINTS)
C     ***** 0343ME
C
      DATA C (139) / 16611/
C
C     ***** THE SYMBOL *   ( 6 POINTS)
C     ***** 1135MD 1531MD 0343ME
C
      DATA C (140) /   605/
      DATA C (141) /   857/
      DATA C (142) / 16611/
C
C     ***** THE SYMBOL /   ( 1 POINTS)
C     ***** 4700EE
C
      DATA C (143) / 22976/
C
C     ***** THE SYMBOL (   ( 4 POINTS)
C     ***** 4031MD 3647DE
C
      DATA C (144) /  2073/
      DATA C (145) / 14247/
C
C     ***** THE SYMBOL )   ( 3 POINTS)
C     ***** 1116DD 0700EE
C
      DATA C (146) /  8782/
      DATA C (147) / 20928/
C
C     ***** THE SYMBOL $   (10 POINTS)
C     ***** 2027MD 4616MD 0514DD 3443DD 3202DE
C
      DATA C (148) /  1047/
      DATA C (149) /  2446/
      DATA C (150) /  8524/
      DATA C (151) / 10019/
      DATA C (152) / 13954/
C
C     ***** THE SYMBOL =   ( 4 POINTS)
C     ***** 0242MD 0444ME
C
      DATA C (153) /   162/
      DATA C (154) / 16676/
C
C     ***** THE SYMBOL ,   ( 5 POINTS)
C     ***** 1112DD 0201DD 1100EE
C
      DATA C (155) /  8778/
      DATA C (156) /  8321/
      DATA C (157) / 21056/
C
C     ***** THE SYMBOL .   ( 4 POINTS)
C     ***** 0111DD 1000DE
C
      DATA C (158) /  8265/
      DATA C (159) / 12800/
C
C     ***** A RESERVED SYMBOL FOR UNDEFINED CHARACTERS
C     ***** 0141MD 4303MD 0545ME
C
      DATA C (160) /    97/
      DATA C (161) /  2243/
      DATA C (162) / 16741/
C
C     ***** A BLANK SPACE
C     ***** 4000EM
C
      DATA C (163) / 26624/
C
C     ***** END OF C CHARACTER TABLE
C
      DATA ID(65) /  1/
      DATA ID(66) /  5/
      DATA ID(67) / 11/
      DATA ID(68) / 15/
      DATA ID(69) / 18/
      DATA ID(70) / 21/
      DATA ID(71) / 23/
      DATA ID(72) / 28/
      DATA ID(73) / 31/
      DATA ID(74) / 34/
      DATA ID(75) / 37/
      DATA ID(76) / 40/
      DATA ID(77) / 42/
      DATA ID(78) / 44/
      DATA ID(79) / 46/
      DATA ID(80) / 51/
      DATA ID(81) / 54/
      DATA ID(82) / 60/
      DATA ID(83) / 64/
      DATA ID(84) / 70/
      DATA ID(85) / 72/
      DATA ID(86) / 75/
      DATA ID(87) / 77/
      DATA ID(88) / 80/
      DATA ID(89) / 82/
      DATA ID(90) / 85/
      DATA ID(48) / 88/
      DATA ID(49) / 93/
      DATA ID(50) / 96/
      DATA ID(51) /100/
      DATA ID(52) /107/
      DATA ID(53) /110/
      DATA ID(54) /115/
      DATA ID(55) /121/
      DATA ID(56) /123/
      DATA ID(57) /131/
      DATA ID(43) /137/
      DATA ID(45) /139/
      DATA ID(42) /140/
      DATA ID(47) /143/
      DATA ID(40) /144/
      DATA ID(41) /146/
      DATA ID(38) /148/
      DATA ID(61) /153/
      DATA ID(44) /155/
      DATA ID(46) /158/
      DATA ID(128) /160/
      DATA ID(32) /163/
C
C
      DATA ID(1),ID(2),ID(3),ID(4),ID(5)/0,0,0,0,0/
      DATA ID(6),ID(7),ID(8),ID(9),ID(10)/0,0,0,0,0/
      DATA ID(11),ID(12),ID(13),ID(14),ID(15)/0,0,0,0,0/
      DATA ID(16),ID(17),ID(18),ID(19),ID(20)/0,0,0,0,0/
      DATA ID(21),ID(22),ID(23),ID(24),ID(25)/0,0,0,0,0/
      DATA ID(26),ID(27),ID(28),ID(29),ID(30)/0,0,0,0,0/
      DATA ID(31),ID(33),ID(34),ID(39),ID(58)/0,0,0,0,0/
      DATA ID(35),ID(36),ID(37)/0,0,0/
      DATA ID(59),ID(60),ID(63),ID(62),ID(64)/0,0,0,0,0/
      DATA ID(91),ID(92),ID(93),ID(94),ID(95)/0,0,0,0,0/
      DATA ID(96),ID(97),ID(98),ID(99),ID(100)/0,0,0,0,0/
      DATA ID(101),ID(102),ID(103),ID(104),ID(105)/0,0,0,0,0/
      DATA ID(106),ID(107),ID(108),ID(109),ID(110)/0,0,0,0,0/
      DATA ID(111),ID(112),ID(113),ID(114),ID(115)/0,0,0,0,0/
      DATA ID(116),ID(117),ID(118),ID(119),ID(120)/0,0,0,0,0/
      DATA ID(121),ID(122),ID(123),ID(124),ID(125)/0,0,0,0,0/
      DATA ID(126)/0/
      DATA ID(127)/0/
C
C     ***** HOST CODE TO ASCII TABLE
C
CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
C
C
C
CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
C     CARACTERES SOFT MATRICE 7*4    SUR 16 BITS   1   16
C     CODOP=BITS 15 13
C     X1=BITS 12 10
C     Y1=BITS 9 7
C     X2=BITS 6 4
C     Y2=BITS 3 1
C
C     V=UN MOT DE 16 BITS
C     CO=V/4096
C     V=V-CO*4096
C     X1=V/512
C     V=V-X1*512
C     Y1=V/64
C     V=V-Y1*64
C     X2=V/8
C     Y2=V-X2*8
CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      IF(IAC.LE.0.OR.IAC.GT.128) IAC=1
      DEBCAR=ID(IAC)
      IF(DEBCAR.EQ.0)DEBCAR=160
      PC(1)=0.
      PC(2)=0.
      P1(3)=0.
      P2(3)=0.
      PC(3)=0.
C      CALL OUTI('INDEX DEBUT DANS C;',DEBCAR)
      K=DEBCAR-1
2     CONTINUE
      K=K+1
      IV=C(K)
C     IV=UN MOT DE 16 BITS
      ICO=IV/4096
      IV=IV-ICO*4096
      IX1=IV/512
      IV=IV-IX1*512
      IY1=IV/64
      IV=IV-IY1*64
      IX2=IV/8
      IY2=IV-IX2*8
      P1(1)=IX1
      P1(2)=IY1
      P2(1)=IX2
      P2(2)=IY2
      ICO=ICO+1
      GOTO(10,11,12,13,14,15,16),ICO
10    CONTINUE
C     *****    MD = 0 = MOVE AND DRAW
      CALL DRWSEG(P1,P2,SEG,MAT,7.,4.)
      PC(1)=P2(1)
      PC(2)=P2(2)
      GOTO 2
11    CONTINUE
C     *****    DM = 1 = DRAW AND MOVE
      CALL DRWSEG(PC,P1,SEG,MAT,7.,4.)
      PC(1)=P2(1)
      PC(2)=P2(2)
      GOTO 2
12    CONTINUE
C     *****    DD = 2 = DRAW AND DRAW
      CALL DRWSEG(PC,P1,SEG,MAT,7.,4.)
      CALL DRWSEG(P1,P2,SEG,MAT,7.,4.)
      PC(1)=P2(1)
      PC(2)=P2(2)
      GOTO 2
13    CONTINUE
C     *****    DE = 3 = DRAW, DRAW AND STOP
      CALL DRWSEG(PC,P1,SEG,MAT,7.,4.)
      CALL DRWSEG(P1,P2,SEG,MAT,7.,4.)
C      PC(1)=P2(1)
C      PC(2)=P2(2)
      RETURN
14    CONTINUE
C     *****    ME = 4 = MOVE, DRAW AND STOP
      CALL DRWSEG(P1,P2,SEG,MAT,7.,4.)
C      PC(1)=P2(1)
C      PC(2)=P2(2)
      RETURN
15    CONTINUE
C     *****    EE = 5 = DRAW AND STOP
      CALL DRWSEG(PC,P1,SEG,MAT,7.,4.)
C      PC(1)=P2(1)
C      PC(2)=P2(2)
      RETURN
16    CONTINUE
C     *****    EM = 6 = MOVE AND STOP
C      PC(1)=P2(1)
C      PC(2)=P2(2)
      END
