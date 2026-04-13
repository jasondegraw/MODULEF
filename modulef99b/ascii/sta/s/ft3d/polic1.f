      SUBROUTINE POLIC1(IAC,SEG,MAT)
      EXTERNAL SEG
      REAL P1(3),P2(3)
      REAL MAT(4,4)
C ***
      REAL C( 403)
      INTEGER I,J,IAC,ID(128)
      REAL CODE,S,X,Y
C ***
C
C *** CHARACTER CODE IS  48
C
      DATA ID(48)/1/
      DATA C(   1),C(   2),C(   3)/ 848.00, 414.00, 210.00/
      DATA C(   4),C(   5),C(   6)/-414.00,-210.00,  10.00/
      DATA C(   7),C(   8),C(   9)/  14.00, 104.00, -14.00/
C
C *** CHARACTER CODE IS  49
C
      DATA ID(49)/10/
      DATA C(  10),C(  11),C(  12)/ 849.00, 511.00,   2.00/
      DATA C(  13),C(  14),C(  15)/   3.00,-414.00, 304.00/
C
C *** CHARACTER CODE IS  50
C
      DATA ID(50)/16/
      DATA C(  16),C(  17),C(  18)/ 850.00, 514.00, 210.00/
      DATA C(  19),C(  20),C(  21)/-406.00, -10.00,  -6.00/
      DATA C(  22),C(  23),C(  24)/-402.00, 210.00, 304.00/
C
C *** CHARACTER CODE IS  51
C
      DATA ID(51)/25/
      DATA C(  25),C(  26),C(  27)/ 851.00, 514.00, 210.00/
      DATA C(  28),C(  29),C(  30)/-407.00,-210.00, 210.00/
      DATA C(  31),C(  32),C(  33)/-407.00,-210.00, 314.00/
C
C *** CHARACTER CODE IS  52
C
      DATA ID(52)/34/
      DATA C(  34),C(  35),C(  36)/ 852.00, 514.00,-407.00/
      DATA C(  37),C(  38),C(  39)/ 210.00,-105.00,   4.00/
      DATA C(  40),C(  41)/-411.00, 309.00/
C
C *** CHARACTER CODE IS  53
C
      DATA ID(53)/42/
      DATA C(  42),C(  43),C(  44)/ 853.00, 403.00, 110.00/
      DATA C(  45),C(  46),C(  47)/  11.00,-210.00,-407.00/
      DATA C(  48),C(  49),C(  50)/  10.00,   2.00,-409.00/
      DATA C(  51),C(  52)/-210.00, 314.00/
C
C *** CHARACTER CODE IS  54
C
      DATA ID(54)/53/
      DATA C(  53),C(  54),C(  55)/ 854.00, 414.00,-407.00/
      DATA C(  56),C(  57),C(  58)/ 210.00,-407.00,-210.00/
      DATA C(  59)/ 314.00/
C
C *** CHARACTER CODE IS  55
C
      DATA ID(55)/60/
      DATA C(  60),C(  61),C(  62)/ 855.00, 514.00, 210.00/
      DATA C(  63),C(  64),C(  65)/  -5.00, -14.00, 309.00/
C
C *** CHARACTER CODE IS  56
C
      DATA ID(56)/66/
      DATA C(  66),C(  67),C(  68)/ 856.00, 414.00, 210.00/
      DATA C(  69),C(  70),C(  71)/-414.00,-210.00, 407.00/
      DATA C(  72),C(  73),C(  74)/ 210.00, 104.00,  -7.00/
C
C *** CHARACTER CODE IS  57
C
      DATA ID(57)/75/
      DATA C(  75),C(  76),C(  77)/ 857.00, 507.00, 407.00/
      DATA C(  78),C(  79),C(  80)/ 210.00,-407.00,-210.00/
      DATA C(  81),C(  82),C(  83)/ 210.00,-407.00, 304.00/
C
C *** CHARACTER CODE IS  69
C
      DATA ID(69)/84/
      DATA C(  84),C(  85),C(  86)/ 869.00, 414.00, 210.00/
      DATA C(  87),C(  88),C(  89)/-507.00,-210.00,-407.00/
      DATA C(  90),C(  91)/ 210.00, 304.00/
C
C *** CHARACTER CODE IS  65
C
      DATA ID(65)/92/
      DATA C(  92),C(  93),C(  94)/ 865.00, 414.00, 210.00/
      DATA C(  95),C(  96),C(  97)/-414.00,-110.00,   7.00/
      DATA C(  98),C(  99),C( 100)/ 210.00, 104.00,  -7.00/
C
C *** CHARACTER CODE IS  73
C
      DATA ID(73)/101/
      DATA C( 101),C( 102),C( 103)/ 873.00, 210.00, 514.00/
      DATA C( 104),C( 105),C( 106)/-210.00, 205.00,-414.00/
      DATA C( 107)/ 309.00/
C
C *** CHARACTER CODE IS  79
C
      DATA ID(79)/108/
      DATA C( 108),C( 109),C( 110)/ 879.00, 414.00, 210.00/
      DATA C( 111),C( 112),C( 113)/-414.00,-210.00, 314.00/
C
C *** CHARACTER CODE IS  85
C
      DATA ID(85)/114/
      DATA C( 114),C( 115),C( 116)/ 885.00, 414.00, 310.00/
      DATA C( 117),C( 118),C( 119)/-414.00,-210.00, 314.00/
C
C *** CHARACTER CODE IS  84
C
      DATA ID(84)/120/
      DATA C( 120),C( 121),C( 122)/ 884.00, 514.00, 210.00/
      DATA C( 123),C( 124),C( 125)/-205.00,-414.00, 309.00/
C
C *** CHARACTER CODE IS  83
C
      DATA ID(83)/126/
      DATA C( 126),C( 127),C( 128)/ 883.00, 210.00, 407.00/
      DATA C( 129),C( 130),C( 131)/-210.00, 407.00, 210.00/
      DATA C( 132),C( 133)/ 104.00, -14.00/
C
C *** CHARACTER CODE IS  67
C
      DATA ID(67)/134/
      DATA C( 134),C( 135),C( 136)/ 867.00, 414.00, 210.00/
      DATA C( 137),C( 138),C( 139)/-514.00,-210.00, 314.00/
C
C *** CHARACTER CODE IS  72
C
      DATA ID(72)/140/
      DATA C( 140),C( 141),C( 142)/ 872.00, 414.00, 310.00/
      DATA C( 143),C( 144),C( 145)/-414.00,-110.00,   7.00/
      DATA C( 146),C( 147),C( 148)/ 210.00, 104.00,  -7.00/
C
C *** CHARACTER CODE IS  76
C
      DATA ID(76)/149/
      DATA C( 149),C( 150),C( 151)/ 876.00, 414.00,-414.00/
      DATA C( 152),C( 153)/ 210.00, 304.00/
C
C *** CHARACTER CODE IS  77
C
      DATA ID(77)/154/
      DATA C( 154),C( 155),C( 156)/ 877.00, 414.00,   5.00/
      DATA C( 157),C( 158),C( 159)/  -7.00,   5.00,   7.00/
      DATA C( 160),C( 161)/-414.00, 304.00/
C
C *** CHARACTER CODE IS  78
C
      DATA ID(78)/162/
      DATA C( 162),C( 163),C( 164)/ 878.00, 414.00,  10.00/
      DATA C( 165),C( 166),C( 167)/ -14.00, 414.00, 104.00/
      DATA C( 168)/ -14.00/
C
C *** CHARACTER CODE IS  80
C
      DATA ID(80)/169/
      DATA C( 169),C( 170),C( 171)/ 880.00, 414.00, 210.00/
      DATA C( 172),C( 173),C( 174)/-407.00,-210.00, 114.00/
      DATA C( 175)/  -7.00/
C
C *** CHARACTER CODE IS  82
C
      DATA ID(82)/176/
      DATA C( 176),C( 177),C( 178)/ 882.00, 414.00, 210.00/
      DATA C( 179),C( 180),C( 181)/-407.00,-210.00,  10.00/
      DATA C( 182),C( 183)/  -7.00, 304.00/
C
C *** CHARACTER CODE IS  66
C
      DATA ID(66)/184/
      DATA C( 184),C( 185),C( 186)/ 866.00, 414.00, 205.00/
      DATA C( 187),C( 188),C( 189)/   5.00,  -4.00,  -5.00/
      DATA C( 190),C( 191),C( 192)/  -3.00,-205.00, 205.00/
      DATA C( 193),C( 194),C( 195)/   5.00,  -3.00,  -5.00/
      DATA C( 196),C( 197),C( 198)/  -4.00,-205.00, 314.00/
C
C *** CHARACTER CODE IS  68
C
      DATA ID(68)/199/
      DATA C( 199),C( 200),C( 201)/ 868.00, 414.00, 207.00/
      DATA C( 202),C( 203),C( 204)/   3.00,  -2.00,-410.00/
      DATA C( 205),C( 206),C( 207)/  -3.00,  -2.00,-207.00/
      DATA C( 208)/ 314.00/
C
C *** CHARACTER CODE IS  87
C
      DATA ID(87)/209/
      DATA C( 209),C( 210),C( 211)/ 887.00, 414.00, 310.00/
      DATA C( 212),C( 213),C( 214)/-414.00,  -5.00,   7.00/
      DATA C( 215),C( 216),C( 217)/  -5.00,  -7.00, 314.00/
C
C *** CHARACTER CODE IS  70
C
      DATA ID(70)/218/
      DATA C( 218),C( 219),C( 220)/ 870.00, 414.00, 210.00/
      DATA C( 221),C( 222),C( 223)/-507.00,-210.00, 114.00/
      DATA C( 224)/  -7.00/
C
C *** CHARACTER CODE IS  71
C
      DATA ID(71)/225/
      DATA C( 225),C( 226),C( 227)/ 871.00, 414.00, 210.00/
      DATA C( 228),C( 229),C( 230)/-514.00,-210.00, 105.00/
      DATA C( 231),C( 232),C( 233)/   7.00, 205.00,-407.00/
      DATA C( 234)/ 304.00/
C
C *** CHARACTER CODE IS  74
C
      DATA ID(74)/235/
      DATA C( 235),C( 236),C( 237)/ 874.00, 403.00, 110.00/
      DATA C( 238),C( 239),C( 240)/  11.00,-414.00,-210.00/
      DATA C( 241)/ 314.00/
C
C *** CHARACTER CODE IS  75
C
      DATA ID(75)/242/
      DATA C( 242),C( 243),C( 244)/ 875.00, 414.00, 310.00/
      DATA C( 245),C( 246),C( 247)/ -10.00,  -7.00,  10.00/
      DATA C( 248),C( 249)/  -7.00, 304.00/
C
C *** CHARACTER CODE IS  81
C
      DATA ID(81)/250/
      DATA C( 250),C( 251),C( 252)/ 881.00, 414.00, 210.00/
      DATA C( 253),C( 254),C( 255)/-414.00,-210.00, 106.00/
      DATA C( 256),C( 257),C( 258)/   5.00,   4.00,  -5.00/
      DATA C( 259)/ 304.00/
C
C *** CHARACTER CODE IS  86
C
      DATA ID(86)/260/
      DATA C( 260),C( 261),C( 262)/ 886.00, 514.00,   5.00/
      DATA C( 263),C( 264),C( 265)/ -14.00,   5.00,  14.00/
      DATA C( 266),C( 267)/ 104.00, -14.00/
C
C *** CHARACTER CODE IS  88
C
      DATA ID(88)/268/
      DATA C( 268),C( 269),C( 270)/ 888.00,  10.00,  14.00/
      DATA C( 271),C( 272),C( 273)/-310.00,  10.00, -14.00/
      DATA C( 274)/ 304.00/
C
C *** CHARACTER CODE IS  89
C
      DATA ID(89)/275/
      DATA C( 275),C( 276),C( 277)/ 889.00,  10.00,  14.00/
      DATA C( 278),C( 279),C( 280)/-310.00,   5.00,  -7.00/
      DATA C( 281),C( 282)/ 109.00,  -7.00/
C
C *** CHARACTER CODE IS  90
C
      DATA ID(90)/283/
      DATA C( 283),C( 284),C( 285)/ 890.00, 514.00, 210.00/
      DATA C( 286),C( 287),C( 288)/ -10.00, -14.00, 210.00/
      DATA C( 289)/ 304.00/
C
C *** CHARACTER CODE IS  32
C
      DATA ID(32)/290/
      DATA C( 290),C( 291)/ 832.00, 314.00/
C
C *** CHARACTER CODE IS  35
C
      DATA ID(35)/292/
      DATA C( 292),C( 293),C( 294)/ 835.00, 505.00, 210.00/
      DATA C( 295),C( 296),C( 297)/ 504.00,-210.00, 103.00/
      DATA C( 298),C( 299),C( 300)/  -9.00, 414.00, 304.00/
      DATA C( 301),C( 302)/-414.00, 307.00/
C
C *** CHARACTER CODE IS  36
C
      DATA ID(36)/303/
      DATA C( 303),C( 304),C( 305)/ 836.00, 210.00, 407.00/
      DATA C( 306),C( 307),C( 308)/-210.00, 407.00, 210.00/
      DATA C( 309),C( 310),C( 311)/-203.00,-414.00,-204.00/
      DATA C( 312),C( 313),C( 314)/ 414.00, 111.00, -14.00/
C
C *** CHARACTER CODE IS  37
C
      DATA ID(37)/315/
      DATA C( 315),C( 316),C( 317)/ 837.00,  10.00,  14.00/
      DATA C( 318),C( 319),C( 320)/-305.00,-204.00,-404.00/
      DATA C( 321),C( 322),C( 323)/ 204.00, 404.00,-514.00/
      DATA C( 324),C( 325),C( 326)/ 404.00, 204.00,-404.00/
      DATA C( 327),C( 328)/-204.00, 309.00/
C
C *** CHARACTER CODE IS  39
C
      DATA ID(39)/329/
      DATA C( 329),C( 330),C( 331)/ 839.00, 507.00,   5.00/
      DATA C( 332),C( 333),C( 334)/   7.00, 104.00, -14.00/
C
C *** CHARACTER CODE IS  40
C
      DATA ID(40)/335/
      DATA C( 335),C( 336),C( 337)/ 840.00, 305.00,  -5.00/
      DATA C( 338),C( 339),C( 340)/   3.00, 408.00,   5.00/
      DATA C( 341),C( 342),C( 343)/   3.00, 104.00, -14.00/
C
C *** CHARACTER CODE IS  41
C
      DATA ID(41)/344/
      DATA C( 344),C( 345),C( 346)/ 841.00,   5.00,   3.00/
      DATA C( 347),C( 348),C( 349)/ 408.00,  -5.00,   3.00/
      DATA C( 350),C( 351)/ 109.00, -14.00/
C
C *** CHARACTER CODE IS  42
C
      DATA ID(42)/352/
      DATA C( 352),C( 353),C( 354)/ 842.00, 305.00, 414.00/
      DATA C( 355),C( 356),C( 357)/-105.00,  -4.00,  10.00/
      DATA C( 358),C( 359),C( 360)/  -6.00,-310.00,  10.00/
      DATA C( 361),C( 362),C( 363)/   6.00, 104.00, -10.00/
C
C *** CHARACTER CODE IS  43
C
      DATA ID(43)/364/
      DATA C( 364),C( 365),C( 366)/ 843.00, 507.00, 210.00/
      DATA C( 367),C( 368),C( 369)/-105.00,   7.00,-414.00/
      DATA C( 370)/ 309.00/
C
C *** CHARACTER CODE IS  44
C
      DATA ID(44)/371/
      DATA C( 371),C( 372),C( 373)/ 844.00,-502.00,   2.00/
      DATA C( 374),C( 375),C( 376)/   2.00, 402.00, 104.00/
      DATA C( 377)/  -2.00/
C
C *** CHARACTER CODE IS  45
C
      DATA ID(45)/378/
      DATA C( 378),C( 379),C( 380)/ 845.00, 507.00, 210.00/
      DATA C( 381),C( 382)/ 104.00,  -7.00/
C
C *** CHARACTER CODE IS  46
C
      DATA ID(46)/383/
      DATA C( 383),C( 384),C( 385)/ 846.00, 201.00, 401.00/
      DATA C( 386),C( 387),C( 388)/-201.00,-401.00, 305.00/
C
C *** CHARACTER CODE IS  47
C
      DATA ID(47)/389/
      DATA C( 389),C( 390),C( 391)/ 847.00,  10.00,  14.00/
      DATA C( 392),C( 393)/ 104.00, -14.00/
C
C *** CHARACTER CODE IS  63
C
      DATA ID(63)/394/
      DATA C( 394),C( 395),C( 396)/ 863.00, 514.00, 210.00/
      DATA C( 397),C( 398),C( 399)/-407.00,-205.00,-405.00/
      DATA C( 400),C( 401),C( 402)/-501.00,-401.00, 309.00/
      DATA C( 403)/9999./
C ***
C *** END OF CHARACTER DEFINITIONS
C ***
C ***
      DATA ID(1),ID(2),ID(3),ID(4),ID(5)/0,0,0,0,0/
      DATA ID(6),ID(7),ID(8),ID(9),ID(10)/0,0,0,0,0/
      DATA ID(11),ID(12),ID(13),ID(14),ID(15)/0,0,0,0,0/
      DATA ID(16),ID(17),ID(18),ID(19),ID(20)/0,0,0,0,0/
      DATA ID(21),ID(22),ID(23),ID(24),ID(25)/0,0,0,0,0/
      DATA ID(26),ID(27),ID(28),ID(29),ID(30)/0,0,0,0,0/
      DATA ID(31),ID(33),ID(34),ID(38),ID(58)/0,0,0,0,0/
      DATA ID(59),ID(60),ID(61),ID(62),ID(64)/0,0,0,0,0/
      DATA ID(91),ID(92),ID(93),ID(94),ID(95)/0,0,0,0,0/
      DATA ID(96),ID(97),ID(98),ID(99),ID(100)/0,0,0,0,0/
      DATA ID(101),ID(102),ID(103),ID(104),ID(105)/0,0,0,0,0/
      DATA ID(106),ID(107),ID(108),ID(109),ID(110)/0,0,0,0,0/
      DATA ID(111),ID(112),ID(113),ID(114),ID(115)/0,0,0,0,0/
      DATA ID(116),ID(117),ID(118),ID(119),ID(120)/0,0,0,0,0/
      DATA ID(121),ID(122),ID(123),ID(124),ID(125)/0,0,0,0,0/
      DATA ID(126),ID(127)/0,0/
C ***
C ***
C **
c      J=0     optim
      P1(1)=0.
      P1(2)=0.
      P2(1)=0.
      P2(2)=0.
      P1(3)=0.
      P2(3)=0.
C
      IF(IAC.LE.0.OR.IAC.GT.128) IAC=1
      I=ID(IAC)
      IF(I .NE. 0) GO TO 3000
C     BLANC (SP) 32
      I=290
3000  CONTINUE
C      CALL OUTEXT('MOVETO(0,0);')
2000  CONTINUE
      I=I+1
      CODE=C(I)
      S=SIGN(1.,CODE)
      CODE=ABS(CODE)
      X=0.
      Y=0.
C     FIN
      IF(CODE .GE. 800.) GO TO 600
C     MOVEOF(X,Y)
      IF(CODE .GE. 500.) GO TO 500
C     LINEOF(0,Y)
      IF(CODE .GE. 400.) GO TO 400
C     MOVEOF(X,0)
      IF(CODE .GE. 300.) GO TO 300
C     LINEOF(X,0)
      IF(CODE .GE. 200.) GO TO 200
C     MOVEOF(X,Y)
      IF(CODE .GE. 100.) GO TO 100
C     LINEOF(X,Y)
      X=SIGN(CODE,S)
      I=I+1
      Y=C(I)
90    CONTINUE
C      CALL OUTEXT('LINEOF(X,Y);')
C      CALL OUTR('X;',X)
C      CALL OUTR('Y;',Y)
      P2(1)=P2(1)+X
      P2(2)=P2(2)+Y
      CALL DRWSEG(P1,P2,SEG,MAT,14.,10.)
      P1(1)=P2(1)
      P1(2)=P2(2)
      GO TO 2000
100   X=SIGN(CODE-100.,S)
      I=I+1
      Y=C(I)
150   CONTINUE
C      CALL OUTEXT('MOVEOF(X,Y);')
C      CALL OUTR('X;',X)
C      CALL OUTR('Y;',Y)
      P1(1)=P1(1)+X
      P1(2)=P1(2)+Y
      P2(1)=P1(1)
      P2(2)=P1(2)
      GO TO 2000
200   X=SIGN(CODE-200.,S)
      GO TO 90
300   X=SIGN(CODE-300.,S)
      GO TO 150
400   Y=SIGN(CODE-400.,S)
      GO TO 90
500   Y=SIGN(CODE-500.,S)
      GO TO 150
600   CONTINUE
      END
