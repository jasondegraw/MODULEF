      SUBROUTINE TRADQ2 (M,SDI,CLB,NDL,F,NPI,S,NI)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      REAL S
C ----------------------------------------------------------------------
C     IN:
C         M     SUPER TABLEAU
C         SDI   SOLUTION DANS LA BASE A DIVERGENCE NULLE
C         CLB   CONDITION AUX LIMITES BLOQUER
C         NDL   TABLEAU DONNANT LE PREMIER DL D UN NOEUD
C         F     FORMULE INTEGRATION (NPI POINTS INTEGRATION)
C         NI    NOMBRE DE DL LIBRE
C
C     OUT:
C         S     SOLUTION DANS L'ANCIENNE BASE (REEL * 4)
C
C ----------------------------------------------------------------------
      DIMENSION M(*),SDI(*),NDL(*),CLB(*),S(2,*)
      DIMENSION NO(9),NP(4),NR(9),A(2,9)
      DIMENSION C(2,4),F(31,NPI)
      DIMENSION DX(9,16),DY(9,16),DJ(16)
      DIMENSION XN(4),YN(4),XT(4),YT(4),B(8,4)
      INTEGER P(4),P1(4)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1
     +                      ,NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3
     +                      ,NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      DATA P,P1/4,1,2,3,2,3,4,1/
      NE=M(IANOP2+4)
      NOE=M(IANOP2+14)
      DO 1 I=1,NOE
       S(1,I)=0.
    1  S(2,I)=0.
      IA=IANOP5
      DO 100 IE=1,NE
      CALL CLNOPD (M,M,IA,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
      DO 10 I=1,4
       DDX=C(1,P1(I))-C(1,I)
       DDY=C(2,P1(I))-C(2,I)
       DD2=DDX*DDX+DDY*DDY
       COE=1.5/DD2
       DD=SQRT(DD2)
       XN(I)=-DDY*COE
       YN(I)= DDX*COE
       XT(I)=DDX/DD
       YT(I)=DDY/DD
       IF(XT(I)) 4,2,10
    2  IF(YT(I)) 4,3,10
    3  STOP
    4  XT(I)=-XT(I)
       YT(I)=-YT(I)
   10 CONTINUE
      CALL DQ2DRO (C,F,NPI,B,DX,DY,DJ)
C ----------------------------------------------------------------------
C               CONSTRUCTION DE A(2,9)
C ----------------------------------------------------------------------
      DO 12 I=1,9
       A(1,I)=0.
   12  A(2,I)=0.
      DO 50 J=1,4
       JP=P(J)
       JA=J+4
       JB=JP+4
       NUM=NDL(NO(J))
       IF(NUM.LE.0) GOTO 15
       A0=SDI(NUM)
       A1=SDI(NUM+1)
       A2=SDI(NUM+2)
       GOTO 20
   15  KCCF=-NUM/1000000
       NUM1=NI-KCCF+1
       NUM=NUM+KCCF*1000000
       A0=CLB(-NUM)
       IF(KCCF.LE.0) GOTO 16
       A0=SDI(NUM1)+A0
   16  A1=CLB(-NUM+1)
       A2=CLB(-NUM+2)
   20  A(1,J)=A1
       AA=-.25*A1
       A(1,JA)=A(1,JA)+AA+A0*XN(J)
       A(1,JB)=A(1,JB)+AA-A0*XN(JP)
       A(2,J)=A2
       AA=-.25*A2
       A(2,JA)=A(2,JA)+AA+A0*YN(J)
       A(2,JB)=A(2,JB)+AA-A0*YN(JP)
       NUM=NDL(NO(JA))
       IF(NUM.LE.0) GOTO 25
       T0=SDI(NUM)
       GOTO 30
   25  T0=CLB(-NUM)
   30  A(1,JA)=A(1,JA)+XT(J)*T0
       A(2,JA)=A(2,JA)+YT(J)*T0
   50 CONTINUE
      A1=0
      A2=0
      DO 60 I=1,8
       A1=A1+A(1,I)*B(I,1)+A(2,I)*B(I,2)
   60  A2=A2+A(1,I)*B(I,3)+A(2,I)*B(I,4)
      A(1,9)=A1
      A(2,9)=A2
C ----------------------------------------------------------------------
C                     FIN DE LA CONSTRUCTION DE A
C ----------------------------------------------------------------------
C                     DISPATCHING  DE A DANS S
C ----------------------------------------------------------------------
      DO 70 I=1,9
       NOEUD=NO(I)
       S(1,NOEUD)=A(1,I)
   70  S(2,NOEUD)=A(2,I)
  100 CONTINUE
      END
