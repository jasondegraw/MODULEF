      SUBROUTINE PRPFQ2 (M,NDL,MU,NBELPF,NI)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
C ----------------------------------------------------------------------
C      IN:
C          M       SUPER TABLEAU
C          NDL     TABLEAU DES DL PAR NOEUDS
C      OUT:
C          MU      POINTEUR DONNANT LE PROFILE DE LA MATRICE
C          NBELPF  LONGUEUR DE LA MATRICE A STOKER
C ----------------------------------------------------------------------
      DIMENSION M(*),NDL(*),MU(*),NO(9),NP(4),NR(9),C(2,4),NUM(16)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1
     +                      ,NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3
     +                      ,NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      NE=M(IANOP2+4)
      IA=IANOP5
      DO 100 I=1,NI+1
  100  MU(I)=0
      DO 10 IE=1,NE
       CALL CLNOPD (M,M,IA,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
       DO 5 II=1,NPO
        I=3*II-2
        K=NDL(NO(II))
        IF (K) 3,2,1
    1   NUM(I)=K
        NUM(I+1)=K+1
        NUM(I+2)=K+2
        GOTO 5
    2   NUM(I)=0
        NUM(I+1)=0
        NUM(I+2)=0
        GOTO 5
    3   KCCF=-K/1000000
        NUM(I)=0
        NUM(I+1)=0
        NUM(I+2)=0
        IF(KCCF.LE.0) GOTO 5
        NUM(I)=NI+1-KCCF
    5  CONTINUE
       II=3*NPO
       DO 6 I=1,NPO
    6   NUM(I+II)=NDL(NO(I+NPO))
        NMIN=1000000000
        NPO4=4*NPO
        DO 7 J=1,NPO4
         NUMJ=NUM(J)
         IF(NUMJ.GT.0.AND.NUMJ.LT.NMIN) NMIN=NUMJ
    7   CONTINUE
        DO 8 J=1,NPO4
         NUMJ=NUM(J)
         IF(NUMJ.LE.0) GOTO 8
         NUM1=NUMJ+1
         IDIFF=NUM1-NMIN
         MU(NUM1)=MAX0(MU(NUM1),IDIFF)
    8 CONTINUE
   10 CONTINUE
       DO 20 I=2,NI+1
   20   MU(I)=MU(I)+MU(I-1)
      NBELPF=MU(NI+1)
      END
