      SUBROUTINE SMCAQ2 (M,F,NPI,PE,NADJE,NDL,NOE,DT,V,SM,SMV,NI)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      DIMENSION M(*),NADJE(4,*),V(2,*),SM(NI),NDL(NOE),F(31,NPI)
      DIMENSION SMV(2,NOE)
      DIMENSION C(2,4),NO(9),NP(4),NR(8),DX(9,9),DY(9,9),DJ(9)
      DIMENSION CHBASE(80),ICBASE(80),ILBASE(17),SMABA(18),SMNBA(16)
      DIMENSION X(2),UX(2)
      REAL V,SMV
      INTEGER PE(*)
      COMMON /ALNOPO/NENOPO,NCNOPO(3,6)
      NE=M(NCNOPO(2,3)+4)
      I5=NCNOPO(2,6)
      DO 5 I=1,NOE
       SMV(1,I)=0.
    5  SMV(2,I)=0.
      DO 100 IE=1,NE
       KE=IE
       CALL CLNOPD (M,M,I5,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
       CALL TCHBQ2 (C,F,NPI,CHBASE,ILBASE,ICBASE,DJ,DX,DY)
       DO 10 I=1,18
   10   SMABA(I)=0.
       DO 30 IP=1,NPI
        ALPHA=F(3,IP)*DJ(IP)
        X(1)=F(1,IP)
        X(2)=F(2,IP)
        CALL CARAQ1 (M,PE,NADJE,KE,DT,X,V,UX)
        DO 20 I=1,9
         I2=I+I
         I1=I2-1
         SMABA(I1)=SMABA(I1)+F(I+4,IP)*UX(1)*ALPHA
         SMABA(I2)=SMABA(I2)+F(I+4,IP)*UX(2)*ALPHA
   20    CONTINUE
   30   CONTINUE
        I1=0
        DO 35 I=1,9
         NOI=NO(I)
         I1=I1+1
         SMV(1,NOI)=SMV(1,NOI)+SMABA(I1)
         I1=I1+1
         SMV(2,NOI)=SMV(2,NOI)+SMABA(I1)
   35   CONTINUE
        I2=0
        DO 40 I=1,16
         SMNBA(I)=0.D0
         I1=I2+1
         I2=ILBASE(I+1)
         DO 40 K=I1,I2
          J=ICBASE(K)
          SMNBA(I)=SMNBA(I)+SMABA(J)*CHBASE(K)
   40    CONTINUE
        JJS=0
        DO 60 I=1,4
         NUMS=NDL(NO(I))
         IF(NUMS.GT.0) THEN
           NUMS=NUMS-1
           DO 50 J=1,3
   50       SM(NUMS+J)=SM(NUMS+J)+SMNBA(JJS+J)
         ELSE
          NCCF=-NUMS/1000000
          IF(NCCF.GT.0) THEN
            NUMGT=NI-NCCF+1
            SM(NUMGT)=SM(NUMGT)+SMNBA(JJS+1)
          END IF
         END IF
         NUMA=NDL(NO(I+4))
         IF(NUMA.GT.0) THEN
           SM(NUMA)=SM(NUMA)+SMNBA(12+I)
         END IF
         JJS=JJS+3
   60   CONTINUE
  100 CONTINUE
      END
