        SUBROUTINE DOCOMP(XM,CST0,CST1,CST2,NSTO,NST2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PROJECTION ( COMACO )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION XM(*), CST0(*),CST1(*),CST2(*),NST2(*),NSTO(*)
  100 FORMAT(' ** WARNING DOCOMP : LE POINT ',I6,'N''A PAS ETE PROJETE')
 9999 FORMAT(6I6)
C
      EPS=1.E-4
      LST=NST2(1)
      LSTO=NSTO(1)
      IF(LST.EQ.0) GO TO 16
      DO 15 K=1,LST
         L2=3*(K-1)
         AA=CST2(L2+1)
         BB=CST2(L2+2)
         CC=CST2(L2+3)
C
         IF(LSTO.EQ.0) GO TO 11
         DO 10 I=1,LSTO
            L1=3*(I-1)
            A=CST0(L1+1)
            B=CST0(L1+2)
            C=CST0(L1+3)
            AAA=ABS(A-AA)
            BBB=ABS(B-BB)
            CCC=ABS(C-CC)
            IF(AAA.LT.EPS.AND.BBB.LT.EPS.AND.CCC.LT.EPS) GO TO 20
   10    CONTINUE
C LE POINT NE SERA PAS PROJETER
   11    CONTINUE
         GO TO 15
C
   20    IAC=NST2(2*K)
         XM(IAC)=CST1(L1+1)
         XM(IAC+1)=CST1(L1+2)
         XM(IAC+2)=CST1(L1+3)
   15 CONTINUE
      IF(LSTO.EQ.0) GO TO 18
   16 DO 17 J=1,LSTO
         IF(NSTO(2*J).NE.1) GO TO 17
         IAC=NSTO(2*J+1)
         XM(IAC)=CST1(3*J-2)
         XM(IAC+1)=CST1(3*J-1)
         XM(IAC+2)=CST1(3*J)
   17 CONTINUE
   18 CONTINUE
      END
