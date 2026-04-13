      SUBROUTINE ANGVEC(P1,P2,P3,ANG)
C     ++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :  CALCULE ANG LE COSINUS DE L'ANGLE  FORME
C     ---    PAR P1-P2-P3
C     ++++++++++++++++++++++++++++++++++++++++++++++++ 
C     PROGAMMEURS : PL.G. E.S. INRIA 1993
C     ................................................
      REAL P1(2),P2(2),P3(2),ANG 
      REAL V1(2),V2(2),D1,D2 
C
      DO 1 I=1,2 
         V1(I) = P1(I) - P2(I)
         V2(I) = P3(I) - P2(I)
    1 CONTINUE
      D1 = V1(1)**2 + V1(2)**2
      D2 = V2(1)**2 + V2(2)**2
      DO 2 I=1,2 
         V1(I) = V1(I) / D1
         V2(I) = V2(I) / D2
    2 CONTINUE
      ANG = V1(1)*V2(1) + V1(2)*V2(2)
      END
