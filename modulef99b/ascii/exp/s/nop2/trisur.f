      SUBROUTINE TRISUR(PT1,PT2,PT3,VOLUME)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DE LA SURFACE DE L'ELEMENT PT1,PT2,PT3
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1988
C     ...............................................................
      REAL PT1(2),PT2(2),PT3(2),AB(2),AC(2)
      REAL VOLUME
C
      DO 1 I=1,2
         AB(I) = PT2(I) - PT1(I)
         AC(I) = PT3(I) - PT1(I)
    1 CONTINUE
      VOLUME =  AB(1) *  AC(2) - AB(2) * AC(1)
      END
