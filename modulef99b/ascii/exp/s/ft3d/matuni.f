      SUBROUTINE MATUNI(MAT1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : RENVOIE MAT = UNITEE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL MAT1(16)
      INTEGER I
C
      DO 1 I=1,16
1     MAT1(I)=0.
      MAT1(1)=1.
      MAT1(6)=1.
      MAT1(11)=1.
      MAT1(16)=1.
      END
