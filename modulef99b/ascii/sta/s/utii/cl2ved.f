      SUBROUTINE CL2VED(LOM,ALPHA1,B01,ALPHA2,B02,B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  B <= ALPHA1 * B01 + ALPHA2 * B02
C  ---    B , B01 , B02  VECTEURS DE LOM VARIABLES
C         ALPHA1 , ALPHA2 REELS DOUBLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMATRES : VOIR CL2VER  BIBLIOTHEQUE UTIL
C   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA  NOVEMBRE 1979
C  ...................................................................
      DOUBLE PRECISION B01,B02,B,ALPHA1,ALPHA2
      DIMENSION B01(LOM),B02(LOM),B(LOM)
C
C     TEST SUIVANT LES VALEURS DE ALPHA1 , ALPHA2
C
      IF(ALPHA1.EQ.1.D0) GOTO 1
      IF(ALPHA2.EQ.1.D0) GOTO 2
         DO 3 I=1,LOM
            B(I)=ALPHA1*B01(I)+ALPHA2*B02(I)
    3    CONTINUE
      RETURN
C     ---   ALPHA1 = 1.D0   ---
    1  IF(ALPHA2.EQ.1.D0) GOTO 4
          DO 5 I=1,LOM
             B(I)=B01(I)+ALPHA2*B02(I)
    5     CONTINUE
      RETURN
C     ---   ALPHA1 = 1.D0 , ALPHA2 = 1.D0   ---
    4     DO 6 I=1,LOM
             B(I)=B01(I)+B02(I)
    6     CONTINUE
      RETURN
C     ---   ALPHA1 NON NUL , ALPHA2 = 1.D0   ---
    2     DO 7 I=1,LOM
             B(I)=ALPHA1*B01(I)+B02(I)
    7     CONTINUE
      END
