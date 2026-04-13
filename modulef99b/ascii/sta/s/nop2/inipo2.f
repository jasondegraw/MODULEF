      SUBROUTINE INIPO2(FRONT,LFRO,NP,NBRINT,AUX,COOR,POIDS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES H LOCAUX DES POINTS FRONTALIERS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1989
C  ...................................................................
      INTEGER FRONT(2,LFRO)
      DIMENSION COEF(2,2)
      REAL   POIDS(*),AUX(*),COOR(2,*)
      COMMON/BOITEV/XMIN,XMAX,YMIN,YMAX,COEF
  100 FORMAT(' ** INIPO2 : DISTANCE MINI POUR UNE ARETE ',E15.7)        #F
C 100 FORMAT(' ** INIPO2 : DISTANCE MINI FOR THE EDGES ',E15.7)         #GB
C     ---------------------------------------------------------
C     ------   CALCUL DES POIDS                        --------
C     ---------------------------------------------------------
      DO 1 I=5,NP
         AUX(I) = 0.
    1 CONTINUE
      IF ( NBRINT .GT. 0 ) THEN
         DO 2 I=1,NBRINT
            K = NP - 8 - NBRINT + I
            AUX(I) = POIDS(K-4)
    2    CONTINUE
      END IF
      DO 3 I=5,NP
         POIDS(I) = 0.0
    3 CONTINUE
      DMIN = 1.E+20
C     ---------------------------------------------------------
C     ------      LE POIDS DES POINTS INTERNES FIXES     ------
C     ---------------------------------------------------------
      IF ( NBRINT .GT. 0 ) THEN
         DO 4 I=1,NBRINT
            K =  NP - 8 - NBRINT + I
            POIDS(K) = AUX(I) * COEF(1,1)
            AUX(I) = 0.
            AUX(K) = 1.
    4    CONTINUE
      END IF
C     ---------------------------------------------------------
C     ------      LE POIDS DES POINTS DES FACES DONNEES  ------
C     ---------------------------------------------------------
      DO 6 I=1,LFRO
         IS1 = FRONT(1,I)
         IS2 = FRONT(2,I)
C        ------       DISTANCE D1 : P1 A P2
         DIST = 0
         DO 5 J=1,2
            DIST = DIST + ( COOR(J,IS2) - COOR(J,IS1) )**2
    5    CONTINUE
         DIST = SQRT(DIST)
         DMIN = MIN( DMIN,DIST )
C
         AUX(IS1) = AUX(IS1) + 1
         AUX(IS2) = AUX(IS2) + 1
C        ------       POIDS AUX 2 SOMMETS : MOYENNE DES D
         POIDS(IS1) = POIDS(IS1) + DIST
         POIDS(IS2) = POIDS(IS2) + DIST
    6 CONTINUE
C
      DO 7 I=5,NP
         IF ( AUX(I) .EQ. 0 ) THEN
            POIDS(I) = 0.0
         ELSE
            POIDS(I) = POIDS(I) / AUX(I)
         END IF
    7 CONTINUE
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      IF ( IMPRE .GE. 4 ) THEN
         WRITE(IMPRIM,100) DMIN
      END IF
C
      END
