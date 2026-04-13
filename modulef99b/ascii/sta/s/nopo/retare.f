      SUBROUTINE RETARE(M,NP,ARETG,NA,GEO6,XYZG,NDIM,NBFRON,
     +                  NNFRON,FONINT,FFRONT)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CONSTRUIRE LE TABLEAU XYZG POUR LES POINTS DES ARETES
C     ---   ( S.P. DE RETRIN 1989 )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --
C         GEO6   : TABLEAU 6 DE LA S.D. GEOM
C         NP     : NOMBRE DE SOMMETS GROSSIERS
C         NA     : NOMBRE D'ARETES DONNEES
C         ARETG  : TABLEAU DES ARETES
C         *FRON* : FONCTION DESCRIPTIVE DES FRONTIERES ( NDIM = 2 )
C     OUT :
C     ---
C         XYZG   : LES COORDONNEES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1989
C     .................................................................
      INTEGER M(*)
      REAL GEO6(NDIM,*),XYZG(3,*),DIFF(3),XYZ(3)
      INTEGER ARETG(NA,*),NNFRON(*)
      LOGICAL FONINT
      EXTERNAL FFRONT
C     -----------------------------------------------------------------
C     ------                      LES SOMMETS                    ------
C     -----------------------------------------------------------------
      DO 1 I=1,NP
         XYZG(1,I) = GEO6(1,I)
         XYZG(2,I) = GEO6(2,I)
         IF ( NDIM .EQ. 2 ) THEN
            XYZG(3,I) = 0.
         ELSE
            XYZG(3,I) = GEO6(3,I)
         END IF
    1 CONTINUE
C     -----------------------------------------------------------------
C     ------              LES POINTS DES ARETES                  ------
C     -----------------------------------------------------------------
      DO 9 INA=1,NA
         IEX1   = ARETG(INA,1)
         IEX2   = ARETG(INA,2)
         NPO    = ARETG(INA,4)
         NREF   = ARETG(INA,5)
         NUMLIB = ARETG(INA,6)
         INDIC  = 0
         IF ( NDIM .EQ. 2 ) THEN
            DO 2 I=1,NBFRON
               IF ( NREF .EQ. NNFRON(I) ) THEN
                  INDIC = NNFRON(I)
                  GO TO 3
               END IF
    2       CONTINUE
         END IF
    3    CONTINUE
         DO 4 K=1,3
            DIFF(K) = XYZG(K,IEX2) - XYZG(K,IEX1)
            DIFF(K) = DIFF(K) / ( NPO + 1.)
    4    CONTINUE
         IF ( NPO .GT. 0 ) THEN
            DO 8 J=1,NPO
               DO 5 K=1,3
                  XYZ(K) = XYZG(K,IEX1) + J * DIFF(K)
    5          CONTINUE
               IF ( INDIC .NE. 0 ) THEN
                  XYZG(3,NUMLIB) = 0.
                  CALL PROJE2(M,XYZG(1,NUMLIB),XYZG(2,NUMLIB),
     +                 XYZG(1,IEX1),XYZG(2,IEX1),XYZG(1,IEX2),
     +                 XYZG(2,IEX2),XYZ(1),XYZ(2),INDIC,FFRONT,
     +                 INA,FONINT)
               ELSE
                  DO 7 K=1,3
                     XYZG(K,NUMLIB) = XYZ(K)
    7             CONTINUE
               END IF
               NUMLIB = NUMLIB + 1
    8       CONTINUE
         END IF
    9 CONTINUE
      END
