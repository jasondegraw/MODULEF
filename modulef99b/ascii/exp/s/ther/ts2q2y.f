       SUBROUTINE TS2Q2Y(NBPOL,NPI,POIDS,POL,DP,NOTEL,NDSDE,
     +                   X,Y,SUR,ARET,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( THERMIQUE )
C    ---    ELEMENT : LAGRANGE Q2
C    PARAMETRES D'ENTREE :  VOIR TS2P1D
C    -------------------
C    NBPOL  : NOMBRE DE POLYNOME DE BASE ( 9 )
C    NPI    : NOMBRE DE POINTS D INTEGRATION ( 9 )
C    POIDS  : LES POIDS DE LA FORMULE D INTEGRATION
C    POL    : VALEURS DES POLYNOMES AUX POINTS D I.N.
C    DP     : IDEM POUR LES DERIVES DES POLYNOMES
C    PARAMETRE RESULTAT :
C    -------------------
C    BE     : BE(NDSM,9) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :   B CARDOT  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DIMENSION SUR(NDSM,*),BE(NDSM,*),ARET(NDSM,*),POIDS(*),
     +          POL(9,*),DP(2,9,*)
      INTEGER NOREF(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,DELTA(9),F11(9),F12(9),F21(9),
     +              F22(9),DESUR(3),POIDA(3),NXY(969)
C
C      --  INTEGRATION : TERMES SURFACIQUES
C
C      --   CALCUL DE DELTA AUX NPI NOEUDS
C
      IF ( INDICS .LE. 0 ) THEN
         CALL TRANS(X,Y,F11,F12,F21,F22,DELTA)
         INDICS = 1
      END IF
C
      DO 1 N=1,NDSM
         DO 1 I=1,9
            BE(N,I) = 0.D+00
    1 CONTINUE
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
            DO 4 K=1,9
               XG = 0.
               YG = 0.
               DO 2 J=1,4
                  XG = XG + POL(J,K) * X(J)
                  YG = YG + POL(J,K) * Y(J)
    2          CONTINUE
               DO 3 J=1,4
                  M = J
                  MP1 = J + 1
                  IF ( J .EQ. 4 ) MP1 = 1
                  XM = ( X(M) + X(MP1) ) / 2.
                  YM = ( Y(M) + Y(MP1) ) / 2.
                  XG = XG + POL(J+4,K) * XM
                  YG = YG + POL(J+4,K) * YM
    3          CONTINUE
               XM     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
               YM     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
               XG = XG + POL(9,K) * XM
               YG = YG + POL(9,K) * YM
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SUR(1,K))
    4       CONTINUE
      END IF
C
      DO 9 N=1,NDSM
C
         DO 8 J=1,NBPOL
            SX = 0.D0
            DO 7 K=1,NPI
               SX = SX + POIDS(K) * DELTA(K) * POL(J,K) * SUR(N,K)
    7       CONTINUE
            BE(N,J) = SX
    8    CONTINUE
    9 CONTINUE
C
C   --  INTEGRATION : TERMES DE BORD  ----
C
      POIDA(1) = 1./6.
      POIDA(2) = POIDA(1)
      POIDA(3) = 4. * POIDA(1)
      IF( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 20 K=1,3
               KK = K
               IF ( K .EQ. 3 ) THEN
                 XG = (X(1)+X(2))/2
                 YG = (Y(1)+Y(2))/2
               ELSE
                 XG = X(KK)
                 YG = Y(KK)
               ENDIF
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(1),XG,YG,N,LONG,ARET(1,K))
   20       CONTINUE
         END IF
         DEL = SQRT((X(1)-X(2))**2+(Y(1)-Y(2))**2)
         DESUR(1)=DEL*POIDA(1)
         DESUR(2)=DEL*POIDA(2)
         DESUR(3)=DEL*POIDA(3)
         DO 11 N=1,NDSM
            BE(N,1 ) = BE(N,1 ) + DESUR(1)*ARET(N,1)
            BE(N,2 ) = BE(N,2 ) + DESUR(2)*ARET(N,2)
            BE(N,5 ) = BE(N,5 ) + DESUR(3)*ARET(N,3)
   11    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 30 K=1,3
               KK = K + 1
               IF ( K .EQ. 3 ) THEN
                 XG = (X(2)+X(3))/2
                 YG = (Y(2)+Y(3))/2
               ELSE
                 XG = X(KK)
                 YG = Y(KK)
               ENDIF
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(2),XG,YG,N,LONG,ARET(1,K+3))
   30       CONTINUE
         END IF
         DEL = SQRT((X(3)-X(2))**2+(Y(3)-Y(2))**2)
         DESUR(1)=DEL*POIDA(1)
         DESUR(2)=DEL*POIDA(2)
         DESUR(3)=DEL*POIDA(3)
         DO 14 N=1,NDSM
            BE(N,2 ) = BE(N,2 ) + DESUR(1)*ARET(N,4)
            BE(N,3 ) = BE(N,3 ) + DESUR(2)*ARET(N,5)
            BE(N,6 ) = BE(N,6 ) + DESUR(3)*ARET(N,6)
   14    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 40 K=1,3
               KK = K + 2
               IF ( K .EQ. 3 ) THEN
                 XG = (X(3)+X(4))/2
                 YG = (Y(3)+Y(4))/2
               ELSE
                 XG = X(KK)
                 YG = Y(KK)
               ENDIF
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(3),XG,YG,N,LONG,ARET(1,K+6))
   40       CONTINUE
         END IF
         DEL = SQRT((X(3)-X(4))**2+(Y(3)-Y(4))**2)
         DESUR(1)=DEL*POIDA(1)
         DESUR(2)=DEL*POIDA(2)
         DESUR(3)=DEL*POIDA(3)
         DO 17 N=1,NDSM
            BE(N,3 ) = BE(N,3 ) + DESUR(1)*ARET(N,7)
            BE(N,4 ) = BE(N,4 ) + DESUR(2)*ARET(N,8)
            BE(N,7 ) = BE(N,7 ) + DESUR(3)*ARET(N,9)
   17    CONTINUE
      END IF
C
      IF( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTEL(5)) .GE. 20 ) THEN
            DO 50 K=1,3
               KK = K + 3
               IF (KK .EQ. 5) KK = 1
               IF ( K .EQ. 3 ) THEN
                 XG = (X(1)+X(4))/2
                 YG = (Y(1)+Y(4))/2
               ELSE
                 XG = X(KK)
                 YG = Y(KK)
               ENDIF
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(4),XG,YG,N,LONG,ARET(1,K+9))
   50       CONTINUE
         END IF
         DEL = SQRT((X(1)-X(4))**2+(Y(1)-Y(4))**2)
         DESUR(1)=DEL*POIDA(1)
         DESUR(2)=DEL*POIDA(2)
         DESUR(3)=DEL*POIDA(3)
         DO 21 N=1,NDSM
            BE(N,4 ) = BE(N,4 ) + DESUR(1)*ARET(N,10)
            BE(N,1 ) = BE(N,1 ) + DESUR(2)*ARET(N,11)
            BE(N,8 ) = BE(N,8 ) + DESUR(3)*ARET(N,12)
   21    CONTINUE
      END IF
      END
