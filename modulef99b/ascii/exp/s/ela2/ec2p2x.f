      SUBROUTINE EC2P2X(NOTELM,NOTELF,X,Y,SURM,LSURM,SURF,LSURF,
     +                  NDSDE,NOPTIO,NDSM,NOTELA,SIGMA,DSIGMA,LVECT,
     +                  IJT,XAR,YAR,DELTA,ES,E,ALF,DFINV,
     +                  S,DFIDP,EDFP,XX,YY)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---    AU BARYCENTRE DE CHAQUE TRIANGLE ( NOTEL = 1, 2, -1, -2 )
C          AUX 3 SOMMETS DE CHAQUE TRIANGLE ( NOTEL = 3, 4, -3, -4 )
C          INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C   PARAMETRES : VOIR BROCHURE 95
C   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :     A.PERRONNET . LAN189 . PL GEORGE . INRIA .
C                    S.DINARI    . INRIA .
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      INTEGER NOTELM(LVECT,*),NOTELF(LVECT,*)
      REAL X(LVECT,*),Y(LVECT,*),XX,YY,SIGMA(LVECT,*)
      DOUBLE PRECISION SURM(LSURM,LVECT),SURF(LSURF,LVECT),
     +                 DSIGMA(LVECT,*),XAR,YAR,DELTA,
     +                 E,ES,ALF(3,LVECT),DFINV(LVECT,2,2),
     +                 S(LVECT),DFIDP(LVECT,2,6),EDFP(LVECT,3,6),
     +                 DP(2,6,4)
      DIMENSION XAR(LVECT,3),YAR(LVECT,3),DELTA(LVECT),XX(LVECT,3),
     +       YY(LVECT,3),E(6,LVECT),ES(6,LVECT),
     +       IJT(12),IP(3),IBLT(6,2)
C
      COMMON/THELA0/IN1,INDICS,INDICE,INDICP,MWW(1020)
C
      DATA IP/ 2, 3, 1/
      DATA IBLT/ 1, 2, 4, 4, 5, 6, 4, 5, 6, 2, 3, 5/
      DATA DP/ 2*-1.D+00 , 1.D+00, 2*0.D00 , 1.D+00, 0.D00 ,
     +         -4.D+00 , 2*4.D+00 , -4.D+00 , 0.D00,
     +         2*-3.D+00 , -1.D+00 , 2*0.D+00 , -1.D+00 , 4.D+00 ,
     +         4*0.D+00 , 4.D+00 ,
     +         2*1.D+00 , 3.D+00 , 2*0.D+00 , -1.D+00 , 2*-4.D+00 ,
     +         0.D+00 , 4.D+00 , 2*0.D+00 ,
     +         2*1.D+00 , -1.D+00 , 2*0.D+00 , 3.D+00 , 2*0.D+00 ,
     +         4.D+00 , 0.D+00 , 2*-4.D+00/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      IF (INDICS .NE. 1) THEN
         DO 1 I = 1, 3
         DO 1 LV = 1, LVECT
            XAR (LV,I) = DBLE(X(LV,IP(I))) - DBLE(X(LV,I)) 
            YAR (LV,I) = DBLE(Y(LV,IP(I))) - DBLE(Y(LV,I))
    1    CONTINUE
         DO 3 LV = 1, LVECT
            DELTA(LV) = XAR(LV,3)*YAR(LV,1) - XAR(LV,1)*YAR(LV,3) 
 3       CONTINUE
         INDICS = 1
      ENDIF
C
      IF (INDICE .NE. 1) THEN
         MOTEL = NOTELM(1,1)
         IF ( MOTEL .GT. 0 ) THEN
            MOTEL= MOD(MOTEL,20)
            IF ( MOTEL .GE. 3 ) MOTEL = MOTEL - 2
         END IF
         LOPT = MOTEL
         IF ( ABS(NOTELM(1,1)) .GE. 20 ) THEN 
            DO 12 LV = 1, LVECT
               XX(LV,1) =  ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
               YY(LV,1) =  ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
   12          CONTINUE
            NCOMP = 2
            LVAL1  = 1
            NPI = 1
            IF ( NOTELM(1,1) .LE. 0 ) NCOMP = 6
            CALL SPUVEL('ELAS',NDSDE,XX,YY,N,LVAL1,NCOMP,LVECT,SURM,NPI)
         ENDIF
         CALL EN2ELA(LOPT,SURM,E,LVECT)
         CALL TRTATA(E,ES,6*NBREMO*LVECT)
         INDICE = 1
      ENDIF
C     -- DEUXIEME PARTIE DU TABLEAU
C
      IF (NOTELA .GE. 3) THEN
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES AUX TROIS SOMMETS
C     -----------------------------------------------------
C
         DO 20 I = 1,3
         DO 20 LV = 1,LVECT
            SIGMA(LV,(I*2)-1) = X(LV,I)
            SIGMA(LV,I*2) = Y(LV,I)
 20     CONTINUE
C
C     IPOINT = 1     CALCUL AU BARYCENTRE
C     IPOINT = 2,3,4 CALCUL AUX TROIS SOMMETS
C
        IPOINT = 2
        NBSOM  = 3
        IFIN = 4
C
      ELSE
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES AU BARYCENTRE
C     -------------------------------------------------
C
        DO 21 LV = 1,LVECT
           SIGMA(LV,1) = ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.D+00
           SIGMA(LV,2) = ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.D+00
 21     CONTINUE
C
        IPOINT = 1
        NBSOM  = 1
        IFIN = 1
C
      ENDIF
C
      DO 14 LV = 1, LVECT
         DO 14 J=1,6
            E(J,LV) = ES(J,LV) * NBSOM / (3.D0 * DELTA(LV))
   14 CONTINUE
C
C
C     -- TROISIEME PARTIE DU TABLEAU
C
C  CALCUL DE DFINV  L INVERSE DE DF
C
      DO 25 LV = 1,LVECT
         DFINV(LV,1,1) = - YAR(LV,3)
         DFINV(LV,1,2) = - YAR(LV,1)
         DFINV(LV,2,1) =   XAR(LV,3)
         DFINV(LV,2,2) =   XAR(LV,1)
 25   CONTINUE
C
      NDECAL = 0
C
      DO 30 IIP = IPOINT, IFIN
      DO 31 IB = 1, 2
C  CALCUL DE DFINV*DP
C
      DO 26 I=1,2
      DO 26  J=1,6
         DO 33 LV = 1, LVECT
            S(LV) = 0.D+00
            DO 27 L=1,2
                S(LV) = S(LV) + DFINV(LV,I,L)*DP(L,J,IIP)
 27          CONTINUE
             DFIDP(LV,I,J) = S(LV)
 33      CONTINUE
 26   CONTINUE
C
C   CALCUL DE E*D
C
C  CALCUL DE ED * DFIDP PAR BLOC
C
      DO 36 J=1,6
         DO 36 I=1,3
            DO 37 LV=1,LVECT
               S(LV) = 0.D+00
               DO 38 L=1,2
                  KK = IBLT(3 * (L-1) + I,IB)
                  S(LV) = S(LV) + E(KK,LV)*DFIDP(LV,L,J)
 38            CONTINUE
               EDFP(LV,I,J) = S(LV)
 37         CONTINUE
 36      CONTINUE
C
C  CALCUL DE DSIGMA
C   1.  GESTION DES 2 BLOCS
C   2.  PASSAGE AU RANGEMENT PAR D.L.
C
         DO 40 J=1,6
         DO 40 I=1,3
            J1 = J + (IB-1)*6
            KK = 3 * ( IJT(J1) -1 ) + I + NDECAL
            DO 41 LV=1,LVECT
              DSIGMA(LV,KK) = EDFP(LV,I,J)
 41         CONTINUE
 40      CONTINUE
 31      CONTINUE
         NDECAL = NDECAL + 36
 30   CONTINUE
C
C
C     LES CONTRAINTES INITIALES
C     -------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .GE. 3 ) THEN

         IF(IABS(NOTELF(1,1)) .GE. 20) THEN
            DO 50 IPP=1, NBSOM
            DO 50 LV=1,LVECT
               XX(LV,IPP)     = SIGMA(LV,(IPP*2)-1)
               YY(LV,IPP)     = SIGMA(LV,IPP*2)
 50         CONTINUE
            ZZ = 0.
            NCOMP  = 3
            CALL SPUVEL('SIGM',NDSDE,XX,YY,ZZ,NDSM,NCOMP,LVECT,
     &                SURF,IPOINT)
C     &                SURF(12*NDSM+1,1),IPOINT)
         END IF
         KK = NDECAL
C
C     RANGER SIG0 DANS DSIGMA
C     ----------------------
         DO 53 IPP = 1, NBSOM
         DO 53 J=1,3
         DO 53 N=1,NDSM
            K1 =  NDSM * ((J-1) + 3*(IPP-1)) + N
            DO 54 LV=1,LVECT
               DSIGMA(LV,KK+K1) = SURF(12*NDSM + K1, LV )
 54         CONTINUE
 53      CONTINUE
         NDECAL = NDECAL + NBSOM*NDSM*3
      ENDIF
C
C
C     LES CONTRAINTES THERMIQUES
C     --------------------------
      IF ( NOPTIO .EQ. 4 ) RETURN
C
      IF (INDICP .NE. 0) THEN
         IF ( IABS( NOTELM(1,1) ) .GE. 20 ) THEN
              N      = 0
              DO 55 LV=1,LVECT
                 XX(LV,1)  = ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
                 YY(LV,1)  = ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
 55           CONTINUE
              LVAL1  = 1
              NCOMP = 3
              NPI = 1
              CALL SPUVEL('DILA',NDSDE,XX,YY,N,LVAL1,NCOMP,LVECT,
     &             SURM(7,1),NPI)
         ENDIF
         IF (NOTELM(1,1) .LT. 0) THEN
C          CAS ANISOTROPE
           DO 56 LV=1,LVECT
              ALF(1,LV) = SURM(7,LV)
              ALF(2,LV) = SURM(8,LV)
              ALF(3,LV) = SURM(9,LV)
 56        CONTINUE
         ELSE
C          CAS ISOTROPE
           DO 57 LV=1,LVECT
              ALF(1,LV) = SURM(7,LV)
              ALF(2,LV) = 0
              ALF(3,LV) = ALF(1,LV)
 57        CONTINUE
         ENDIF
         INDICP = 1
      ENDIF
C
C     SIGMA(TETA) = - (E) * (ALF) * (P) (X,Y)
C     DFIDP = (E) * (ALF)
C
      DO 59 LV=1,LVECT
         DFIDP(LV,1,1) = - ( ES(1,LV)*ALF(1,LV) + ES(2,LV)*ALF(3,LV) 
     &                 + ES(4,LV)*ALF(2,LV) )
         DFIDP(LV,1,2) = - ( ES(2,LV)*ALF(1,LV) + ES(3,LV)*ALF(3,LV) 
     &                 + ES(5,LV)*ALF(2,LV) )
         DFIDP(LV,1,3) = - ( ES(4,LV)*ALF(1,LV) + ES(5,LV)*ALF(3,LV) 
     &                 + ES(6,LV)*ALF(2,LV) )
 59      CONTINUE
C
C     DFIDP * P => EDFP
C
      KK = NDECAL
      IF ( NOTELA .GE. 3 ) THEN
C        CONTRAINTES AUX TROIS SOMMETS
         DO 60 IPP = 1, 3
            DO 61 I=1,3
            DO 61 J=1,6
            DO 61 LV = 1, LVECT
               EDFP(LV,I,J)   = 0.
 61         CONTINUE
            DO 62 I=1,3
            DO 62 LV = 1, LVECT
               EDFP(LV,I,IPP) = DFIDP(LV,1,I)
 62         CONTINUE
C
C     RANGER LE RESULTAT DANS DSIGMA
C     -----------------------------
            DO 63 I=1,3
            DO 63 J=1,6
               KKT = KK + 3 * (J - 1) + I + 18 * (IPP-1)
               DO 64 LV = 1,LVECT
                  DSIGMA(LV,KKT) = EDFP(LV,I,J)
 64            CONTINUE
 63         CONTINUE
 60      CONTINUE
C
      ELSE
C       CONTRAINTES AU BARYCENTRE
         DO 65 I=1,3
         DO 65 J=1,3
            DO 66 LV = 1,LVECT
               EDFP(LV,I,J)   = -DFIDP(LV,1,I)/9.
               EDFP(LV,I,J+3) =  4.*DFIDP(LV,1,I)/9.
 66         CONTINUE
 65      CONTINUE
C
C     RANGER LE RESULTAT DANS DSIGMA
C     -----------------------------
         DO 67 I=1,3
         DO 67 J=1,6
            KKT = KK + 3 * (J - 1) + I
            DO 68 LV = 1,LVECT
               DSIGMA(LV,KKT) = EDFP(LV,I,J)
 68            CONTINUE
 67      CONTINUE
C
      ENDIF
C
      END
