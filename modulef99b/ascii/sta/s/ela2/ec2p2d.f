      SUBROUTINE EC2P2D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURM,LSURM,SURF,LSURF,NOPTIO,NDSM,
     +                  NSIGMA,SIGMAE,DSIGMA)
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
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SURM(*),SURF(*),DSIGMA(*),DELTA,DELT,
     +                 X32,X21,X31,Y32,Y21,Y31,E,ES,ED1,EAP
     +                 S,ED,EDFP,DP,DFINV,DFIDP,CONST,ALF
      DIMENSION NSIGMA(10),SIGMAE(*),IJT(12),DP(2,6,4),NOTELM(*),
     +          NOTELF(*),CONST(3),ALF(3)
      COMMON/THELA0/IN1,INDICS,INDICE,INDICP,X21,X31,Y21,Y31,X32,Y32,
     +              DELTA,ES(6),E(6),ED(6),EDFP(3,6),DFINV(2,2),
     +              DFIDP(2,6),ED1(3),EAP(3,6),NWW(878)
      DATA IJT/ 1, 3, 5, 7, 9, 11, 2, 4, 6, 8, 10, 12/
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
      NMMAST = 12 + 36*NBREMO
      I=1
      NOTELA = IABS(NOTELM(1))
      NOTELA = MOD(NOTELA,20)
      IF (NOTELA.GE.3) THEN
          NMMAST = 16 + 108*NBREMO
          I=3
      ENDIF
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 2) NMMAST = NMMAST+18*NBREMO*I
      IF (NOPTIO .GE. 3) NMMAST = NMMAST + 3*NBREMO*I*NDSM
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 1
      LSURM  = 6*NBREMO
      LSURF  = 6*NBREMO * NDSM
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 2) LSURM = LSURM + 3*NBREMO
      IF (NOPTIO .GE. 3) LSURF = LSURF + 3*NBREMO*I*NDSM
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 X21 = DBLE(X(2)) - DBLE(X(1))
      X31 = DBLE(X(3)) - DBLE(X(1))
      Y21 = DBLE(Y(2)) - DBLE(Y(1))
      Y31 = DBLE(Y(3)) - DBLE(Y(1))
      X32 = DBLE(X(3)) - DBLE(X(2))
      Y32 = DBLE(Y(3)) - DBLE(Y(2))
      DELTA  = X21*Y31 - X31*Y21
      INDICS = 1
C
    4 IF(INDICE) 5,5,10
    5 MOTEL = NOTELM(1)
      IF ( MOTEL .GT. 0 ) THEN
         MOTEL = MOD(MOTEL,20)
         IF ( MOTEL.GT.2 ) MOTEL = MOTEL- 2
      END IF
      LOPT = MOTEL
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XX =  ( X(1) + X(2) + X(3) ) / 3.
         YY =  ( Y(1) + Y(2) + Y(3) ) / 3.
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTELM(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SURM)
      END IF
      CALL E72ELA(LOPT,SURM,E)
      INDICE = 1
      CALL TRTATA(E,ES,6*NBREMO)
   10 CONTINUE
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES
C     -- PREMIERE PARTIE DU TABLEAU
      NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 12
      NSIGMA(4) = 2
      NSIGMA(5) = 2
      NSIGMA(6) = 1
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 3
      NSIGMA(9) = 12
      NSIGMA(10)= NOPTIO
C
      IF(NOTELA.GE.3) GO TO 100
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES AU BARYCENTRE
C     -------------------------------------------------
C
C     -- DEUXIEME PARTIE DU TABLEAU
      SIGMAE(1) = ( X(1) + X(2) + X(3) ) / 3.D+00
      SIGMAE(2) = ( Y(1) + Y(2) + Y(3) ) / 3.D+00
C
C     -- TROISIEME PARTIE DU TABLEAU
C
      DO 11 J=1,6
      E(J) = ES(J) / (3.D+00 * DELTA)
   11 CONTINUE
C
C     IPOINT = 1     CALCUL AU BARYCENTRE
C     IPOINT = 2,3,4 CALCUL AUX TROIS SOMMETS
C
      IPOINT = 1
      GO TO 102
  100 CONTINUE
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES AUX TROIS SOMMETS
C     -----------------------------------------------------
C
C     -- PREMIERE PARTIE DU TABLEAU
      NSIGMA( 3) = 16
      NSIGMA( 6) = 3
C
C     -- DEUXIEME PARTIE DU TABLEAU
      SIGMAE(1) = X(1)
      SIGMAE(2) = Y(1)
      SIGMAE(3) = X(2)
      SIGMAE(4) = Y(2)
      SIGMAE(5) = X(3)
      SIGMAE(6) = Y(3)
C
C     -- TROISIEME PARTIE DU TABLEAU
      DO 101 J=1,6
      E(J) = ES(J) /  DELTA
  101 CONTINUE
      IPOINT = 2
  102 CONTINUE
C
C  CALCUL DE DFINV  L INVERSE DE DF
C
      DFINV(1,1) =  Y31
      DFINV(1,2) = -Y21
      DFINV(2,1) = -X31
      DFINV(2,2) =  X21
C
      NDECAL = 0
  103 CONTINUE
C
C  CALCUL DE DFINV*DP
C
      DO 13 I=1,2
         DO 13  J=1,6
            S = 0.D+00
            DO 12 L=1,2
               S = S + DFINV(I,L)*DP(L,J,IPOINT)
   12       CONTINUE
         DFIDP(I,J) = S
   13 CONTINUE
C
C   CALCUL DE E*D
C
      I1 = 1
      I2 = 2
      I3 = 4
      I4 = 4
      I5 = 5
      I6 = 6
      IBLOC = 1
      GO TO 15
   14 CONTINUE
C
      I1 = 4
      I2 = 5
      I3 = 6
      I4 = 2
      I5 = 3
      I6 = 5
      IBLOC = 2
C
   15 CONTINUE
      ED(1) = E(I1)
      ED(2) = E(I2)
      ED(3) = E(I3)
      ED(4) = E(I4)
      ED(5) = E(I5)
      ED(6) = E(I6)
C
C  CALCUL DE ED * DFIDP PAR BLOC
C
      DO 17 J=1,6
         DO 17 I=1,3
            S = 0.D+00
            DO 16 L=1,2
               KK = 3 * (L-1) + I
               S = S + ED(KK)*DFIDP(L,J)
   16       CONTINUE
            EDFP(I,J) = S
   17 CONTINUE
C
C  CALCUL DE DSIGMA
C   1.  GESTION DES 2 BLOCS
C   2.  PASSAGE AU RANGEMENT PAR D.L.
C
      DO 18 J=1,6
         DO 18 I=1,3
            J1 = J
            IF ( IBLOC .EQ. 2) J1 = J + 6
            KK = 3 * ( IJT(J1) -1 ) + I +  NDECAL
            DSIGMA(KK) = EDFP(I,J)
   18 CONTINUE
      GO TO (14,19),IBLOC
   19 CONTINUE
      IF(IPOINT.EQ.1) GO TO 104
      IF(IPOINT.EQ.4) GO TO 104
      IPOINT = IPOINT + 1
      NDECAL = NDECAL + 36
      GO TO 103
  104 CONTINUE
C     LES CONTRAINTES INITIALES
C     -------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 106
      IF ( NOTELA .GE. 3 ) GO TO 105
C     CONTRAINTES AU BARYCENTRE
      KK=42
      IF(IABS(NOTELF(1)) .GE. 20) THEN
         XX     = SIGMAE(11)
         YY     = SIGMAE(12)
         NCOMP  = 3
         CALL SPSIGM(NDSDE,XX,YY,Z,NDSM,NCOMP,SURF(12*NDSM+1))
      END IF
C
C     RANGER SIG0 DANS DSIGMA
C     ----------------------
      DO 20 J=1,3
         DO 20 N=1,NDSM
             K1 =  NDSM * (J-1) + N
             DSIGMA(KK+K1) = SURF(12*NDSM + K1 )
   20 CONTINUE
      KK = KK + K1
      GOTO 106
C     CONTRAINTES AU TROIS SOMMETS
  105 CONTINUE
      KK=116
      IF(IABS(NOTELF(1)) .GE. 20) THEN
         DO 22 I=1,3
            XX     = X(I)
            YY     = Y(I)
            NCOMP  = 3
            CALL SPSIGM(NDSDE,XX,YY,Z,NDSM,NCOMP,
     +                  SURF(NDSM*(12+3*(I-1))+1))
   22 CONTINUE
      END IF
C
C     RANGER SIG0 DANS DSIGMA
C     ----------------------
      DO 23 I=1,3
         DO 23 J=1,3
            DO 23 N=1,NDSM
               K1 =  NDSM * ((J-1) +3*(I-1)) + N
               DSIGMA(KK+K1) = SURF(12*NDSM + K1 )
   23 CONTINUE
      KK = KK + K1
C
C     LES CONTRAINTES THERMIQUES
C     --------------------------
  106 CONTINUE
      IF ( NOPTIO .EQ. 4 ) RETURN
      IF (NOTELM(1) .LT. 0) THEN
C       CAS ANISOTROPE
        ALF(1) = SURM(7)
        ALF(2) = SURM(8)
        ALF(3) = SURM(9)
      ELSE
C       CAS ISOTROPE
        ALF(1) = SURM(7)
        ALF(2) = 0
        ALF(3) = ALF(1)
      ENDIF
      IF ( IABS( NOTELM(1) ) .LT. 20 ) GO TO 25
         IF ( INDICP .NE. 0 ) GO TO 26
         XX  = (X(1)+X(2)+X(3))/3.
         YY  = (Y(1)+Y(2)+Y(3))/3.
         LONG   = 1
         CALL SPDILA(NDSDE,XX,YY,Z,LONG,LONG,ALF)
   25 CONTINUE
      INDICP = 1
   26 CONTINUE
C
C     SIGMA(TETA) = - (E) * (ALF) * (P) (X,Y)
C     ED1 = (E) * (ALF)
C
      ED1(1) = - ( ES(1)*ALF(1) + ES(2)*ALF(3) + ES(4)*ALF(2) )
      ED1(2) = - ( ES(2)*ALF(1) + ES(3)*ALF(3) + ES(5)*ALF(2) )
      ED1(3) = - ( ES(4)*ALF(1) + ES(5)*ALF(3) + ES(6)*ALF(2) )
C
C     ED1 * P => EAP
C
      IF ( NOTELA .GE. 3 ) GO TO 107
C     CONTRAINTES AU BARYCENTRE
      DO 27 I=1,3
         CONST(I) = ED1(I)/9.
   27 CONTINUE
         DO 28 I=1,3
            DO 28 J=1,3
            EAP(I,J)   = -CONST(I)
            EAP(I,J+3) =  CONST(I)*4.
   28 CONTINUE
C
C     RANGER LE RESULTAT DANS DSIGMA
C     -----------------------------
      DO 29 I=1,3
         DO 29 J=1,6
            KKT = KK + 3 * (J - 1) + I
            DSIGMA(KKT) = EAP(I,J)
   29 CONTINUE
      GOTO 108
  107 CONTINUE
C     CONTRAINTES AUX TROIS SOMMETS
      DO 33 K=1,3
         DO 30 I=1,3
            DO 30 J=1,6
            EAP(I,J)   = 0.
   30 CONTINUE
         DO 31 I=1,3
            EAP(I,K) = ED1(I)
   31 CONTINUE
C
C     RANGER LE RESULTAT DANS DSIGMA
C     -----------------------------
      DO 32 I=1,3
         DO 32 J=1,6
            KKT = KK + 3 * (J - 1) + I + 18 * (K-1)
            DSIGMA(KKT) = EAP(I,J)
   32 CONTINUE
   33 CONTINUE
  108 CONTINUE
      END
