      SUBROUTINE EC2Q1D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURM,LSURM,SURF,LSURF,NOPTIO,NDSM,
     +                  NSIGMA,SIGMAE,DSIGMA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---    AU BARYCENTRE DE CHAQUE QUADRANGLE
C          INTERPOLATION LAGRANGE DEGRE 1 SUR UN QUADRANGLE DROIT
C   PARAMETRES : VOIR BROCHURE 95
C   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :    D.BEGIS   INRIA 954 90 20    JANVIER 1980
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SURM(*),SURF(*),DSIGMA(*),DELTA,DELT,E,ES,ALF(3),
     +                 X21,Y21,X31,Y31,X32,Y32,X41,Y41,X43,Y43,X42,Y42,
     +                 ED1,EAP,NW1
      DIMENSION NSIGMA(10),SIGMAE(2),NOTELM(*),NOTELF(*)
      COMMON/THELA0/IN1,INDICS,INDICE,INDICP,X21,Y21,X31,Y31,X32,Y32,
     +              X41,Y41,X42,Y42,X43,Y43,NW1(4),ES(6),E(6),ED1(3),
     +              EAP(3,4),NWW(934)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 12+24*NBREMO
      IF (NOPTIO .EQ.3 .OR. NOPTIO .EQ. 4) NMMAST =NMMAST+3*NBREMO*NDSM
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 2) NMMAST = NMMAST + 12*NBREMO
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
   1  NINDI  = 1
      LSURM  = 6*NBREMO
      IF (NOPTIO .EQ. 3  .OR.  NOPTIO .EQ. 2) LSURM = LSURM + 3*NBREMO
      LSURF = 8*NBREMO * NDSM
      IF (NOPTIO .GE. 3 ) LSURF = LSURF + 3*NBREMO * NDSM
      RETURN
    2 IF(INDICS) 3,3,4
    3 X21  = DBLE(X(2)) - DBLE(X(1))
      Y21  = DBLE(Y(2)) - DBLE(Y(1))
      X31  = DBLE(X(3)) - DBLE(X(1))
      Y31  = DBLE(Y(3)) - DBLE(Y(1))
      X42  = DBLE(X(4)) - DBLE(X(2))
      Y42  = DBLE(Y(4)) - DBLE(Y(2))
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2))
      X43  = DBLE(X(4)) - DBLE(X(3))
      Y43  = DBLE(Y(4)) - DBLE(Y(3))
      X41  = DBLE(X(4)) - DBLE(X(1))
      Y41  = DBLE(Y(4)) - DBLE(Y(1))
      INDICS  = 1
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES
C     -- PREMIERE PARTIE DU TABLEAU
    4 NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 12
      NSIGMA(4) = 2
      NSIGMA(5) = 2
      NSIGMA(6) = 1
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 3
      NSIGMA(9) = 8
      NSIGMA(10)= NOPTIO
C     -- DEUXIEME PARTIE DU TABLEAU
      SIGMAE(1) = ( X(1) + X(2) + X(3) + X(4) ) / 4.D0
      SIGMAE(2) = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.D0
C
      IF(INDICE) 5,5,10
    5 CONTINUE
      LOPT = NOTELM(1)
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XX = SIGMAE(1)
         YY = SIGMAE(2)
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTELM(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SURM)
         LOPT = NOTELM(1) - 20
      END IF
      CALL E72ELA(LOPT,SURM,E)
      INDICE = 1
      CALL TRTATA(E,ES,6*NBREMO)
   10 CONTINUE
C
C     -- TROISIEME PARTIE DU TABLEAU
C         SIGMA11
C
      DELTA = ((X21-X43)*(Y41+Y32)-(Y21-Y43)*(X41+X32))/2.D00
      DO 11 J=1,6
         E(J) = ES(J) / DELTA
   11 CONTINUE
      DSIGMA(1 ) = - E(1)*Y42 + E(4)*X42
      DSIGMA(7) =   E(1)*Y31 - E(4)*X31
      DSIGMA(13) =   E(1)*Y42 - E(4)*X42
      DSIGMA(19) = - E(1)*Y31 + E(4)*X31
      DSIGMA(4) =   E(2)*X42 - E(4)*Y42
      DSIGMA(10) = - E(2)*X31 + E(4)*Y31
      DSIGMA(16) = - E(2)*X42 + E(4)*Y42
      DSIGMA(22) =   E(2)*X31 - E(4)*Y31
C
C         SIGMA22
C
      DSIGMA(2 ) = - E(2)*Y42 + E(5)*X42
      DSIGMA(8 ) =   E(2)*Y31 - E(5)*X31
      DSIGMA(14) =   E(2)*Y42 - E(5)*X42
      DSIGMA(20) = - E(2)*Y31 + E(5)*X31
      DSIGMA(5 ) =   E(3)*X42 - E(5)*Y42
      DSIGMA(11) = - E(3)*X31 + E(5)*Y31
      DSIGMA(17) = - E(3)*X42 + E(5)*Y42
      DSIGMA(23) =   E(3)*X31 - E(5)*Y31
C
C         SIGMA12
C
      DSIGMA(3 ) = - E(4)*Y42 + E(6)*X42
      DSIGMA(9 ) =   E(4)*Y31 - E(6)*X31
      DSIGMA(15) =   E(4)*Y42 - E(6)*X42
      DSIGMA(21) = - E(4)*Y31 + E(6)*X31
      DSIGMA(6 ) =   E(5)*X42 - E(6)*Y42
      DSIGMA(12) = - E(5)*X31 + E(6)*Y31
      DSIGMA(18) = - E(5)*X42 + E(6)*Y42
      DSIGMA(24) =   E(5)*X31 - E(6)*Y31
C
C     LES CONTRAINTES INITIALES
C     -------------------------
      KK = 24
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 15
      IF(IABS(NOTELF(1)) .GE. 20) THEN
         XX     = SIGMAE(1)
         YY     = SIGMAE(2)
         NCOMP  = 3
         CALL SPSIGM(NDSDE,XX,YY,Z,NDSM,NCOMP,SURF(16*NDSM+1))
      END IF
C
C     RANGER SIG0 DANS DSIGMA
C     ----------------------
      DO 14 J=1,3
         DO 14 N=1,NDSM
             KKI = KK + NDSM * (J-1) + N
             DSIGMA(KKI) = SURF(16*NDSM + NDSM * ( J - 1 ) + N )
   14 CONTINUE
      KK = KKI
C
C     LES CONTRAINTES THERMIQUES
C     --------------------------
   15 CONTINUE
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
      IF ( IABS( NOTELM(1) ) .LT. 20 ) GO TO 17
         IF ( INDICP .NE. 0 ) GO TO 18
         XX  = SIGMAE(1)
         YY  = SIGMAE(2)
         LONG   = 1
         CALL SPDILA(NDSDE,XX,YY,Z,LONG,LONG,ALF)
   17 CONTINUE
      INDICP = 1
   18 CONTINUE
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
      DO 19 I=1,3
         DO 19 J=1,4
            EAP(I,J) = ED1(I) / 4.
   19 CONTINUE
C
C     RANGER LE RESULTAT DANS DSIGMA
C     -----------------------------
      DO 20 I=1,3
         DO 20 J=1,4
            KKT = KK + 3 * (J - 1) + I
            DSIGMA(KKT) = EAP(I,J)
   20 CONTINUE
      END
