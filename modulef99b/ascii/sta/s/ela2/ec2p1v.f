      SUBROUTINE EC2P1V(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURM,LSURM,SURF,LSURF,NOPTIO,NDSM,
     +                  NSIGMA,SIGMAE,DSIGMA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---    AU BARYCENTRE DE CHAQUE TRIANGLE
C          INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C          CAS CLASSIQUE , CONTRAINTES INITIALES , INCIDENCE THERMIQUE  
C          (COMPLEXE)
C   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NADIA LABED PARIS 6 1992  
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SURM(*),SURF(*),DSIGMA( *),DELTA,DELT,
     +                ED1,EAP,X32,X21,X31,Y32,Y21,Y31,E,ES
      DIMENSION NSIGMA( *),SIGMAE( *),NOTELM(*),NOTELF(*)
      COMMON/THELA0/IN1,INDICS,INDICE,INDICP,X21,X31,Y21,Y31,X32,Y32,
     +              DELTA,ES(12),E(12),NWW(958)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 12 + 36*NBREMO
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 4) NMMAST =NMMAST+6*NBREMO*NDSM
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 2) NMMAST = NMMAST + 18*NBREMO
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 1
      LSURM  = 12*NBREMO
      IF (NOPTIO .EQ. 3  .OR.  NOPTIO .EQ. 2) LSURM = LSURM + 6*NBREMO
      LSURF  = 12*NBREMO * NDSM
      IF (NOPTIO .GE. 3) LSURF = LSURF + 6*NBREMO * NDSM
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
      NSIGMA(9) = 12
      NSIGMA(10)= NOPTIO
C     -- DEUXIEME PARTIE DU TABLEAU
      SIGMAE(11) = ( X(1) + X(2) + X(3) ) / 3.D+00
      SIGMAE(12) = ( Y(1) + Y(2) + Y(3) ) / 3.D+00
C
      IF(INDICE) 5,5,10
    5 CONTINUE
      LOPT = NOTELM(1)
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XX = SIGMAE(11)
         YY = SIGMAE(12)
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTELM(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SURM)
         LOPT = NOTELM(1) - 20
      END IF
      CALL V72ELA(LOPT,SURM,E)
      INDICE = 1
      CALL TRTATA(E,ES,24)
   10 CONTINUE
C
C     -- TROISIEME PARTIE DU TABLEAU
C
      DO 11 J=1,12
         E(J) = ES(J) / DELTA
   11 CONTINUE
C
C      SIGMA11
C
      DSIGMA(1)  = - E(1)*Y32 + E(7)*X32 
      DSIGMA(4)  = -(- E(2)*Y32 + E(8)*X32) 
      DSIGMA(7)  =   E(3)*X32 - E(7)*Y32  
      DSIGMA(10) = -( E(4)*X32 - E(8)*Y32)
      DSIGMA(13) =   E(1)*Y31 - E(7)*X31 
      DSIGMA(16) = -( E(2)*Y31 - E(8)*X31)
      DSIGMA(19) = - E(3)*X31 + E(7)*Y31
      DSIGMA(22) = -(- E(4)*X31 + E(8)*Y31)
      DSIGMA(25) = - E(1)*Y21 + E(7)*X21
      DSIGMA(28) = -(- E(2)*Y21 + E(8)*X21)
      DSIGMA(31) =   E(3)*X21 - E(7)*Y21   
      DSIGMA(34) = -( E(4)*X21 - E(8)*Y21)

C
C         SIGMA22
C
      DSIGMA(2 ) = - E(3)*Y32 + E(9)*X32   
      DSIGMA(5 ) = -(- E(4)*Y32 + E(10)*X32)
      DSIGMA(8 ) =   E(5)*X32 - E(9)*Y32
      DSIGMA(11) = -( E(6)*X32 - E(10)*Y32)
      DSIGMA(14) =   E(3)*Y31 - E(9)*X31  
      DSIGMA(17) = -( E(4)*Y31 - E(10)*X31)
      DSIGMA(20) = - E(5)*X31 + E(9)*Y31 
      DSIGMA(23) = -(- E(6)*X31 + E(10)*Y31)
      DSIGMA(26) = - E(3)*Y21 + E(9)*X21
      DSIGMA(29) = -(- E(4)*Y21 + E(10)*X21)
      DSIGMA(32) =   E(5)*X21 - E(9)*Y21  
      DSIGMA(35) = -( E(6)*X21 - E(10)*Y21)

C
C         SIGMA12
C
      DSIGMA(3 ) = - E(7)*Y32 + E(11)*X32 
      DSIGMA(6 ) = -(- E(8)*Y32 + E(12)*X32)
      DSIGMA(9 ) =   E(9)*X32 - E(11)*Y32   
      DSIGMA(12) = -( E(10)*X32 - E(12)*Y32)
      DSIGMA(15) =   E(7)*Y31 - E(11)*X31  
      DSIGMA(18) = -( E(8)*Y31 - E(12)*X31)
      DSIGMA(21) = - E(9)*X31 + E(11)*Y31 
      DSIGMA(24) = -(- E(10)*X31 + E(12)*Y31)
      DSIGMA(27) = - E(7)*Y21 + E(11)*X21
      DSIGMA(30) = -(- E(8)*Y21 + E(12)*X21)
      DSIGMA(33) =   E(9)*X21 - E(11)*Y21
      DSIGMA(36) = -( E(10)*X21 - E(12)*Y21)
C
C   PAS DE CONTRAINTE INITIALE, PAS DE CONTRAINTES THERMIQUES
C                                                
      END
