       SUBROUTINE ES2P1D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                   X,Y,SURM,LSURM,SURF,SIG0,LSURF,ARET,LARET,
     +                   NDSDE,NOREF,NDSM,NOPTIO,TEMPER,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C    ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C    PARAMETRE : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C    ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SURF(NDSM,2,*),BE(NDSM,*),ARET(NDSM,2,*),
     +                 SURM(*),TEMPER(NDSM,*),SIG0(NDSM,3,*),A(3),
     +                 X21,Y21,X31,Y31,X32,Y32,DELTA,DELT1,ES,ELAS
      DIMENSION NOREF(*),NOTELM(*),NOTELF(*),ALF(3),BETA(3)
      COMMON/THELA0/IN1,INDICS,INDICA,INDICP,X21,X31,Y21,Y31,X32,Y32,
     +              DELTA,ES(6),ELAS(6),NWW(982)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 6*NBREMO * NDSM
      NSTOC   = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 2
      LSURF  = 6*NBREMO * NDSM
      IF ( NOPTIO .GE. 3 ) LSURF = LSURF + 9*NBREMO * NDSM
      LSURM = 6*NBREMO
      IF ( NOPTIO .EQ. 2  .OR.  NOPTIO .EQ. 3 ) LSURM = 9*NBREMO
      LARET  = 4*NBREMO  * NDSM
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 X21 = DBLE(X(2)) - DBLE(X(1))
      Y21 = DBLE(Y(2)) - DBLE(Y(1))
      X31 = DBLE(X(3)) - DBLE(X(1))
      Y31 = DBLE(Y(3)) - DBLE(Y(1))
      X32 = DBLE(X(3)) - DBLE(X(2))
      Y32 = DBLE(Y(3)) - DBLE(Y(2))
      DELTA = X21*Y31 - X31*Y21
      INDICS = 1
    4 CONTINUE
      DELT1 = DELTA / 6.D+00
C
C --  INTEGRATION AUX 3 SOMMETS (F(0,0)+F(1,0)+F(0,1))  --
C
      NCOMP = 2
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 5 J=1,3
            Z     = 0
            CALL SPEFOO(NDSDE,X(J),Y(J),Z,NDSM,NCOMP,SURF(1,1,J))
    5    CONTINUE
      END IF
      DO 6 N=1,NDSM
         DO 6 I=1,2
            DO 6 J=1,3
               IJ = 2 * ( J - 1 ) + I
               BE(N,IJ) = SURF(N,I,J) * DELT1
    6 CONTINUE
C
C   --  INTEGRATION AUX 2 EXTREMITES DES COTES (F(0)+F(1))/2.D+00  --
C
      IF( NOREF(1) .GT. 0 ) THEN
         DELT1 = DSQRT(X21*X21 + Y21*Y21) / 2.D+00
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            DO 81 L=1,2
               XX = X(L)
               YY = Y(L)
               CALL SPEFOF(NOREF(1),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L))
   81       CONTINUE
         END IF
         DO 8 N=1,NDSM
            BE(N,1) = BE(N,1) + DELT1*ARET(N,1,1)
            BE(N,3) = BE(N,3) + DELT1*ARET(N,1,2)
            BE(N,2) = BE(N,2) + DELT1*ARET(N,2,1)
            BE(N,4) = BE(N,4) + DELT1*ARET(N,2,2)
    8    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         DELT1 = DSQRT(X32*X32 + Y32*Y32) / 2.D+00
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            DO 111 L=1,2
               XX = X(L+1)
               YY = Y(L+1)
               CALL SPEFOF(NOREF(2),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L+2))
  111       CONTINUE
         END IF
         DO 11 N=1,NDSM
            BE(N,3) = BE(N,3) + DELT1*ARET(N,1,3)
            BE(N,5) = BE(N,5) + DELT1*ARET(N,1,4)
            BE(N,4) = BE(N,4) + DELT1*ARET(N,2,3)
            BE(N,6) = BE(N,6) + DELT1*ARET(N,2,4)
   11    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         DELT1 = DSQRT(X31*X31 + Y31*Y31) / 2.D+00
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            DO 141 L=1,2
               L1 = L + 2
               IF ( L1 .GT. 3 ) L1 = 1
               XX = X(L1)
               YY = Y(L1)
               CALL SPEFOF(NOREF(3),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L+4))
  141       CONTINUE
         END IF
         DO 14 N=1,NDSM
            BE(N,1) = BE(N,1) + DELT1*ARET(N,1,6)
            BE(N,5) = BE(N,5) + DELT1*ARET(N,1,5)
            BE(N,2) = BE(N,2) + DELT1*ARET(N,2,6)
            BE(N,6) = BE(N,6) + DELT1*ARET(N,2,5)
   14    CONTINUE
      END IF
C
C     CONTRIBUTIONS DES CONTRAINTES INITIALES
C     ---------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 22
      IF ( NOTELF(1) .NE. 20 ) GO TO 18
         DO 17 L=1,3
            XX     =  X(L)
            YY     =  Y(L)
            N      = 0
            NCOMP  = 3
            CALL SPSIGM(NDSDE,XX,YY,N,NDSM,NCOMP,SIG0(1,1,L))
   17    CONTINUE
   18 CONTINUE
C
      DO 19 N=1,NDSM
         DO 19 L=1,3
            BE(N,1) = BE(N,1) -
     +                ( X32 * SIG0(N,3,L) - Y32 * SIG0(N,1,L) ) / 6.
            BE(N,2) = BE(N,2) -
     +                ( X32 * SIG0(N,2,L) - Y32 * SIG0(N,3,L) ) / 6.
            BE(N,3) = BE(N,3) -
     +                ( - X31 * SIG0(N,3,L) + Y31 * SIG0(N,1,L) ) / 6.
            BE(N,4) = BE(N,4) -
     +                ( - X31 * SIG0(N,2,L) + Y31 * SIG0(N,3,L) ) / 6.
            BE(N,5) = BE(N,5) -
     +                ( X21 * SIG0(N,3,L) - Y21 * SIG0(N,1,L) ) / 6.
            BE(N,6) = BE(N,6) -
     +                ( X21 * SIG0(N,2,L) - Y21 * SIG0(N,3,L) ) / 6.
   19 CONTINUE
C
C     CONTRIBUTIONS DES CONTRAINTES THERMIQUES
C     ----------------------------------------
C     CALCUL DANS TOUS LES CAS DE LA MATRICE D ELASTICITE E(6)
C
   22 CONTINUE
      IF ( NOPTIO .EQ. 4 ) RETURN
      IF ( INDICA .NE. 0 ) GO TO 25
C
C      APPEL DU SP SPELAS MODIFIANT SURM
C
      IF ( IABS( NOTELM(1) ) .NE. 20 ) GO TO 24
      N      = 0
      XX     = ( X(1) + X(2) + X(3) ) / 3.
      YY     = ( Y(1) + Y(2) + Y(3) ) / 3.
      NCOMP  = 1
      LONG = 2
      IF ( NOTELM(1) .EQ. - 20) LONG = 6
      CALL SPELAS(NDSDE,XX,YY,N,LONG,NCOMP,SURM(1))
C
   24 CALL E72ELA(NOTELM(1),SURM,ES)
      INDICA = 1
C
   25 CONTINUE
      IF(INDICP .NE. 0) GO TO 29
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
      IF ( IABS( NOTELM(1) ) .NE. 20 ) GO TO 27
      LONG   = 1
      NBRE   = 1
      IF ( NOTELM(1) .LT. 0 ) LONG = 3
      N      = 0
      XX     = ( X(1) + X(2) + X(3) ) / 3.
      YY     = ( Y(1) + Y(2) + Y(3) ) / 3.
      CALL SPDILA(NDSDE,XX,YY,N,NBRE,LONG,BETA)
      IF ( NOTELM(1) .LT. 0 ) THEN
C       CAS ANISOTROPE
        ALF(1) = BETA(1)
        ALF(2) = BETA(2)
        ALF(3) = BETA(3)
      ELSE
C       CAS ISOTROPE
        ALF(1) = BETA(1)
        ALF(2) = 0
        ALF(3) = BETA(1)
      END IF
   27 CONTINUE
      INDICP = 1
C
   29 CONTINUE
C
C     CALCUL DE LA MATRICE TENSEUR D'ELASTICITE * TENSEUR THERMIQUE
C
      A(1) = ALF(1)*ES(1) + ALF(3)*ES(2)  + ALF(2)*ES(4)
      A(2) = ALF(1)*ES(2) + ALF(3)*ES(3)  + ALF(2)*ES(5)
      A(3) = ALF(1)*ES(4) + ALF(3)*ES(5)  + ALF(2)*ES(6)
C
      DO 30 N=1,NDSM
         SOMME = ( TEMPER(N,1) + TEMPER(N,2) + TEMPER(N,3) ) / 6.
         BE(N,1) = BE(N,1) +
     +                ( X32 * A(3) - Y32 * A(1) ) * SOMME
         BE(N,2) = BE(N,2) +
     +                ( X32 * A(2) - Y32 * A(3) ) * SOMME
         BE(N,3) = BE(N,3) +
     +                ( - X31 * A(3) + Y31 * A(1) ) * SOMME
         BE(N,4) = BE(N,4) +
     +                ( - X31 * A(2) + Y31 * A(3) ) * SOMME
         BE(N,5) = BE(N,5) +
     +                ( X21 * A(3) - Y21 * A(1) ) * SOMME
         BE(N,6) = BE(N,6) +
     +                ( X21 * A(2) - Y21 * A(3) ) * SOMME
   30 CONTINUE
      END
