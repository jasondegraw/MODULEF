       SUBROUTINE ES2P2D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     &                   X,Y,SURM,LSURM,SURF,SIG0,LSURF,ARET,LARET,
     &                   NDSDE,NOREF,NDSM,NOPTIO,TEMPER,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C    ---    INTERPOLATION LAGRANGE DEGRE 2 SURF UN TRIANGLE DROIT
C    PARAMETRE : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C    ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A PERRONNET  PL GEORGE  .INRIA.
C  ....................................................................
      DIMENSION ALF(3),BETA(3)
      DOUBLE PRECISION A(3),X21,Y21,X31,Y31,X32,Y32,DELTA,DELT1,
     &                 DELT2,ES,ELAS
      REAL X(*),Y(*)
      DOUBLE PRECISION SURF(NDSM,2,*),BE(NDSM,*),ARET(NDSM,2,*),
     &                 SURM(*),TEMPER(NDSM,*),SIG0(NDSM,3,*)
      DIMENSION NOREF(*),NOTELF(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,INDICA,INDICP,X21,X31,Y21,Y31,X32,Y32,
     +              DELTA,ES(6),ELAS(6),NMW(982)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 12*NBREMO*NDSM
      NSTOC   = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 2
      LSURF  = 6*NBREMO*NDSM
      IF ( NOPTIO .GE. 3 ) LSURF = LSURF + 9*NBREMO * NDSM
      LSURM  = 6*NBREMO
      IF ( NOPTIO .EQ. 2  .OR. NOPTIO .EQ. 3 ) LSURM = 9*NBREMO
      LARET  = 6*NBREMO*NDSM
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
C --  INTEGRATION : TERMES SURFFACIQUES  ----
C
      NCOMP = 2
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 5 J=1,3
            Z     = 0
            K = J + 1
            IF ( J .EQ. 3 ) K = 1
            XX = ( X(J) + X(K) ) / 2.
            YY = ( Y(J) + Y(K) ) / 2.
            CALL SPEFOO(NDSDE,XX,YY,Z,NDSM,NCOMP,SURF(1,1,J))
    5    CONTINUE
      END IF
      DO 7 N=1,NDSM
         DO 6 J=1,3
            DO 6 I=1,2
               IJ = 2 * ( J - 1 ) + I
               BE(N,IJ)  = 0.D+00
               IJ6 = IJ + 6
               BE(N,IJ6) = SURF(N,I,J) * DELT1
    6    CONTINUE
    7 CONTINUE
C
C   --  INTEGRATION : TERMES DE BORD  ----
C
      IF( NOREF(1) .NE. 0 ) THEN
         DELT1 = DSQRT(X21*X21 + Y21*Y21) / 6.D+00
         DELT2 = 4.D+00 * DELT1
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            DO 8 J=1,3
               IF ( J .EQ. 3 ) THEN
                  XX = ( X(1) + X(2) ) / 2.
                  YY = ( Y(1) + Y(2) ) / 2.
               ELSE
                  XX = X(J)
                  YY = Y(J)
               END IF
               CALL SPEFOF(NOREF(1),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J))
    8       CONTINUE
         END IF
         DO 9 N=1,NDSM
            BE(N,1) = BE(N,1) + DELT1*ARET(N,1,1)
            BE(N,2) = BE(N,2) + DELT1*ARET(N,2,1)
            BE(N,3) = BE(N,3) + DELT1*ARET(N,1,2)
            BE(N,4) = BE(N,4) + DELT1*ARET(N,2,2)
            BE(N,7) = BE(N,7) + DELT2*ARET(N,1,3)
            BE(N,8) = BE(N,8) + DELT2*ARET(N,2,3)
    9    CONTINUE
      END IF
C
      IF( NOREF(2) .NE. 0 ) THEN
         DELT1 = DSQRT(X32*X32 + Y32*Y32) / 6.D+00
         DELT2 = 4.D+00 * DELT1
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            DO 10 J=1,3
               IF ( J .EQ. 3 ) THEN
                  XX = ( X(3) + X(2) ) / 2.
                  YY = ( Y(3) + Y(2) ) / 2.
               ELSE
                  XX = X(J+1)
                  YY = Y(J+1)
               END IF
               CALL SPEFOF(NOREF(2),XX,YY,Z,NDSM,NCOMP,ARET(1,1,3+J))
   10       CONTINUE
         END IF
         DO 11 N=1,NDSM
            BE(N,3) = BE(N,3) + DELT1*ARET(N,1,4)
            BE(N,4) = BE(N,4) + DELT1*ARET(N,2,4)
            BE(N,5) = BE(N,5) + DELT1*ARET(N,1,5)
            BE(N,6) = BE(N,6) + DELT1*ARET(N,2,5)
            BE(N,9) = BE(N,9) + DELT2*ARET(N,1,6)
            BE(N,10)= BE(N,10)+ DELT2*ARET(N,2,6)
   11    CONTINUE
      END IF
C
      IF( NOREF(3) .NE. 0 ) THEN
         DELT1 = DSQRT(X31*X31 + Y31*Y31) / 6.D+00
         DELT2 = 4.D+00 * DELT1
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            DO 12 J=1,3
               IF ( J .EQ. 3 ) THEN
                  XX = ( X(3) + X(1) ) / 2.
                  YY = ( Y(3) + Y(1) ) / 2.
               ELSE IF ( J .EQ. 1 ) THEN
                  XX = X(3)
                  YY = Y(3)
               ELSE
                  XX = X(1)
                  YY = Y(1)
               END IF
               CALL SPEFOF(NOREF(3),XX,YY,Z,NDSM,NCOMP,ARET(1,1,6+J))
   12       CONTINUE
         END IF
         DO 14 N=1,NDSM
            BE(N,5) = BE(N,5) + DELT1*ARET(N,1,7)
            BE(N,6) = BE(N,6) + DELT1*ARET(N,2,7)
            BE(N,1) = BE(N,1) + DELT1*ARET(N,1,8)
            BE(N,2) = BE(N,2) + DELT1*ARET(N,2,8)
            BE(N,11)= BE(N,11)+ DELT2*ARET(N,1,9)
            BE(N,12)= BE(N,12)+ DELT2*ARET(N,2,9)
   14    CONTINUE
      END IF
C
C     CONTRIBUTIONS DES CONTRAINTES INITIALES
C     ---------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 22
      IF ( NOTELF(1) .LT. 20 ) GO TO 18
         DO 17 L=1,3
            Z  = 0
            K  = L
            K1 = K + 1
            IF ( K .EQ. 3 ) K1 = 1
            XX = ( X(K1) + X(K) ) / 2.
            YY = ( Y(K1) + Y(K) ) / 2.
            NCOMP  = 3
            CALL SPSIGM(NDSDE,XX,YY,Z,NDSM,NCOMP,SIG0(1,1,L))
   17    CONTINUE
   18 CONTINUE
C
      DO 20 N=1,NDSM
            BE(N,1) = BE(N,1) -
     +              ( ( -SIG0(N,1,1)*Y32+SIG0(N,3,1)*X32 ) +
     +                (  SIG0(N,1,2)*Y32-SIG0(N,3,2)*X32 ) +
     +                ( -SIG0(N,1,3)*Y32+SIG0(N,3,3)*X32 ) ) / 6.
            BE(N,2) = BE(N,2) -
     +              ( ( -SIG0(N,3,1)*Y32+SIG0(N,2,1)*X32 ) +
     +                (  SIG0(N,3,2)*Y32-SIG0(N,2,2)*X32 ) +
     +                ( -SIG0(N,3,3)*Y32+SIG0(N,2,3)*X32 ) ) / 6.
            BE(N,3) = BE(N,3) -
     +              ( (  SIG0(N,1,1)*Y31-SIG0(N,3,1)*X31 ) +
     +                (  SIG0(N,1,2)*Y31-SIG0(N,3,2)*X31 ) +
     +                ( -SIG0(N,1,3)*Y31+SIG0(N,3,3)*X31 ) ) / 6.
            BE(N,4) = BE(N,4) -
     +              ( (  SIG0(N,3,1)*Y31-SIG0(N,2,1)*X31 ) +
     +                (  SIG0(N,3,2)*Y31-SIG0(N,2,2)*X31 ) +
     +                ( -SIG0(N,3,3)*Y31+SIG0(N,2,3)*X31 ) ) / 6.
            BE(N,5) = BE(N,5) -
     +              ( (  SIG0(N,1,1)*Y21-SIG0(N,3,1)*X21 ) +
     +                ( -SIG0(N,1,2)*Y21+SIG0(N,3,2)*X21 ) +
     +                ( -SIG0(N,1,3)*Y21+SIG0(N,3,3)*X21 ) ) / 6.
            BE(N,6) = BE(N,6) - 
     +              ( (  SIG0(N,3,1)*Y21-SIG0(N,2,1)*X21 ) +
     +                ( -SIG0(N,3,2)*Y21+SIG0(N,2,2)*X21 ) +
     +                ( -SIG0(N,3,3)*Y21+SIG0(N,2,3)*X21 ) ) / 6.
            BE(N,7) = BE(N,7) -
     +              ( (  SIG0(N,1,1)*Y21-SIG0(N,3,1)*X21 ) * 2. +
     +                ( -SIG0(N,1,2)*Y32+SIG0(N,3,2)*X32 ) * 2. +
     +                (  SIG0(N,1,3)*Y31-SIG0(N,3,3)*X31 ) * 2. ) / 6.
            BE(N,8) = BE(N,8) -
     +              ( (  SIG0(N,3,1)*Y21-SIG0(N,2,1)*X21 ) * 2. +
     +                ( -SIG0(N,3,2)*Y32+SIG0(N,2,2)*X32 ) * 2. +
     +                (  SIG0(N,3,3)*Y31-SIG0(N,2,3)*X31 ) * 2. ) / 6.
            BE(N,9) = BE(N,9) -
     +              ( ( -SIG0(N,1,1)*Y21+SIG0(N,3,1)*X21 ) * 2. +
     +                (  SIG0(N,1,2)*Y32-SIG0(N,3,2)*X32 ) * 2. +
     +                (  SIG0(N,1,3)*Y31-SIG0(N,3,3)*X31 ) * 2. ) / 6.
            BE(N,10) = BE(N,10) -
     +              ( ( -SIG0(N,3,1)*Y21+SIG0(N,2,1)*X21 ) * 2. +
     +                (  SIG0(N,3,2)*Y32-SIG0(N,2,2)*X32 ) * 2. +
     +                (  SIG0(N,3,3)*Y31-SIG0(N,2,3)*X31 ) * 2. ) / 6.
            BE(N,11) = BE(N,11) - 
     +              ( ( -SIG0(N,1,1)*Y21+SIG0(N,3,1)*X21 ) * 2. +
     +                ( -SIG0(N,1,2)*Y32+SIG0(N,3,2)*X32 ) * 2. +
     +                ( -SIG0(N,1,3)*Y31+SIG0(N,3,3)*X31 ) * 2. ) / 6.
            BE(N,12) = BE(N,12) -
     +              ( ( -SIG0(N,3,1)*Y21+SIG0(N,2,1)*X21 ) * 2. +
     +                ( -SIG0(N,3,2)*Y32+SIG0(N,2,2)*X32 ) * 2. +
     +                ( -SIG0(N,3,3)*Y31+SIG0(N,2,3)*X31 ) * 2. ) / 6.
   20 CONTINUE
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
      IF ( IABS( NOTELM(1) ) .LT. 20 ) GO TO 24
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
            BE(N,1) = BE(N,1) +
     +              ( ( -A(1)*Y32+A(3)*X32 ) * TEMPER(N,4)  +
     +                (  A(1)*Y32-A(3)*X32 ) * TEMPER(N,5)  +
     +                ( -A(1)*Y32+A(3)*X32 ) * TEMPER(N,6)  ) / 6.
            BE(N,2) = BE(N,2) +
     +              ( ( -A(3)*Y32+A(2)*X32 ) * TEMPER(N,4)  +
     +                (  A(3)*Y32-A(2)*X32 ) * TEMPER(N,5)  +
     +                ( -A(3)*Y32+A(2)*X32 ) * TEMPER(N,6)  ) / 6.
            BE(N,3) = BE(N,3) +
     +              ( (  A(1)*Y31-A(3)*X31 ) * TEMPER(N,4)  +
     +                (  A(1)*Y31-A(3)*X31 ) * TEMPER(N,5)  +
     +                ( -A(1)*Y31+A(3)*X31 ) * TEMPER(N,6)  ) / 6.
            BE(N,4) = BE(N,4) +
     +              ( (  A(3)*Y31-A(2)*X31 ) * TEMPER(N,4)  +
     +                (  A(3)*Y31-A(2)*X31 ) * TEMPER(N,5)  +
     +                ( -A(3)*Y31+A(2)*X31 ) * TEMPER(N,6)  ) / 6.
            BE(N,5) = BE(N,5) +
     +              ( (  A(1)*Y21-A(3)*X21 ) * TEMPER(N,4)  +
     +                ( -A(1)*Y21+A(3)*X21 ) * TEMPER(N,5)  +
     +                ( -A(1)*Y21+A(3)*X21 ) * TEMPER(N,6)  ) / 6.
            BE(N,6) = BE(N,6) +
     +              ( (  A(3)*Y21-A(2)*X21 ) * TEMPER(N,4)  +
     +                ( -A(3)*Y21+A(2)*X21 ) * TEMPER(N,5)  +
     +                ( -A(3)*Y21+A(2)*X21 ) * TEMPER(N,6)  ) / 6.
            BE(N,7) = BE(N,7) +
     +              ( (  A(1)*Y21-A(3)*X21 ) * 2. * TEMPER(N,4)  +
     +                ( -A(1)*Y32+A(3)*X32 ) * 2. * TEMPER(N,5)  +
     +                (  A(1)*Y31-A(3)*X31 ) * 2. * TEMPER(N,6)  ) / 6.
            BE(N,8) = BE(N,8) +
     +              ( (  A(3)*Y21-A(2)*X21 ) * 2. * TEMPER(N,4)  +
     +                ( -A(3)*Y32+A(2)*X32 ) * 2. * TEMPER(N,5)  +
     +                (  A(3)*Y31-A(2)*X31 ) * 2. * TEMPER(N,6)  ) / 6.
            BE(N,9) = BE(N,9) +
     +              ( ( -A(1)*Y21+A(3)*X21 ) * 2. * TEMPER(N,4)  +
     +                (  A(1)*Y32-A(3)*X32 ) * 2. * TEMPER(N,5)  +
     +                (  A(1)*Y31-A(3)*X31 ) * 2. * TEMPER(N,6)  ) / 6.
            BE(N,10) = BE(N,10) +
     +              ( ( -A(3)*Y21+A(2)*X21 ) * 2. * TEMPER(N,4)  +
     +                (  A(3)*Y32-A(2)*X32 ) * 2. * TEMPER(N,5)  +
     +                (  A(3)*Y31-A(2)*X31 ) * 2. * TEMPER(N,6)  ) / 6.
            BE(N,11) = BE(N,11) +
     +              ( ( -A(1)*Y21+A(3)*X21 ) * 2. * TEMPER(N,4)  +
     +                ( -A(1)*Y32+A(3)*X32 ) * 2. * TEMPER(N,5)  +
     +                ( -A(1)*Y31+A(3)*X31 ) * 2. * TEMPER(N,6)  ) / 6.
            BE(N,12) = BE(N,12) +
     +              ( ( -A(3)*Y21+A(2)*X21 ) * 2. * TEMPER(N,4)  +
     +                ( -A(3)*Y32+A(2)*X32 ) * 2. * TEMPER(N,5)  +
     +                ( -A(3)*Y31+A(2)*X31 ) * 2. * TEMPER(N,6)  ) / 6.
   30 CONTINUE
      END
