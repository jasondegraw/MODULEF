      SUBROUTINE ES2Q1D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SURM,LSURM,SURF,SIG0,LSURF,ARET,LARET,NDSDE,
     +                  NOREF,NDSM,NOPTIO,TEMPER,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C    ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN QUADRANGLE DROIT
C    PARAMETRE : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C    ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SURF(NDSM,2,*),SURM(*),ARET(NDSM,2,*),
     +           BE(NDSM,*),TEMPER(NDSM,*),SIG0(NDSM,3,*),A,
     +           X21,Y21,X41,Y41,X32,Y32,X42,Y42,X43,Y43,X31,Y31,
     +           DELT1,DELT2,DELT3,DELT4,DEL,DELTA,
     +           ELAS,ES,ALF(3),ED1,EAP
      DIMENSION NOREF(*),NOTELM(*),NOTELF(*)
      COMMON/THELA0/IN1,INDICS,INDICA,INDICP,X21,Y21,X31,Y31,X32,Y32,
     +              X41,Y41,X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,
     +              ES(6),ELAS(6),ED1(3),EAP(3,4),DEL(4),A(3),NWW(920)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 8*NBREMO * NDSM
      NSTOC  = -1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 2
      LSURF  = 8*NBREMO * NDSM
      IF ( NOPTIO .GE. 3 ) LSURF = LSURF + 12*NBREMO * NDSM
      LSURM = 6*NBREMO
      IF ( NOPTIO .EQ. 2  .OR.  NOPTIO .EQ. 3 ) LSURM = 9*NBREMO
      LARET  = 4*NBREMO  * NDSM
      RETURN
    2 CONTINUE
      IF(INDICS) 3,3,4
    3 X21  = DBLE(X(2)) - DBLE(X(1))
      Y21  = DBLE(Y(2)) - DBLE(Y(1))
      X41  = DBLE(X(4)) - DBLE(X(1))
      Y41  = DBLE(Y(4)) - DBLE(Y(1))
      X43  = DBLE(X(4)) - DBLE(X(3))
      Y43  = DBLE(Y(4)) - DBLE(Y(3))
      X31  = DBLE(X(3)) - DBLE(X(1))
      Y31  = DBLE(Y(3)) - DBLE(Y(1))
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2))
C
      DELT1  = X21*Y41 - X41*Y21
      DELT2  = X21*Y32 - X32*Y21
      DELT3  = X32*Y43 - X43*Y32
      DELT4  = X41*Y43 - X43*Y41
      INDICS  = 1
C
    4 DEL(1)  = DELT1 * .25D+00
      DEL(2) = DELT2 * .25D+00
      DEL(3)  = DELT3 * .25D+00
      DEL(4)  = DELT4 * .25D+00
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
            DO 6 J=1,4
               IJ = 2 * ( J - 1 ) + I
               BE(N,IJ) = SURF(N,I,J) * DEL(J)
    6 CONTINUE
C
C  ----- INTEGRATION AUX 2 EXTREMITES DES COTES (F(0)+F(1))/2. -----
C
      IF( NOREF(1) .GT. 0 ) THEN
         DELTA = DSQRT(X21*X21 + Y21*Y21) / 2.D+00
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            DO 71 L=1,2
               XX = X(L)
               YY = Y(L)
               CALL SPEFOF(NOREF(1),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L))
   71       CONTINUE
         END IF
         DO 7 N = 1,NDSM
            BE(N,1) = BE(N,1) + DELTA*ARET(N,1,1)
            BE(N,3) = BE(N,3) + DELTA*ARET(N,1,2)
            BE(N,2) = BE(N,2) + DELTA*ARET(N,2,1)
            BE(N,4) = BE(N,4) + DELTA*ARET(N,2,2)
    7    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         DELTA = DSQRT(X32*X32 + Y32*Y32) / 2.D+00
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            DO 101 L=1,2
               XX = X(L+1)
               YY = Y(L+1)
               CALL SPEFOF(NOREF(2),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L+2))
  101       CONTINUE
         END IF
         DO 10 N = 1,NDSM
            BE(N,3) = BE(N,3) + DELTA*ARET(N,1,3)
            BE(N,5) = BE(N,5) + DELTA*ARET(N,1,4)
            BE(N,4) = BE(N,4) + DELTA*ARET(N,2,3)
            BE(N,6) = BE(N,6) + DELTA*ARET(N,2,4)
   10    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         DELTA = DSQRT(X43*X43 + Y43*Y43) / 2.D+00
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            DO 131 L=1,2
               XX = X(L+2)
               YY = Y(L+2)
               CALL SPEFOF(NOREF(3),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L+4))
  131       CONTINUE
         END IF
         DO 13 N = 1,NDSM
            BE(N,5) = BE(N,5) + DELTA*ARET(N,1,5)
            BE(N,7) = BE(N,7) + DELTA*ARET(N,1,6)
            BE(N,6) = BE(N,6) + DELTA*ARET(N,2,5)
            BE(N,8) = BE(N,8) + DELTA*ARET(N,2,6)
   13    CONTINUE
      END IF
C
      IF( NOREF(4) .GT. 0 ) THEN
         DELTA = DSQRT(X41*X41 + Y41*Y41) / 2.D+00
         IF ( ABS(NOTELF(5)) .GE. 20 ) THEN
            DO 161 L=1,2
               L1 = L + 3
               IF ( L1 .GT. 4 ) L1 = 1
               XX = X(L1)
               YY = Y(L1)
               CALL SPEFOF(NOREF(4),XX,YY,Z,NDSM,NCOMP,ARET(1,1,L+6))
  161       CONTINUE
         END IF
         DO 16 N = 1,NDSM
            BE(N,1) = BE(N,1) + DELTA*ARET(N,1,8)
            BE(N,7) = BE(N,7) + DELTA*ARET(N,1,7)
            BE(N,2) = BE(N,2) + DELTA*ARET(N,2,8)
            BE(N,8) = BE(N,8) + DELTA*ARET(N,2,7)
   16    CONTINUE
      END IF
C
C     CONTRIBUTIONS DES CONTRAINTES INITIALES
C     ---------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 22
      IF ( NOTELF(1) .NE. 20 ) GO TO 18
         DO 17 L=1,4
            XX     =  X(L)
            YY     =  Y(L)
            N      = 0
            NCOMP  = 3
            CALL SPSIGM(NDSDE,XX,YY,N,NDSM,NCOMP,SIG0(1,1,L))
   17    CONTINUE
   18 CONTINUE
C
      DO 19 N=1,NDSM
            BE(N,1) = BE(N,1)
     +              - ( X42 * SIG0(N,3,1) - Y42 * SIG0(N,1,1) ) / 4.
     +              - ( X32 * SIG0(N,3,2) - Y32 * SIG0(N,1,2) ) / 4.
     +              - ( X43 * SIG0(N,3,4) - Y43 * SIG0(N,1,4) ) / 4.
            BE(N,2) = BE(N,2)
     +              - ( X42 * SIG0(N,2,1) - Y42 * SIG0(N,3,1) ) / 4.
     +              - ( X32 * SIG0(N,2,2) - Y32 * SIG0(N,3,2) ) / 4.
     +              - ( X43 * SIG0(N,2,4) - Y43 * SIG0(N,3,4) ) / 4.
            BE(N,3) = BE(N,3)
     +              - ( - X41 * SIG0(N,3,1) + Y41 * SIG0(N,1,1) ) / 4.
     +              - ( - X31 * SIG0(N,3,2) + Y31 * SIG0(N,1,2) ) / 4.
     +              - (   X43 * SIG0(N,3,3) - Y43 * SIG0(N,1,3) ) / 4.
            BE(N,4) = BE(N,4)
     +              - ( - X41 * SIG0(N,2,1) + Y41 * SIG0(N,3,1) ) / 4.
     +              - ( - X31 * SIG0(N,2,2) + Y31 * SIG0(N,3,2) ) / 4.
     +              - (   X43 * SIG0(N,2,3) - Y43 * SIG0(N,3,3) ) / 4.
            BE(N,5) = BE(N,5)
     +              - ( X21 * SIG0(N,3,2) - Y21 * SIG0(N,1,2) ) / 4.
     +              - ( - X42 * SIG0(N,3,3) + Y42 * SIG0(N,1,3) ) / 4.
     +              - ( - X41 * SIG0(N,3,4) + Y41 * SIG0(N,1,4) ) / 4.
            BE(N,6) = BE(N,6)
     +              - ( X21 * SIG0(N,2,2) - Y21 * SIG0(N,3,2) ) / 4.
     +              - ( - X42 * SIG0(N,2,3) + Y42 * SIG0(N,3,3) ) / 4.
     +              - ( - X41 * SIG0(N,2,4) + Y41 * SIG0(N,3,4) ) / 4.
            BE(N,7) = BE(N,7)
     +              - ( X21 * SIG0(N,3,1) - Y21 * SIG0(N,1,1) ) / 4.
     +              - ( X32 * SIG0(N,3,3) - Y32 * SIG0(N,1,3) ) / 4.
     +              - ( X31 * SIG0(N,3,4) - Y31 * SIG0(N,1,4) ) / 4.
            BE(N,8) = BE(N,8)
     +              - ( X21 * SIG0(N,2,1) - Y21 * SIG0(N,3,1) ) / 4.
     +              - ( X32 * SIG0(N,2,3) - Y32 * SIG0(N,3,3) ) / 4.
     +              - ( X31 * SIG0(N,2,4) - Y31 * SIG0(N,3,4) ) / 4.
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
      XX     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
      YY     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
      NCOMP  = 1
      LONG = 2
      IF ( NOTELM(1) .EQ. - 20) LONG = 6
      CALL SPELAS(NDSDE,XX,YY,N,LONG,NCOMP,SURM(1))
C
   24 CALL E72ELA(NOTELM(1),SURM,ELAS)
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
      CALL SPDILA(NDSDE,XX,YY,N,LONG,LONG,ALF)
   27 CONTINUE
      INDICP = 1
C
   29 CONTINUE
      A(1) = ALF(1)*ELAS(1) + ALF(3)*ELAS(2)  + ALF(2)*ELAS(4)
      A(2) = ALF(1)*ELAS(2) + ALF(3)*ELAS(3)  + ALF(2)*ELAS(5)
      A(3) = ALF(1)*ELAS(4) + ALF(3)*ELAS(5)  + ALF(2)*ELAS(6)
C
      DO 30 N=1,NDSM
            BE(N,1) = BE(N,1)
     +     + ( X42 * A(3)*TEMPER(N,1) - Y42 * A(1)*TEMPER(N,1) ) / 4.
     +     + ( X32 * A(3)*TEMPER(N,2) - Y32 * A(1)*TEMPER(N,2) ) / 4.
     +     + ( X43 * A(3)*TEMPER(N,4) - Y43 * A(1)*TEMPER(N,4) ) / 4.
            BE(N,2) = BE(N,2)
     +     + ( X42 * A(2)*TEMPER(N,1) - Y42 * A(3)*TEMPER(N,1) ) / 4.
     +     + ( X32 * A(2)*TEMPER(N,2) - Y32 * A(3)*TEMPER(N,2) ) / 4.
     +     + ( X43 * A(2)*TEMPER(N,4) - Y43 * A(3)*TEMPER(N,4) ) / 4.
            BE(N,3) = BE(N,3)
     +     + ( - X41 * A(3)*TEMPER(N,1) + Y41 * A(1)*TEMPER(N,1) ) / 4.
     +     + ( - X31 * A(3)*TEMPER(N,2) + Y31 * A(1)*TEMPER(N,2) ) / 4.
     +     + (   X43 * A(3)*TEMPER(N,3) - Y43 * A(1)*TEMPER(N,3) ) / 4.
            BE(N,4) = BE(N,4)
     +     + ( - X41 * A(2)*TEMPER(N,1) + Y41 * A(3)*TEMPER(N,1) ) / 4.
     +     + ( - X31 * A(2)*TEMPER(N,2) + Y31 * A(3)*TEMPER(N,2) ) / 4.
     +     + (   X43 * A(2)*TEMPER(N,3) - Y43 * A(3)*TEMPER(N,3) ) / 4.
            BE(N,5) = BE(N,5)
     +     + ( X21 * A(3)*TEMPER(N,2) - Y21 * A(1)*TEMPER(N,2) ) / 4.
     +     + ( - X42 * A(3)*TEMPER(N,3) + Y42 * A(1)*TEMPER(N,3) ) / 4.
     +     + ( - X41 * A(3)*TEMPER(N,4) + Y41 * A(1)*TEMPER(N,4) ) / 4.
            BE(N,6) = BE(N,6)
     +     + ( X21 * A(2)*TEMPER(N,2) - Y21 * A(3)*TEMPER(N,2) ) / 4.
     +     + ( - X42 * A(2)*TEMPER(N,3) + Y42 * A(3)*TEMPER(N,3) ) / 4.
     +     + ( - X41 * A(2)*TEMPER(N,4) + Y41 * A(3)*TEMPER(N,4) ) / 4.
            BE(N,7) = BE(N,7)
     +     + ( X21 * A(3)*TEMPER(N,1) - Y21 * A(1)*TEMPER(N,1) ) / 4.
     +     + ( X32 * A(3)*TEMPER(N,3) - Y32 * A(1)*TEMPER(N,3) ) / 4.
     +     + ( X31 * A(3)*TEMPER(N,4) - Y31 * A(1)*TEMPER(N,4) ) / 4.
            BE(N,8) = BE(N,8)
     +     + ( X21 * A(2)*TEMPER(N,1) - Y21 * A(3)*TEMPER(N,1) ) / 4.
     +     + ( X32 * A(2)*TEMPER(N,3) - Y32 * A(3)*TEMPER(N,3) ) / 4.
     +     + ( X31 * A(2)*TEMPER(N,4) - Y31 * A(3)*TEMPER(N,4) ) / 4.
   30 CONTINUE
      END
