       SUBROUTINE ES2P1V(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                   X,Y,SURM,LSURM,SURF,SIG0,LSURF,ARET,LARET,
     +                   NDSDE,NOREF,NDSM,NOPTIO,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( VISCO-ELAS )
C    ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C    PARAMETRE : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C    ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : NADIA LABED PARIS 6 1992
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SURF(NDSM,4,*),BE(NDSM,*),ARET(NDSM,4,*),
     +                 SURM(*),SIG0(NDSM,6,*),
     +                 X21,Y21,X31,Y31,X32,Y32,DELTA,DELT1,ES,ELAS
      DIMENSION NOREF(*),NOTELM(*),NOTELF(*)
      COMMON/THELA0/IN1,INDICS,INDICA,INDICP,X21,X31,Y21,Y31,X32,Y32,
     +              DELTA,ES(12),ELAS(12),NWW(958)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO) 
      NMMAST  = 12*NBREMO * NDSM
      NSTOC   = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 2
      LSURF  = 12*NBREMO * NDSM
      IF ( NOPTIO .GE. 3 ) LSURF = LSURF + 18*NBREMO * NDSM
      LSURM = 12*NBREMO
      IF ( NOPTIO .EQ. 2  .OR.  NOPTIO .EQ. 3 ) LSURM = 18*NBREMO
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
         DO 6 I=1,4
            DO 6 J=1,3
               IJ = 4 * ( J - 1 ) + I
               BE(N,IJ) = ((-1.D+00)**(I-1))*SURF(N,I,J) * DELT1
    6 CONTINUE
C
C   --  INTEGRATION AUX 2 EXTREMITES DES COTES (F(0)+F(1))/2.D+00  --
C
      IF( NOREF(1) .GT. 0 ) THEN
         DELT1 = DSQRT(X21*X21 + Y21*Y21) / 2.D+00
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            XX = ( X(2) + X(1) ) / 2.
            YY = ( Y(2) + Y(1) ) / 2.
            CALL SPEFOF(NOREF(1),XX,YY,Z,NDSM,NCOMP,ARET(1,1,1))
         END IF
         DO 8 N=1,NDSM
            BE(N,1) = BE(N,1) + DELT1*ARET(N,1,1)
            BE(N,2) = BE(N,2) - DELT1*ARET(N,2,1)
            BE(N,5) = BE(N,5) + DELT1*ARET(N,1,1) 
            BE(N,6) = BE(N,6) - DELT1*ARET(N,2,1)
            BE(N,3) = BE(N,3) + DELT1*ARET(N,3,1)
            BE(N,4) = BE(N,4) - DELT1*ARET(N,4,1)
            BE(N,7) = BE(N,7) + DELT1*ARET(N,3,1)
            BE(N,8) = BE(N,8) - DELT1*ARET(N,4,1)
    8    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         DELT1 = DSQRT(X32*X32 + Y32*Y32) / 2.D+00
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            XX = ( X(3) + X(2) ) / 2.
            YY = ( Y(3) + Y(2) ) / 2.
            CALL SPEFOF(NOREF(2),XX,YY,Z,NDSM,NCOMP,ARET(1,1,2))
         END IF
         DO 11 N=1,NDSM
            BE(N,5) = BE(N,5) + DELT1*ARET(N,1,2)
            BE(N,6) = BE(N,6) - DELT1*ARET(N,2,2)
            BE(N,9) = BE(N,9) + DELT1*ARET(N,1,2)
            BE(N,10)= BE(N,10)- DELT1*ARET(N,2,2)
            BE(N,7) = BE(N,7) + DELT1*ARET(N,3,2)
            BE(N,8) = BE(N,8) - DELT1*ARET(N,4,2)
            BE(N,11)= BE(N,11)+ DELT1*ARET(N,3,2)
            BE(N,12)= BE(N,12)- DELT1*ARET(N,4,2)
   11    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         DELT1 = DSQRT(X31*X31 + Y31*Y31) / 2.D+00
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            XX = ( X(3) + X(1) ) / 2.
            YY = ( Y(3) + Y(1) ) / 2.
            CALL SPEFOF(NOREF(3),XX,YY,Z,NDSM,NCOMP,ARET(1,1,3))
         END IF
         DO 14 N=1,NDSM
            BE(N,1) = BE(N,1) + DELT1*ARET(N,1,3)
            BE(N,2) = BE(N,2) - DELT1*ARET(N,2,3)
            BE(N,9) = BE(N,9) + DELT1*ARET(N,1,3)
            BE(N,10)= BE(N,10)- DELT1*ARET(N,2,3)
            BE(N,3) = BE(N,3) + DELT1*ARET(N,3,3)
            BE(N,4) = BE(N,4) - DELT1*ARET(N,4,3)
            BE(N,11)= BE(N,11)+ DELT1*ARET(N,3,3)
            BE(N,12)= BE(N,12)- DELT1*ARET(N,4,3)
   14    CONTINUE
      END IF
C 
C  PAS DE CONTRAINTE INITIALE ET PAS DE CONTRAINTES THERMIQUES
C
      END
