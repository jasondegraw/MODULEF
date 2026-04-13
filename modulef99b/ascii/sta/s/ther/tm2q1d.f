      SUBROUTINE TM2Q1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C   ---   DIAGONALE
C         INTERPOLATION LAGRANGE DEGRE 1 SUR LE QUADRANGLE DROIT
C   PARAMETRES D''ENTREE :  VOIR TM2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   -------------------
C  AE     : MATRICE DE MASSE DIAGONALE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY IRIA OCTOBRE 1978
C  ....................................................................
      DIMENSION X(*),Y(*),SUR(*),AE( *),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,X41,
     +            Y41,X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,NWW(1004)
C
      NSTOC  = 0
      NMMAST = 4
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LSUR   = 1
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21  = X(2) - X(1)
         Y21  = Y(2) - Y(1)
         X31  = X(3) - X(1)
         Y31  = Y(3) - Y(1)
         X32  = X(3) - X(2)
         Y32  = Y(3) - Y(2)
         X41  = X(4) - X(1)
         Y41  = Y(4) - Y(1)
         X42  = X(4) - X(2)
         Y42  = Y(4) - Y(2)
         X43  = X(4) - X(3)
         Y43  = Y(4) - Y(3)
         DELT1  = X21*Y41 - X41*Y21
         DELT2  = X21*Y32 - X32*Y21
         DELT3  = X32*Y43 - X43*Y32
         DELT4  = X41*Y43 - X43*Y41
         INDICS = 1
      END IF
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
      R  = SUR(1)/4.
C
      AE(1)  = DELT1*R
      AE(2)  = DELT2*R
      AE(3)  = DELT3*R
      AE(4)  = DELT4*R
      END
