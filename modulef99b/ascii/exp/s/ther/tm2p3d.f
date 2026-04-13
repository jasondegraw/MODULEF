      SUBROUTINE TM2P3D(M,DM,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURFAM,LSURFM,NFPOBA,LCPT,AE)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C    ---   INTERPOLATION D HERMITE P3 PRIME (ON ELIMINE LE BARYCENTRE)
C          SUR UN TRIANGLE DROIT
C    PARAMETRES D''ENTREE :  VOIR TM2P1D
C    ---------------------
C    PARAMETRE RESULTAT :
C    --------------------
C    AE  : MATRICE DE MASSE STOCKE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE LA GAUCHE VERS LA DROITE. 45 COEFFICIENTS
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : L. FERRAGUT  LAN      PARIS  JUIN 1980
C    ................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION DM(*),AIJ(45),X21,Y21,X31,Y31,DELTA,
     +                 A(9,9),B(45),BE(45)
      DIMENSION AE( *),SURFAM(*),M(*),NOTELM(*)
      COMMON/THELA0/I,INDICS,INDICH,I1,I2,I3,
     +              X21,Y21,X31,Y31,A,DELTA,B,NMMMM(756)
      DATA IA2P3D/0/
C
      N2P3D = ICHAR4('2P3D')
      NMMAST = 45
      NSTOC = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LSURFM = 1
         CALL FINDEL(M,5,N2P3D,IA2P3D,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2P3D,IA2P3D)
      IF ( IA2P3D .LE. 0 ) CALL FINDEL(M,5,N2P3D,IA2P3D,NFPOBA)
      DO 1 I=1,45
         IA1=(IA2P3D+1)/2
         AIJ(I)=DM(IA1+I)
    1 CONTINUE
      IF ( INDICS .LE. 0 ) THEN
         X21 = DBLE(X(2))-DBLE(X(1))
         X31 = DBLE(X(3))-DBLE(X(1))
         Y21 = DBLE(Y(2))-DBLE(Y(1))
         Y31 = DBLE(Y(3))-DBLE(Y(1))
         DELTA =X21*Y31-X31*Y21
         INDICS=1
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1) + X(2) + X(3) ) / 3.
         YG = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SURFAM)
      END IF
      DO 2 I=1,45
         B(I) = DBLE(SURFAM(1))*DELTA*AIJ(I)
    2 CONTINUE
C
C     PASSAGE DES DEGRES DE LIBERTE SELON LES ARETES AUX DEGRES
C     DE LIBERTE SELON LA REFERENCE OXY
C
      IF ( INDICH .EQ. 0 ) THEN
         DO 4 I1=1,9
            DO 5 I2=1,9
               A(I2,I1)=0.D0
    5       CONTINUE
    4    CONTINUE
         A(1,1) = 1.D0
         A(4,4) = 1.D0
         A(7,7) = 1.D0
         A(2,2) = X21
         A(3,2) = X31
         A(2,3) = Y21
         A(3,3) = Y31
         A(5,5) = DBLE(X(3))-DBLE(X(2))
         A(6,5) = -X21
         A(5,6) = DBLE(Y(3))-DBLE(Y(2))
         A(6,6) = -Y21
         A(8,8) = -X31
         A(9,8) = DBLE(X(2))-DBLE(X(3))
         A(8,9) = -Y31
         A(9,9) = DBLE(Y(2))-DBLE(Y(3))
         INDICH = 1
      END IF
C     --  CALCUL DU PRODUIT TA*B*A
      CALL TABA0D (9,9,A,B,BE)
      DO 3 I=1,45
    3    AE(I) = BE(I)
      END
