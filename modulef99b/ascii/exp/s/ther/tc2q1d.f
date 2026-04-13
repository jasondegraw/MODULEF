      SUBROUTINE TC2Q1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,NOREF,AE,IAE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DU VECTEUR FLUX THERMIQUE
C   ---  INTERPOLATION DE LAGRANGE Q1 SUR UN QUADRANGLE
C   PARAMETRES D'ENTREE :  VOIR TC2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : TABLEAU DES VECTEURS FLUX DE CHAQUE ARETE
C   IAE    : TABLEAU EN EQUIVALENCE AVEC LE PRECEDENT LORS DE L'APPEL
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET ANALYSE NUMERIQUE ET INRIA PARIS  1988
C   ....................................................................
      DIMENSION SURFAC(*),AE(*),X(*),Y(*)
      INTEGER IAE(*),NOREF(*),NOTELM(*)
      DIMENSION DELTAJ(4),DEL11(4),DEL12(4),DEL22(4),DEL21(4),
     +          DF11(4),DF12(4),DF21(4),DF22(4),DPX(4,4),DPY(4,4)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,X41,Y41,
     +              X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,NWW(1004)
C
      DATA DPX/-1.00 ,-0.50 ,0.00 ,-0.50 , 1.00 ,0.50 ,0.00 ,0.50 ,
     +          0.00 , 0.50 ,1.00 , 0.50 , 0.00 ,-0.50 ,-1.00 ,-0.50/
      DATA DPY/-0.50 , 0.00 ,-0.50,-1.00 ,-0.50, -1.00 ,-0.50 ,0.00 ,
     +          0.50 , 1.00 , 0.50 , 0.00, 0.50 , 0.00 , 0.50 , 1.00/
C
C     DPX : VALEUR DE LA DERIVEE PAR RAPPORT A X AUX NOEUDS MILIEU DE
C           COTE,SUR LE QUADRANGLE DE REFERENCE
C     DPY : MEME CHOSE AVEC DERIVEE PAR RAPPORT A Y
C
      NSTOC = -1
      IF ( NOCAL .LE. 1) THEN
         NMMAST = 34
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 3
         RETURN
      ENDIF
C
      IF ( INDICS .LE. 0 ) THEN
         X21 = X(2) - X(1)
         X31 = X(3) - X(1)
         X41 = X(4) - X(1)
         X32 = X(3) - X(2)
         X42 = X(4) - X(2)
         X43 = X(4) - X(3)
         Y21 = Y(2) - Y(1)
         Y31 = Y(3) - Y(1)
         Y41 = Y(4) - Y(1)
         Y32 = Y(3) - Y(2)
         Y42 = Y(4) - Y(2)
         Y43 = Y(4) - Y(3)
         INDICS = 1
      ENDIF
C
      DF11(1) =  Y31 + Y42
      DF11(2) =  Y32 + Y32
      DF11(3) =  Y31 + Y42
      DF11(4) =  Y41 + Y41
C
      DF12(1) = - 2.  * Y21
      DF12(2) = - Y21 + Y43
      DF12(3) =    2. * Y43
      DF12(4) = - Y21 + Y43
C
      DF21(1) = - X31 - X42
      DF21(2) = - 2.  * X32
      DF21(3) = - X31 - X42
      DF21(4) = - 2.  * X41
C
      DF22(1) =   2. * X21
      DF22(2) =  X21 - X43
      DF22(3) = - 2. * X43
      DF22(4) =  X21 - X43
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURFAC(1))
      END IF
C
      IF ( NOTELM(1) .GE. 0 ) THEN
C        --  MATERIAU ISOTROPE
         C1 = - SURFAC(1)
         DO 5 I=1,4
            DELTAJ(I) = (DF11(I)*DF22(I)-DF12(I)*DF21(I)) / 2.
            DELTAJ(I) = C1 / DELTAJ(I)
            DEL11(I) = DF11(I) * DELTAJ(I)
            DEL22(I) = DF22(I) * DELTAJ(I)
            DEL12(I) = DF12(I) * DELTAJ(I)
            DEL21(I) = DF21(I) * DELTAJ(I)
    5    CONTINUE
      ELSE
C        --  MATERIAU ANISOTROPE
         C1 = - SURFAC(1)
         C2 = - SURFAC(2)
         C3 = - SURFAC(3)
         DO 7 I=1,4
            DELTAJ(I) = (DF11(I)*DF22(I)-DF12(I)*DF21(I)) / 2.
            DEL11(I) = ( C1*DF11(I) + C2*DF21(I) ) / DELTAJ(I)
            DEL12(I) = ( C1*DF12(I) + C2*DF22(I) ) / DELTAJ(I)
            DEL22(I) = ( C2*DF12(I) + C3*DF22(I) ) / DELTAJ(I)
            DEL21(I) = ( C2*DF11(I) + C3*DF21(I) ) / DELTAJ(I)
    7    CONTINUE
      ENDIF
C
      IDECAL = 10
      NBAR   = 4
C     -- LE FLUX SUR LES ARETES :
      DO 100 I=1,4
         N16 = 10 + 2*NBAR + 4*(I-1)
         I1  = I + 1
         IF( I .EQ. 4 ) THEN
            I1 =  1
         END IF
C        -- LA NORMALE NON NORMALISEE
         AUX1 =   Y(I1) - Y(I)
         AUX2 = - X(I1) + X(I)
C
         AE(N16+1) =  AUX1 * ( DEL11(I)*DPX(I,1)+DEL12(I)*DPY(I,1) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,1)+DEL22(I)*DPY(I,1) )
         AE(N16+2) =  AUX1 * ( DEL11(I)*DPX(I,2)+DEL12(I)*DPY(I,2) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,2)+DEL22(I)*DPY(I,2) )
         AE(N16+3) =  AUX1 * ( DEL11(I)*DPX(I,3)+DEL12(I)*DPY(I,3) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,3)+DEL22(I)*DPY(I,3) )
         AE(N16+4) =  AUX1 * ( DEL11(I)*DPX(I,4)+DEL12(I)*DPY(I,4) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,4)+DEL22(I)*DPY(I,4) )
C
         IAE(IDECAL+1) = I
         IAE(IDECAL+2) = NOREF(I)
         IDECAL = IDECAL + 2
  100 CONTINUE
C     -- DESCRIPTEUR :
      IAE( 1) = 1
      IAE( 2) = 10
      IAE( 3) = IDECAL
      IAE( 4) = 1
      IAE( 5) = 2
      IAE( 6) = 4
      IAE( 7) = 2
      IAE( 8) = 1
      IAE( 9) = 4
      IAE(10) = 0
      NMMAST  = 34
      END
