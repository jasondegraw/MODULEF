      SUBROUTINE TC2Q2D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,NOREF,AE,IAE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DU VECTEUR FLUX THERMIQUE
C   ---  INTERPOLATION DE LAGRANGE Q2 SUR UN QUADRANGLE DROIT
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
     +          DF11(4),DF12(4),DF21(4),DF22(4),DPX(4,9),DPY(4,9)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,DELTA(9),F11(9),F12(9),
     +              F21(9),F22(9),DESUR(3),POIDA(3),DFINV(4,9),TH(2,2),
     +              DFIDP(2,9,9),AUX11(45),NXX(722)
C
      DATA DPX/ -1.00 , 0.00 , 0.00 , 0.00 , 1.00 , 0.00 , 0.00 , 0.00 ,
     +           0.00 , 0.00 , 1.00 , 0.00 , 0.00 , 0.00 ,-1.00 , 0.00 ,
     +           0.00 , 0.00 , 0.00 , 0.00 , 0.00 , 3.00 , 0.00 ,-1.00 ,
     +           0.00 , 0.00 , 0.00 , 0.00 , 0.00 , 1.00 , 0.00 ,-3.00 ,
     +           0.00 ,-4.00 , 0.00 , 4.00 /
C
      DATA DPY/  0.00 , 0.00 , 0.00 ,-1.00 , 0.00 ,-1.00 , 0.00 , 0.00 ,
     +           0.00 , 1.00 , 0.00 , 0.00 , 0.00 , 0.00 , 0.00 , 1.00 ,
     +          -3.00 , 0.00 , 1.00 , 0.00 , 0.00 , 0.00 , 0.00 , 0.00 ,
     +          -1.00 , 0.00 , 3.00 , 0.00 , 0.00 , 0.00 , 0.00 , 0.00 ,
     +           4.00 ,  0.00 ,-4.00 ,0.00 /
C
C     DPX : VALEUR DE LA DERIVEE PAR RAPPORT A X AUX NOEUDS MILIEU DE
C           COTE,SUR LE QUADRANGLE DE REFERENCE
C     DPY : MEME CHOSE AVEC DERIVEE PAR RAPPORT A Y
C
      NSTOC = -1
      IF ( NOCAL .LE. 1) THEN
         NMMAST = 54
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 3
         RETURN
      ENDIF
C
         X21 = X(2) - X(1)
         X31 = X(3) - X(1)
         X32 = X(3) - X(2)
         X41 = X(4) - X(1)
         X42 = X(4) - X(2)
         X43 = X(4) - X(3)
C
         Y21 = Y(2) - Y(1)
         Y31 = Y(3) - Y(1)
         Y32 = Y(3) - Y(2)
         Y41 = Y(4) - Y(1)
         Y42 = Y(4) - Y(2)
         Y43 = Y(4) - Y(3)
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
         XG     = X(9)
         YG     = Y(9)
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
         N16 = 10 + 2*NBAR + 9*(I-1)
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
         AE(N16+5) =  AUX1 * ( DEL11(I)*DPX(I,5)+DEL12(I)*DPY(I,5) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,5)+DEL22(I)*DPY(I,5) )
         AE(N16+6) =  AUX1 * ( DEL11(I)*DPX(I,6)+DEL12(I)*DPY(I,6) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,6)+DEL22(I)*DPY(I,6) )
         AE(N16+7) =  AUX1 * ( DEL11(I)*DPX(I,7)+DEL12(I)*DPY(I,7) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,7)+DEL22(I)*DPY(I,7) )
         AE(N16+8) =  AUX1 * ( DEL11(I)*DPX(I,8)+DEL12(I)*DPY(I,8) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,8)+DEL22(I)*DPY(I,8) )
         AE(N16+9) =  AUX1 * ( DEL11(I)*DPX(I,9)+DEL12(I)*DPY(I,9) )
     +             +  AUX2 * ( DEL21(I)*DPX(I,9)+DEL22(I)*DPY(I,9) )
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
      IAE( 9) = 9
      IAE(10) = 0
      NMMAST  = 54
      END
