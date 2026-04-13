      SUBROUTINE TC2Q2C(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,NOREF,AE,IAE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DU VECTEUR FLUX THERMIQUE
C    ---   INTERPOLATION LAGRANGE Q2 SUR UN QUADRANGLE ISOPARAMETRIQUE
C    PARAMETRES D'ENTREE :  VOIR TC2P1D
C    -------------------
C    PARAMETRE RESULTAT :
C    ------------------
C    AE     : TABLEAU DES VECTEURS FLUX DE CHAQUE ARETE
C    IAE    : TABLEAU EN EQUIVALENCE AVEC LE PRECEDENT LORS DE L APPEL
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : PL. GEORGE INRIA 1988
C   ....................................................................
      DIMENSION SURFAC(*),AE(*),IAE(*),X(*),Y(*)
      DIMENSION DELTAJ(4),DEL11(4),DEL12(4),DEL22(4),DEL21(4),
     +          DF11(4),DF12(4),DF21(4),DF22(4),DPX(4,8),DPY(4,8)
      INTEGER NOREF(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,DELTA(9),F11(9),F12(9),
     +              F21(9),F22(9),DESUR(3),POIDA(3),DFINV(4,9),TH(2,2),
     +              DFIDP(2,8,9),AUX11(36),NXX(749)
C
      DATA DPX/-1.00 , 1.00 , 0.00 ,-1.00 , 1.00 , 1.00 , 0.00 ,-1.00 ,
     +          0.00 , 1.00 , 1.00 ,-1.00 , 0.00 , 1.00 ,-1.00 ,-1.00 ,
     +          0.00 ,-2.00 , 0.00 , 2.00 , 0.00 , 1.00 , 0.00 , 1.00 ,
     +          0.00 ,-2.00 , 0.00 , 2.00 , 0.00 ,-1.00 , 0.00 ,-1.00/
      DATA DPY/-1.00 , 0.00 , 1.00 ,-1.00 ,-1.00 ,-1.00 , 1.00 , 0.00 ,
     +         -1.00 , 1.00 , 1.00 , 0.00 ,-1.00 , 0.00 , 1.00 , 1.00 ,
     +         -1.00 , 0.00 ,-1.00 , 0.00 , 2.00 , 0.00 ,-2.00 , 0.00 ,
     +          1.00 , 0.00 , 1.00 , 0.00 , 2.00 , 0.00 ,-2.00 , 0.00/
C
C     DPX : VALEUR DE LA DERIVEE PAR RAPPORT A X AUX NOEUDS MILIEU DE
C           COTE,SUR LE QUADRANGLE DE REFERENCE
C     DPY : MEME CHOSE AVEC DERIVEE PAR RAPPORT A Y
C
      NSTOC = -1
C
      IF ( NOCAL .LE. 1 ) THEN
         NMMAST = 50
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 3
         RETURN
      END IF
C
         X21 = X(2) - X(1)
         Y21 = Y(2) - Y(1)
         X32 = X(3) - X(2)
         Y32 = Y(3) - Y(2)
         X41 = X(4) - X(1)
         Y41 = Y(4) - Y(1)
         X43 = X(4) - X(3)
         Y43 = Y(4) - Y(2)
         X51 = X(5) - X(1)
         Y51 = Y(5) - Y(1)
         X52 = X(5) - X(2)
         Y52 = Y(5) - Y(2)
         X53 = X(5) - X(3)
         Y53 = Y(5) - Y(3)
         X61 = X(6) - X(1)
         Y61 = Y(6) - Y(1)
         X62 = X(6) - X(2)
         Y62 = Y(6) - Y(2)
         X63 = X(6) - X(3)
         Y63 = Y(6) - Y(3)
         X73 = X(7) - X(3)
         Y73 = Y(7) - Y(3)
         X74 = X(7) - X(4)
         Y74 = Y(7) - Y(4)
         X84 = X(8) - X(4)
         Y84 = Y(8) - Y(4)
         X85 = X(8) - X(5)
         Y85 = Y(8) - Y(5)
         X86 = X(8) - X(6)
         Y86 = Y(8) - Y(6)
         X87 = X(8) - X(7)
         Y87 = Y(8) - Y(7)
C
      DF11(1) =   Y61 + Y62 + Y73 + Y84 + Y85
      DF11(2) =   Y32
      DF11(3) = - Y61 - Y62 - Y53 - Y84 - Y87
      DF11(4) =   Y41
C
      DF12(1) = - Y21
      DF12(2) =   Y51 + Y52 + Y73 + Y74 + Y86
      DF12(3) =   Y43
      DF12(4) = - Y51 - Y52 - Y63 - Y74 + Y87
C
      DF21(1) = - X61 - X62 - X73 - X84 - X85
      DF21(2) = - X32
      DF21(3) =   X61 + X62 + X53 + X84 + X87
      DF21(4) = - X41
C
      DF22(1) =   X21
      DF22(2) = - X51 - X52 - X73 - X74 - X86
      DF22(3) = - X43
      DF22(4) =   X51 + X52 + X63 + X74 - X87
C
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = - ( X(1)+X(2)+X(3)+X(4) )  + 2. * ( X(5)+X(6)+X(7)+X(8) )
         YG = - ( Y(1)+Y(2)+Y(3)+Y(4) )  + 2. * ( Y(5)+Y(6)+Y(7)+Y(8) )
         XG = XG / 4.
         YG = YG / 4.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURFAC(1))
      END IF
C
      IF ( NOTELM(1) .GT. 0 ) THEN
C        --   MATERIAU ISOTROPE
         C1 = - SURFAC(1)
         DO 5 I=1,4
            DELTAJ(I) = (DF11(I)*DF22(I)-DF12(I)*DF21(I))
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
            DELTAJ(I) = (DF11(I)*DF22(I)-DF12(I)*DF21(I))
            DEL11(I) = ( C1*DF11(I) + C2*DF21(I) ) / DELTAJ(I)
            DEL12(I) = ( C1*DF12(I) + C2*DF22(I) ) / DELTAJ(I)
            DEL22(I) = ( C2*DF12(I) + C3*DF22(I) ) / DELTAJ(I)
            DEL21(I) = ( C2*DF11(I) + C3*DF21(I) ) / DELTAJ(I)
    7    CONTINUE
      END IF
C
      IDECAL = 10
      NBAR   = 4
C     -- LE FLUX SUR LES ARETES :
      DO 100 I=1,4
         N16 = 10 + 2*NBAR + 8*(I-1)
         I1 = I  + 1
         IF ( I .EQ. 4 ) THEN
             I1 = 1
         END IF
C        -- LA NORMALE NON NORMALISEE
         AUX1 =  Y(I1) - Y(I)
         AUX2 =- X(I1) + X(I)
C
         IAE(IDECAL+1) = I
         IAE(IDECAL+2) = NOREF(I)
         IDECAL = IDECAL + 2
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
      IAE( 9) = 8
      IAE(10) = 0
      NMMAST  = 50
      END
