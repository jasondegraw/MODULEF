      SUBROUTINE TC2P2C(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,NOREF,AE,IAE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DU VECTEUR FLUX THERMIQUE
C    ---   INTERPOLATION DE LAGRANGE P2 SUR UN TRIANGLE ISOPARAMETRIQUE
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
      DIMENSION DELTAJ(3),DEL11(3),DEL12(3),DEL22(3),DEL21(3),
     +          DF11(3),DF12(3),DF21(3),DF22(3),DPX(3,6),DPY(3,6)
      INTEGER NOREF(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,X31,X41,X42,X54,X61,X63,X65,
     +              Y21,Y31,Y41,Y42,Y54,Y61,Y63,Y65,DELTA(6),DESUR(3),
     +              POIDA(3),NWW(992)
C
      DATA DPX/ -1.00,1.00,-1.00,  2*1.00,-1.00, 4*0.00,-2.00,2.00,
     +         0.00,2*2.00,  0.00,2*-2.00 /
      DATA DPY/ -1.00,1.00,-1.00,  3*0.00,  -1.00,2*1.00, 2*-2.00,0.00,
     +         2*2.00,0.00,  2.00,-2.00,0.00 /
C
C     DPX : VALEUR DE LA DERIVEE PAR RAPPORT A X AUX NOEUDS MILIEU DE
C           COTE,SUR LE TRIANGLE DE REFERENCE
C     DPY : MEME CHOSE AVEC DERIVEE PAR RAPPORT A Y
C
      NSTOC = -1
C
      IF ( NOCAL .LE. 1 ) THEN
         NMMAST = 34
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 3
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21 = (X(2)) - (X(1))
         Y21 = (Y(2)) - (Y(1))
         X31 = (X(3)) - (X(1))
         Y31 = (Y(3)) - (Y(1))
         X41 = (X(4)) - (X(1))
         Y41 = (Y(4)) - (Y(1))
         X42 = (X(4)) - (X(2))
         Y42 = (Y(4)) - (Y(2))
         X54 = (X(5)) - (X(4))
         Y54 = (Y(5)) - (Y(4))
         X61 = (X(6)) - (X(1))
         Y61 = (Y(6)) - (Y(1))
         X63 = (X(6)) - (X(3))
         Y63 = (Y(6)) - (Y(3))
         X65 = (X(6)) - (X(5))
         Y65 = (Y(6)) - (Y(5))
         INDICS = 1
      END IF
C
      DF11(1) = 2.00*Y54+Y61+Y63
      DF11(2) = 2.00*Y54-Y61-Y63
      DF11(3) = Y31
C
      DF12(1) = -Y21
      DF12(2) =  2.00*Y65+Y41+Y42
      DF12(3) = (2.00*Y65-Y41-Y42)
C
      DF21(1) = -(2.00*X54+X61+X63)
      DF21(2) = -(2.00*X54-X61-X63)
      DF21(3) = -X31
C
      DF22(1) = X21
      DF22(2) = -(2.00*X65+X41+X42)
      DF22(3) = -(2.00*X65-X41-X42)
C
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = - ( X(1) + X(2) + X(3) )  + 4. * ( X(4) + X(5) + X(6) )
         YG = - ( Y(1) + Y(2) + Y(3) )  + 4. * ( Y(4) + Y(5) + Y(6) )
         XG = XG / 9.
         YG = YG / 9.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURFAC(1))
      END IF
C
      IF ( NOTELM(1) .GT. 0 ) THEN
C        --   MATERIAU ISOTROPE
         C1 = - SURFAC(1)
         DO 5 I=1,3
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
         DO 7 I=1,3
            DELTAJ(I) = (DF11(I)*DF22(I)-DF12(I)*DF21(I))
            DEL11(I) = ( C1*DF11(I) + C2*DF21(I) ) / DELTAJ(I)
            DEL12(I) = ( C1*DF12(I) + C2*DF22(I) ) / DELTAJ(I)
            DEL22(I) = ( C2*DF12(I) + C3*DF22(I) ) / DELTAJ(I)
            DEL21(I) = ( C2*DF11(I) + C3*DF21(I) ) / DELTAJ(I)
    7    CONTINUE
      END IF
C
      IDECAL = 10
      NBAR   = 3
C     -- LE FLUX SUR LES ARETES :
      DO 100 I=1,3
         N16 = 10 + 2*NBAR + 6*(I-1)
         I1 = I  + 1
         IF ( I .EQ. 3 ) THEN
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
  100 CONTINUE
C     -- DESCRIPTEUR :
      IAE( 1) = 1
      IAE( 2) = 10
      IAE( 3) = IDECAL
      IAE( 4) = 1
      IAE( 5) = 2
      IAE( 6) = 3
      IAE( 7) = 2
      IAE( 8) = 1
      IAE( 9) = 6
      IAE(10) = 0
      NMMAST  = 34
      END
