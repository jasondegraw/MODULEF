      SUBROUTINE TMAP1X(NBPOLY,NPI,POIDS,POL,DPOL,ROT,NDSDE,R,Z,NOTELM,
     +                  AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT TRIA AP1D
C --
C PARAMETRES D ENTREE :
C ---------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : LES POIDS DE CETTE FORMULE D INTEGRATION
C POL    : VALEUR DES POLYNOMES DE BASE P1 LAGRANGE SUR LE RECTANGLE
C          UNITE AUX POINTS D'INTEGRATION
C           POL(I,  L)  = P(I) (XL)
C DPOL   : IDEM POUR LES DERIVEES DE CES POLYNOMES
C          DPOL(I,J,L)  =DP(J)/DX(I) (XL)
C ROT    : CAPACITE CALORIFIQUE SURFACIQUE
C NDSDE  : NO DE SOUS-DOMAINE DE L ELEMENT
C R      : RAYON AUX 3 POINTS DE L ELEMENT COURANT
C Z      : COTE  AUX 3 POINTS DE L ELEMENT COURANT
C NOTELM : NOTELM(1) OPTION DE TRAITEMENT DE LA SURFACE
C PARAMETRE RESULTAT :
C --------------------
C AE     : MATRICE DE MASSE STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DOUBLE PRECISION POL,DPOL,F1,F2,DFM1,POIDEL,DP,S,RO,
     +                 POIDS,D2PI
      DIMENSION POL(3,*),DPOL(2,3,*),R(*),Z(*),AE( *),POIDS(NPI),
     +          NOTELM(*),ROT(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(4),F2(4),DFM1(4,3),POIDEL(3),DP(2,3,3),
     +              NZW(936)
C
      IF( INDICS .LE. 0 ) THEN
C
         CALL T1AP1D(NBPOLY,NPI,POIDS,POL,DPOL,R,Z)
      END IF
C
C     F1 , F2 , DFM1 , POIDEL , DP PRETS A L EMPLOI
C
      IF(ABS( NOTELM(1) ) .NE. 20) GOTO 6
      RD = F1(4)
      ZD = F2(4)
      LONG   = 1
      N      = 0
      CALL SPUTTH('CAPA',NDSDE,RD,ZD,N,LONG,ROT(1))
C
    6 N    = 0
      RO   = ROT(1)
      DO 3 J=1,NBPOLY
         DO 4 I=1,J
            S = 0.D0
            DO 5 L=1,NPI
               S = S + POIDEL(L) * POL(J,L) * POL(I,L)
    5       CONTINUE
            N     = N + 1
            AE(N) = S * RO
    4    CONTINUE
    3 CONTINUE
      END
