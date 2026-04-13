      SUBROUTINE EMNC2X(NNO,NPO,X,Y,Z,NPI,IJT,POIDS,    
     +                  VP,VDPQ1,VDPQ2,NOTELM,NDSDE,VOL,AE,LVECT,
     +                  DELTA,DF,DFINV,XINT,YINT,ZINT,A2,T)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE D UN ELEMENT
C  ---     HEXA3Q2D OU HEXA3Q2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  INDIC       : OPTION DE TRAITEMENT CALCULEE A PARTIR DE NOTEL
C  NTYP        : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C  NPE         : NOMBRE DE POINTS DE L ELEMENT
C  X,Y,Z       : COORDONNEES DES NOEUDS DE L ELEMENT
C  VOL         : MASSE VOLUMIQUE CONSTANTE SUR L ELEMENT
C  IJT         : PERMUTATION
C  NPI         : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                SUR LE CUBE DE REFERENCE
C  POIDS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  VDPQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                AUX POINTS D INTEGRATION
C  VDPQ2       : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  VP          : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  POPOQ2      : VALEURS DES PRODUITS DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS :
C  --------------------
C  AE          : MATRICE ELEMENTAIRE DE MASSE STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  :D STEER
C  ..................................................................
      DIMENSION NOTELM(*),XINT(LVECT,NPI),YINT(LVECT,NPI),
     +          ZINT(LVECT,NPI)
      REAL X(LVECT,NPO),Y(LVECT,NPO),Z(LVECT,NPO)
      DOUBLE PRECISION POIDS(NPI),VOL(LVECT),AE(LVECT,*),
     +        DELTA(LVECT,NPI),VDPQ1(3,NPO,NPI),VDPQ2(3,NNO,NPI),
     +        VP(NNO,*), DFINV(LVECT,3,3),DF(LVECT,3,3),
     +           A2(LVECT,3,NNO,NPI),T(LVECT)
      INTEGER IJT( *)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,NN(1020)
C
      NM=NNO*3*(NNO*3+1)/2
      CALL AZEROD(1,LVECT,NM,AE)
      IF ( INDICV ) 1,1,8
    1 CONTINUE
       IF (ABS(NOTELM(1)) .GE. 20) THEN
         INDICE = 2
      ELSE
         INDICE = 1
      END IF
      CALL FONBAS(3,3,NNO,NPO,NPI,VP,VP1,VDPQ2,VDPQ1,X,Y,Z,
     +            A2,XINT,YINT,ZINT,DELTA,DFINV,DF,INDICE,LVECT)
C
      INDICV=1
  8      IF ( (NOTELM(1)) .EQ. 20 ) THEN
C
          LVAL1  = 1
          NCOMP  = 1
C         CALL SPUVEL('ROTC',NDSDE,XINT(1,NBAR),YINT(1,NBAR),
C     +    ZINT(1,NBAR),LVAL1,NCOMP,LVECT,VOL,1) 
C   CORRECTION RAPIDE CAR NBAR PAS INITIALISE
         CALL SPUVEL('ROTC',NDSDE,XINT,YINT,
     +    ZINT,LVAL1,NCOMP,LVECT,VOL,1)
        ENDIF
         DO 11 J=1,NNO
         DO 11 I=1,J
         DO 12 LV=1,LVECT
          T(LV) = 0.D+00
           DO 10 L=1,NPI
               T(LV) = T(LV) + VP(J,L) * VP(I,L) * POIDS(L) *
     1                  DELTA(LV,L)
   10       CONTINUE
   12     CONTINUE
C          BLOC 11
C          -------
           II = MIN(IJT(I),IJT(J))
           JJ = MAX(IJT(I),IJT(J))
           K  = JJ*(JJ-1)/2+II
            DO 13 LV=1,LVECT
            AE(LV,K) =VOL(LV)*T(LV)
   13       CONTINUE
C
C          BLOC 22
C          -------
           II = MIN(IJT(NNO+I),IJT(NNO+J))
           JJ = MAX(IJT(NNO+I),IJT(NNO+J))
           K  = JJ*(JJ-1)/2+II
C
            DO 14 LV=1,LVECT
            AE(LV,K) =VOL(LV)*T(LV)
   14       CONTINUE
C          BLOC 33
C          -------
           II = MIN(IJT(2*NNO+I),IJT(2*NNO+J))
           JJ = MAX(IJT(2*NNO+I),IJT(2*NNO+J))
           K  = JJ*(JJ-1)/2+II
            DO 15 LV=1,LVECT
            AE(LV,K) =VOL(LV)*T(LV)
   15       CONTINUE
   11 CONTINUE
      END
