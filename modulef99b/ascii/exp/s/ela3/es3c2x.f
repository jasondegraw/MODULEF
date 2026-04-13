      SUBROUTINE ES3C2X(NNO,NPO,NBFACE,NPOF,NNOF,NOREF,NDSM,NOTELF,
     +                  NDSDE,NPI,POIDS,NPIS,POISMS,IJT,NLOC,X,Y,Z,
     +                  VOL,SUR,VP,VP1,VDPQ2,VDPQ1,VDPSQ1,VPS,VPS1,
     +                  BE,LVECT,DELTA,DF,DFINV,XINT,YINT,ZINT,
     +                  XS,YS,ZS,DELTS,FF1,FF2,FF3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :   CALCUL DU SECOND MEMBRE ELEMENTAIRE
C     ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRES D ENTREE
C     -------------------
C     NNO           : NOMBRE DE NOEUDS DE L ELEMENT
C     NPO           : NOMBRE DE POINTS DE L ELEMENT
C     NBFACE        : NOMBRE DE FACES DE L ELEMENT
C     NPOF          : NOMBRE DE POINTS D UNE FACE D UN ELEMENT
C     NNOF          : NOMBRE DE NOEUDS D UNE FACE D UN ELEMENT
C     NOREF         : NUMERO DE REFERENCE DE L ELEMENT TRAITE
C     NDSM          : NOMBRE DE SECONDS MEMBRES
C     NOTELF        : OPTION DE TRAITEMENT DE L  ELEMENT
C     NDSDE         : NUMERO DU SOUS DOMAINE
C     NPI           : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                     SUR LE CUBE DE REFERENCE
C     POIDS         : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C     NPIS          : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                     SUR LE CARRE DE REFERENCE
C     POISMS        : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C     IJT           : PERMUTATION
C     NLOC          : NUMERO DES NOEUDS DES FACES
C     X,Y,Z         : COORDONNEES DES NOEUDS DE L ELEMENT
C     VOL,SUR       : DONNEES VOLUMIQUES ET SURFACIQUES
C     VP            : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VP1           :  VALEUR DES POLYNOMES DE BASE (GEOMETRIE - FT)
C     VDPQ2         : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VDPQ1         : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3
C                   AUX POINTS D INTEGRATION
C     VDPSQ1        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2
C                   AUX POINTS D INTEGRATION
C     VPS           : VALEURS DES POLYNOMES DE BASE DE Q'2(R2)
C     VPS1          : VALEURS DES POLYNOMES DE BASE (GEOMETRIE -FT) FAC
C                   AUX POINTS D INTEGRATION
C     LVECT         : LONGUEUR MAXIMUM DES VECTEURS
C     DELTA         :  JACOBIEN  VOLUME
C     DF            :
C     DFINV         :
C     XINT,YINT,ZINT:  COORDONNEES DES POINTS D'INTEGRATION  VOLUME
C     XS,YS,ZS      :  COORDONNEES DES POINTS ???
C     DELTS         :  JACOBIEN FACE
C     FF1,FF2,FF3   :  COORDONNEES DES POINTS D'INTEGRATION  FACE
C     PARAMETRES RESULTATS
C     --------------------
C     BE            : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :  D STEER   M VIDRASCU 1990
C  ...................................................................
      DOUBLE PRECISION POIDS(NPI),POISMS(NPIS),BE(LVECT,NDSM,3,NNO),
     +       VOL(NDSM,3,NPI,LVECT),SUR(NDSM,3,NPIS,LVECT,NBFACE),
     +       VP(NNO,NPI),VDPQ2(3,NNO,NPI),VDPQ1(3,NPO,NPI),
     +       VDPSQ1(2,NPOF,NPIS),
     +       VPS(NNOF,*),S, VP1(NPO,*), VPS1(NPOF,*),
     +       DF(LVECT,3,3),DFINV(LVECT,3,3),
     +       DELTA(LVECT,*),DELTS(LVECT,9)
      INTEGER IJT( *),NOREF(LVECT,*),NLOC(NNOF,*)
      DIMENSION X(LVECT,NPO),Y(LVECT,NPO),Z(LVECT,NPO),
     +          XS(LVECT,NPOF),YS(LVECT,NPOF),ZS(LVECT,NPOF),
     +          NOTELF(LVECT,*),A2(1)
      DIMENSION XINT(LVECT,NPI),YINT(LVECT,NPI),ZINT(LVECT,NPI),
     +          FF1(LVECT,10),FF2(LVECT,10),FF3(LVECT,10)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,NWW(1020)
C
      IF ( INDICV .NE. 1) THEN
         IF (ABS(NOTELF(1,1)) .GE. 20) THEN
          INDICE = 3
         ELSE
          INDICE = 0
         END IF
         CALL FONBAS(3,3,NNO,NPO,NPI,VP,VP1,VDPQ2,VDPQ1,X,Y,Z,
     +               A2,XINT,YINT,ZINT,DELTA,DFINV,DF,INDICE,LVECT)
         INDICV = 1
      END IF
C   TERMES DE VOLUME
C   ----------------
      IF ( IABS(NOTELF(1,1)) .GE. 20 ) THEN
           LVOL = 3
           CALL SPUVEL('EFOO',NDSDE,XINT(1,1),YINT(1,1),
     +                 ZINT(1,1),NDSM,LVOL,LVECT,VOL(1,1,1,1),NPI)
      ENDIF
C
C
C   TERMES DE VOLUME
C
      NM=NNO*3 *LVECT
      CALL AZEROD(1,NDSM,NM,BE)
      DO 12 J=1,NNO
      DO 12 N=1,NDSM
      DO 12 I=1,3
      DO 12 L=1,NPI
      DO 12 LV = 1,LVECT
         BE(LV,N,I,J) = BE(LV,N,I,J) +
     +                  VP(J,L)*POIDS(L)*DELTA(LV,L)*VOL(N,I,L,LV)
   12 CONTINUE
C
C    TERMES DE BORDS
C
      DO 26 LV=1,LVECT
      DO 26 NF=1,NBFACE
      IF(NOREF(LV,NF) .GT. 0) THEN
C
        DO 115 I=1,NPOF
              XS(LV,I) = X(LV,NLOC(I,NF))
              YS(LV,I) = Y(LV,NLOC(I,NF))
              ZS(LV,I) = Z(LV,NLOC(I,NF))
115      CONTINUE
          IF (ABS(NOTELF(LV,1+NF)) .GE. 20) THEN
            INDICE = 3
          ELSE
            INDICE = 0
          END IF
          CALL FONBAS(3,2,NNOF,NPOF,NPIS,VP,VPS1,VDPQ2,VDPSQ1,XS,
     +               YS,ZS,A2,FF1,FF2,FF3,DELTS,DFINV,DF,INDICE,LVECT)
         IF (ABS(NOTELF(LV,1+NF)) .GE. 20 ) THEN
           LSUR = 3
           DO 5 L=1,NPIS
              CALL SPUVEL('EFOF',NOREF(LV,NF),FF1(LV,L),FF2(LV,L),
     +                   FF3(LV,L),NDSM,LSUR,1,SUR(1,1,L,LV,NF),1)
  5        CONTINUE
          ENDIF
         DO 23 J=1,NNOF
         DO 23 N=1,NDSM
         DO 23 I=1,3
         DO 23 L=1,NPIS
              BE(LV,N,I,NLOC(J,NF)) = BE(LV,N,I,NLOC(J,NF))+VPS(J,L)
     +                      *DELTS(LV,L)* POISMS(L)* SUR(N,I,L,LV,NF)
   23      CONTINUE
      END IF
   26 CONTINUE
      END
