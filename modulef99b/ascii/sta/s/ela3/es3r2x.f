      SUBROUTINE ES3R2X(NNO,NPO,NBFACE,NPOQ,NNOQ,NPOP,NNOP,NOREF,NDSM,
     +                  NOTEL,NDSDE,NPI,POIR,NPISQ,NPISP,POIQS,POIPS,
     +                  IJT,NLOC,X,Y,Z,VOL,SURF,PR,PR1,DPR,DPR1,DPQS1,
     +                  DPPS1,PQS,PQS1,PPS,PPS1,BE,LVECT,DELTA,DF,DFINV,
     +                  XINT,YINT,ZINT,XS,YS,ZS,DELTS,FF1,FF2,FF3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :   CALCUL DU SECOND MEMBRE ELEMENTAIRE
C     ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRES D ENTREE
C     -------------------
C     NPE           : NOMBRE DE POINTS DE L ELEMENT
C     NPFACE        : NOMBRE DE POINTS D UNE FACE D UN ELEMENT
C     NCFACE        : NOMBRE DE POINTS D UNE FACE QUAD. D UN ELEMENT
C                    COURBE
C     NTFACE        : NOMBRE DE POINTS D UNE FACE TRIANG D UN ELEMENT
C     NOREF         : NUMERO DE REFERENCE DE L ELEMENT TRAITE
C     NDSM          : NOMBRE DE SECONDS MEMBRES
C     NPI           : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CUBE DE REFERENCE
C     POIDS         : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C     NPIS          : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CARRE DE REFERENCE
C     POISMS        : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C     IJT           : PERMUTATION
C     X,Y,Z         : COORDONNEES DES NOEUDS DE L ELEMENT
C     VOL,SURF      : DONNEES VOLUMIQUES ET SURFACIQUES
C     POLQ2         : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VDPQ2         : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VDPSQ2        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q'2(2
C                   AUX POINTS D INTEGRATION
C     VDPQ1         : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3
C                   AUX POINTS D INTEGRATION
C     VDPSQ1        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2
C                   AUX POINTS D INTEGRATION
C     VPS           : VALEURS DES POLYNOMES DE BASE DE Q'2(R2)
C                   AUX POINTS D INTEGRATION
C     PARAMETRES RESULTATS
C     --------------------
C     BE            : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR   : D. STEER 1990
C  ...................................................................
      DOUBLE PRECISION POIR(NPI),POIQS(NPISQ),POIPS(NPISP),
     +   BE(LVECT,NDSM,3,NNO),VOL(NDSM,3,NPI,LVECT),
     +   SURF(NDSM,3,NPISQ,LVECT,NBFACE),PR(NNO,NPI),DPR(3,NNO,NPI),
     +   PQS(NNOQ,*),PQS1(NPOQ,*),DPQS1(2,NPOQ,NPISQ),PR1(NPO,*),
     +   DPR1(3,NPO,NPI),DF(LVECT,3,3),DFINV(LVECT,3,3),DELTS(LVECT,*),
     +   T(50),PPS(NNOP,*),PPS1(NPOP,*),DPPS1(2,NPOP,NPISP),
     +   DELTA(LVECT,*),DPPS(1),DPQS(1)
      INTEGER IJT(*),NOREF(LVECT,*),NLOC(NNOQ,*)
      DIMENSION X(LVECT,NPO),Y(LVECT,NPO),Z(LVECT,NPO),XS(LVECT,NPOQ),
     +   YS(LVECT,NPOQ),ZS(LVECT,NPOQ),NOTEL(LVECT,*),A2(1),
     +   XINT(LVECT,NPI),YINT(LVECT,NPI),ZINT(LVECT,NPI),FF1(LVECT,10),
     +   FF2(LVECT,10),FF3(LVECT,10)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,NWW(1020)
C
      IF (INDICV.NE.1) THEN
         IF (ABS(NOTEL(1,1)).GE.20) THEN
            INDICE=3
         ELSE
            INDICE=0
         END IF
         CALL FONBAS(3,3,NNO,NPO,NPI,PR,PR1,DPR,DPR1,X,Y,Z,A2,XINT,
     +               YINT,ZINT,DELTA,DFINV,DF,INDICE,LVECT)
         INDICV = 1
      END IF
C   TERMES DE VOLUME
C   ----------------
      IF (IABS(NOTEL(1,1)).GE.20) THEN
             LVOL = 3
             CALL SPUVEL('EFOO',NDSDE,XINT(1,1),YINT(1,1),ZINT(1,1),
     +                   NDSM,LVOL,LVECT,VOL(1,1,1,1),NPI)
      END IF
C
C   TERMES DE VOLUME
C
      NM = NNO*3*LVECT
      CALL AZEROD(1,NDSM,NM,BE)
      DO 13 J = 1,NNO
      DO 13 N = 1,NDSM
      DO 13 I = 1,3
      DO 13 L = 1,NPI
      DO 13 LV = 1,LVECT
         BE(LV,N,I,J) = BE(LV,N,I,J) +PR(J,L)*POIR(L)*DELTA(LV,L)
     +                  *VOL(N,I,L,LV)
13    CONTINUE
C
C    TERMES DE BORDS
C
      DO 26 LV = 1,LVECT
      DO 26 NF = 1,NBFACE
         IF (NOREF(LV,NF).GT.0) THEN
C
            IF (NF.EQ.1. OR .NF.EQ.4) THEN
C FACE TRIANGULAIRE
               DO 116 I=1,NPOP
                  XS(LV,I)=X(LV,NLOC(I,NF))
                  YS(LV,I)=Y(LV,NLOC(I,NF))
                  ZS(LV,I)=Z(LV,NLOC(I,NF))
116            CONTINUE
               IF (ABS(NOTEL(LV,1+NF)).GE.20) THEN
                  INDICE = 3
               ELSE
                  INDICE = 0
               END IF
               CALL FONBAS(3,2,NNOP,NPOP,NPISP,PPS,PPS1,DPPS,DPPS1,XS,
     +                     YS,ZS,A2,FF1,FF2,FF3,DELTS,DFINV,DF,INDICE,
     +                     LVECT)
               IF (IABS(NOTEL(LV,1+NF)).GE.20)  THEN
                  LSURF = 3
                  DO 117 L=1,NPISP
                     CALL SPUVEL('EFOF',NOREF(LV,NF),FF1(L,LV),
     +                           FF2(L,LV),FF3(L,LV),NDSM,LSURF,1,
     +                           SURF(1,1,L,LV,NF),1)
117               CONTINUE
               END IF
C
            DO 125 J = 1,NNOP
               DO 121 L = 1,NPISP
                     T(L) = PPS(J,L) * DELTS(LV,L) * POIPS(L)
121             CONTINUE
               DO 124 N = 1,NDSM
                  DO 123 I = 1,3
                     DO 122 L = 1,NPISP
                        BE(LV,N,I,NLOC(J,NF)) = BE(LV,N,I,NLOC(J,NF)) +
     +                                          T(L)*SURF(N,I,L,LV,NF)
122                   CONTINUE
123                CONTINUE
124             CONTINUE
125          CONTINUE
           ELSE
C FACE QUADRANGULAIRE
               DO 115 I = 1,NPOQ
                  XS(LV,I) = X(LV,NLOC(I,NF))
                  YS(LV,I) = Y(LV,NLOC(I,NF))
                  ZS(LV,I) = Z(LV,NLOC(I,NF))
115            CONTINUE
               IF (ABS(NOTEL(LV,1+NF)).GE.20) THEN
                  INDICE = 3
               ELSE
                  INDICE = 0
               END IF
               CALL FONBAS(3,2,NNOQ,NPOQ,NPISQ,PQS,PQS1,DPQS,DPQS1,XS,
     +                     YS,ZS,A2,FF1,FF2,FF3,DELTS,DFINV,DF,INDICE,
     +                     LVECT)
               IF (IABS(NOTEL(LV,1+NF)).GE.20)  THEN
                  LSURF = 3
                  DO 118 L = 1,NPISQ
                     CALL SPUVEL('EFOF',NOREF(LV,NF),FF1(LV,L),
     +                           FF2(LV,L),FF3(LV,L),NDSM,LSURF,1,
     +                           SURF(1,1,L,LV,NF),1)
118               CONTINUE
               END IF
C
            DO 25 J = 1,NNOQ
               DO 21 L = 1,NPISQ
                     T(L) = PQS(J,L) * DELTS(LV,L) * POIQS(L)
21             CONTINUE
               DO 24 N = 1,NDSM
                  DO 23 I = 1,3
                     DO 22 L = 1,NPISQ
                        BE(LV,N,I,NLOC(J,NF)) = BE(LV,N,I,NLOC(J,NF)) +
     +                                          T(L)*SURF(N,I,L,LV,NF)
22                   CONTINUE
23                CONTINUE
24             CONTINUE
25          CONTINUE
         END IF
         END IF
26    CONTINUE
      END
