      SUBROUTINE COMAT6(NE,NOE,NDIM,NCLRL,IEAXI,JLOG,AMAT14,AMAT15,POI1,
     +                  POI2,NFTAE,NONEU,NTACE,NOT,LTAB,TAE6,NTAE6,
     +                  IBDC5,DBDC6,PENAL,VTG,AMAT16,MATR,MODE)
C ...................................................................
C     BUT : ASSEMBLAGE DE LA MATRICE DE PRECONDITIONNEMENT (AMAT) ET
C     ----  DE LA MATRICE UTILISEE DANS LE CALCUL DU SECOND MEMBRE DE
C           RESOLU (AMAT1)
C -------------------------------------------------------------------
C   PARAMETRES :
C  -----------
C      ENTREES : NE     = NOMBRE D'ELEMENTS
C                NOE    = NOMBRE DE NOEUDS DU MAILLAGE
C                NDIM   = DIMENSION
C                AMAT.. = TABLEAUX DE LA S.D AMAT
C                JLOG   = JLOG(I) = 0 POUR UN DL LIBRE
C                                   1 POUR UN DL BLOQUE
C                NFTAE  = SUPPORT DE LA S.D TAE
C                .BDC.  = TABLEAUX DE LA S.D BDCL
C                PENAL  = COEFFICIENT DE PENALISATION DU CONTACT
C                VTG    = COEFFICIENT DE PENALISATION DES D.D BLOQUES
C      SORTIES : LES S.D.S AMAT
C -------------------------------------------------------------------
      DOUBLE PRECISION PENAL
      INTEGER POI1,POI2,AMAT14,AMAT15
      DIMENSION POI1(*),AMAT14(*),POI2(*),AMAT15(*),JLOG(*),
     +          MATR(*),AMAT16(*),IBDC5(*),DBDC6(*),NONEU(*),
     +          NTAE6(*),TAE6(*),NDT(3)
      DOUBLE PRECISION MATR,AMAT16,DBDC6,TAE6
      N1 = POI1(NOE*NDIM+1)
      DO 32 I=1,N1
         MATR(I)=0.
   32 CONTINUE
      N2 = AMAT14(NOE+1)
      N  = N2
      IF(IEAXI .NE. 0) N = 2*N
      DO 33 I = 1,N
          AMAT16(I) = 0.
   33 CONTINUE
C
      NOT1=NOT-1
      NOT2=NTACE-(NOT1+1)
      IF (IEAXI .NE. 0) NOT2 = NOT2 - 1
      NDT(1) = 0
      NDT(2) = 0
      NDT(3) = 0
C
C     NTYPE : NO CODE DE L'ELEMENT ACTUEL
C     NOEUD : NOMBRE DE SES NOEUDS
C     NONEU : NO DES NOEUDS DE L'ELEMENT
C
C  ------------------------------
C  -- BOUCLE SUR LES ELEMENTS ---
C  ------------------------------
      DO 4 II=1,NE
         READ(NFTAE) LE,NTYPE,NOEUD,(NONEU(I),I=1,NOEUD)
         IF (NOT1 .GT. 0) THEN
C           SAUT DES TABLEAUX INUTILES
            DO 42 J=1,NOT1
               READ(NFTAE)
   42       CONTINUE
         END IF
         JNUM=1
C
C        LECTURE SUR LE FICHIER NFTAE DES MATRICES ELEMENTAIRES
C
         READ(NFTAE) LE,(NTAE6(I),I=1,LE)
         IF (LE .EQ. 3 .AND. TAE6(1) .EQ. 0.) JNUM=0
         IF (IEAXI .NE. 0) THEN
            NDT(2) = LTAB + 1
            READ(NFTAE) LA,(NTAE6(LE+1+I),I = 1,LA)
         END IF
         IF (NOT2 .GT. 0) THEN
            DO 52 J=1,NOT2
               READ(NFTAE)
   52       CONTINUE
         END IF
         IF (JNUM.NE.0) THEN
            KTAE = 0
            DO 10 I = 1,NOEUD
               DO 11 J = 1,I-1
                  NI   = NONEU(I)
                  NJ   = NONEU(J)
                  KTAE = KTAE + 1
                  IF (NJ .GT. NI) THEN
                     IP = NJ
                     NJ = NI
                     NI = IP
                  END IF
                  DO 110 KK = AMAT14(NI)+1,AMAT14(NI+1)
                     IF (AMAT15(KK) .EQ. NJ) THEN
                        AMAT16(KK) = AMAT16(KK) + TAE6(KTAE)
                        IF (IEAXI.NE. 0) AMAT16(KK+N2) = AMAT16(KK+N2)
     +                                          + TAE6(NDT(2)+KTAE)
                        GO TO 1101
                     END IF
  110             CONTINUE
 1101             DO 111 IDIR = 1,NDIM
                     INJ = NJ + (IDIR -1)*NOE
                     INI = NI + (IDIR -1)*NOE
                     IF (MODE .EQ. 1) THEN
                        IF (JLOG(INJ) .EQ. 0 .AND. JLOG(INI) .EQ. 0)
     +                  THEN
                           KK = POI1(INI+1)+INJ-INI
                           MATR(KK) = MATR(KK) + TAE6(KTAE+NDT(IDIR))
                        END IF
                     ELSE
                        DO 1110 KK = POI1(INI)+1,POI1(INI+1)
                           IF (POI2(KK) .EQ. INJ) THEN
                              MATR(KK) = MATR(KK) +TAE6(KTAE+NDT(IDIR))
                              GO TO 111
                           END IF
 1110                   CONTINUE
                     END IF
  111             CONTINUE
   11          CONTINUE
C
C              --- LE COEFFICIENT DIAGONAL
               NI   = NONEU(I)
               KTAE = KTAE+1
               AMAT16(AMAT14(NI+1)) = AMAT16(AMAT14(NI+1))+TAE6(KTAE)
               IF (IEAXI .NE. 0)
     +          AMAT16(N2+AMAT14(NI+1)) = AMAT16(N2+AMAT14(NI+1))+
     +                                    TAE6(KTAE+NDT(2))
               DO 12 IDIR = 1,NDIM
                  INI = NI + (IDIR-1)*NOE
                  IF (JLOG(INI) .NE. 1) THEN
                     MATR(POI1(INI+1)) = MATR(POI1(INI+1))
     +                                   + TAE6(KTAE+NDT(IDIR))
                  ELSE
                     MATR(POI1(INI+1)) = VTG
                  END IF
   12          CONTINUE
   10    CONTINUE
         END IF
    4    CONTINUE
         IA5 = 0
         IA6 = 0
         DO 5 L = 1,NCLRL
            NL = IBDC5(IA5+1)
            DO 6 I= 1,NL
               INI = IBDC5(IA5+2*I)+NOE*(IBDC5(IA5+2*I+1)-1)
               IF (JLOG(INI) .NE. 1) THEN
                  DO 7 J = 1,NL
                     INJ = IBDC5(IA5+2*J)+NOE*(IBDC5(IA5+2*J+1)-1)
                     IF (INJ .LE. INI .AND. JLOG(INJ) .NE. 1) THEN
                        IF (MODE .EQ. 1) THEN
                           KK = POI1(INI+1)+INJ-INI
                           MATR(KK) = MATR(KK) + PENAL*
     +                                DBDC6(IA6+I+1)*DBDC6(IA6+J+1)
                        ELSE
                           DO 100 KK = POI1(INI)+1,POI1(INI+1)
                              IF (POI2(KK) .EQ. INJ) THEN
                                 MATR(KK) = MATR(KK) +PENAL*
     +                                    DBDC6(IA6+I+1)*DBDC6(IA6+J+1)
                                 GO TO 7
                              END IF
  100                      CONTINUE
                       END IF
                     END IF
    7            CONTINUE
              END IF
    6      CONTINUE
           IA5 = IA5 +2*NL+1
           IA6 = IA6 +NL+1
    5    CONTINUE
      END
