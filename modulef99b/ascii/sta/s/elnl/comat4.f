      SUBROUTINE COMAT4(NOE,NDIM,NVOI,AMAT14,AMAT15,JLOG,
     +                  POI1,POI2,LBDP,MODE)
C ...................................................................
C     BUT : CALCUL DES POINTEURS POI1,POI2 POUR LA MATRICE DE
C     ----  PRECONDITIONNEMENT (MUA OU AMAT) A PARTIR DE CEUX DE LA
C           MATRICE UTILISEE DANS LE CALCUL DU SECOND MEMBRE DE
C           RESOLU (AMAT14,5) CETTE MATRICE A UN
C           SEUL BLOC - LA MEME DANS TOUTES LES DIRECTIONS
C -------------------------------------------------------------------
C   PARAMETRES :
C  -----------
C      ENTREES : NOE    = NOMBRE DE NOEUDS DU MAILLAGE
C                NDIM   = DIMENSION
C                POI1  = TABLEAU NDLC DE CONVOI
C                         NDLC(NOE+1)
C                         NDLC(I+1) - NDLC(I) -> NOMBRE DE DL LIES A
C                         I PAR CONTACT
C                NVOIS  = CONTIENT LES NUMEROS DES DL VOISINS PAR ORDRE
C                         CROISSANT
C                AMAT14 = TABLEAUX DE LA S.D AMAT
C                AMAT15
C                JLOG   = JLOG(I) = 0 POUR UN DL LIBRE
C                                   1 POUR UN DL BLOQUE
C                MODE   = 1 STOCKAGE MUA
C                         2  - ' -   AMAT
C      SORTIES : TABLEAUX POI1,POI2 DE LA S.D.S AMAT (OU MUA)
C                LBDP   = LARGEUR DE BANDE SI MODE = 1
C -------------------------------------------------------------------
      INTEGER POI1,POI2,AMAT14,AMAT15
      DIMENSION POI1(*),AMAT14(*),POI2(*),AMAT15(*),JLOG(*),
     +          NVOI(*)
      POI1(1) = 0
      IF (MODE .EQ. 1) THEN
C        --- MATRICE STOCKEE SOUS FORME MUA
C        ----------------------------------
         NDLCI = 0
         DO 2 IDIR = 1,NDIM
         DO 2 NI   = 1,NOE
              I         = NOE*(IDIR-1)+NI
              IF (JLOG(I) .EQ. 0) THEN
                 DO 12 J = AMAT14(NI)+1,AMAT14(NI+1)
                     JMICO = AMAT15(J) + (IDIR-1)*NOE
                     IF (JLOG(JMICO) .EQ. 0) GO TO 11
   12            CONTINUE
                 JMICO     = I
   11            NCONT     = POI1(I+1)-NDLCI
                 IF (NCONT .NE. 0) THEN
                        DO 20 J = NVOI(NDLCI+1),NVOI(POI1(I+1))
                        IF (JLOG(J) .EQ. 0) THEN
                           JCONTA = J
                           GO TO 21
                        END IF
   20               CONTINUE
                    JCONTA    = I
                 ELSE
                    JCONTA    = I
                 END IF
   21            NDLCI     = POI1(I+1)
                 POI1(I+1) = I -MIN(JMICO,JCONTA)+1
              ELSE
                 NDLCI     = POI1(I+1)
                 POI1(I+1) = 1
              END IF
    2    CONTINUE
         LBDP = POI1(1)
         DO 3 I = 2,NDIM*NOE+1
              LBDP    = MAX(LBDP,POI1(I))
              POI1(I) = POI1(I)+POI1(I-1)
    3    CONTINUE
      ELSE
C        --- MATRICE STOCKEE SOUS FORME AMAT
C        -----------------------------------
         NTDLC    = 0
         NDLCI    = 0
         DO 1 IDIR = 1,NDIM
         DO 1 NI   = 1,NOE
            I      = NOE*(IDIR-1)+NI
            NCONT  = POI1(I+1) - NDLCI
            NCONEC = AMAT14(NI+1) - AMAT14(NI)
            INC    = NDLCI+1
            NDLCI  = POI1(I+1)
            IM51   = AMAT14(NI)
            IF (JLOG(I) .EQ. 1) THEN
               NTDLC       = NTDLC + 1
               POI1(I+1)   = NTDLC
               POI2(NTDLC) = I
            ELSE
   10          IF (NCONT .EQ. 0) THEN
                  DO 4 J = 1,NCONEC
                       J1          = AMAT15(IM51+J) + (IDIR-1)* NOE
                       IF (JLOG(J1) .EQ. 0) THEN
                          NTDLC       = NTDLC + 1
                          POI2(NTDLC) = J1
                       END IF
    4             CONTINUE
                  POI1(I+1) = NTDLC
                  GO TO 1
               ELSE
                  J1 = AMAT15(IM51+1) + (IDIR-1)*NOE
                  J2 = NVOI(INC+1)
                  IF (J1 .LE. J2) THEN
                     NCONEC = NCONEC - 1
                     IM51   = IM51 + 1
                     IF (J1 .EQ. J2) THEN
                        NCONT = NCONT - 1
                        INC   = INC   + 1
                     END IF
                     IF (JLOG(J1) .EQ. 0) THEN
                        NTDLC       = NTDLC + 1
                        POI2(NTDLC) = J1
                     END IF
                     GO TO 10
                  ELSE
                     NCONT  = NCONT - 1
                     INC    = INC   + 1
                     IF (JLOG(J2) .EQ. 0) THEN
                        NTDLC      = NTDLC + 1
                        POI2(NTDLC) = J2
                     END IF
                     GO TO 10
                  END IF
              END IF
            END IF
    1    CONTINUE
      END IF
      END
