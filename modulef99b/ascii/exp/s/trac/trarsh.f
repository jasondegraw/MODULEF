       SUBROUTINE TRARSH(IOPT,GEO4,NBF,GEO5,NAFF,NBA,GEO6,GEO7,SHRINK,
     +                   IEN,ITY,IPEIN,OBSS,DIST,NUMFAC,REMPLI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES NBA ARETES EN MODE SHRINKEE
C  --
C  IPEIN : 0 TRACE STANDARD , 1  ALGORITHME DU PEINTRE   (CF TRARET )
C  CE S.P. NE PERMET PAS LE TRACE DES NUMEROS ( POUR LES AVOIR NE PAS
C  FAIRE DE SHRINK )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE - B. MULLER INRIA 1986
C  ...................................................................
      DIMENSION NAFF(NBA),GEO6(3,*),OBSS(3),DIST(*),NUMFAC(*),XG1(3),
     +    XFAC(20),YFAC(20),ZFAC(20)
      EXTERNAL COULRF
      INTEGER GEO5(3,NBA),GEO4(*),GEO7(*),NOPO(20),COULRF,C1,C2
      LOGICAL REMPLI
      IF ( IPEIN .EQ. 0 ) THEN
         CALL LIGH3(-1,-1,COULRF(-2))
C        ---   TRACE DES ELEMENTS DANS L'ORDRE D'APPARITION :
         IA = 1
         DO 4 J=1,NBF
C            NUMFA1 = GEO4(IA)      OPTIM
            IA = IA + 1
            NBAR = GEO4(IA)
            IA = IA + 1
            IP = 1
            IF ( NBAR .LE. 0 ) THEN
C              ---   FACE INTERNE :
               IF ( IOPT .LT. 7 ) THEN
                  IA = IA - NBAR + 1
                  GO TO 4
               ELSE
                  NBAR = - NBAR
               END IF
            END IF
            ITEST = 0
            DO 1 I=1,NBAR
               NUMARE = ABS( GEO4(IA) )
               IA = IA + 1
               IF ( NAFF(NUMARE) .EQ. 0 ) THEN
                  IF ( IOPT .LT. 7 ) GO TO 1
               END IF
               IF ( NAFF(NUMARE) .LT. 0 ) THEN
C                 ---   EPAISSIR LES ARETES SUSPECTES :
                  ITEST = 1
                  CALL THICK(1.5)
               END IF
               I1 = ABS( GEO5(1,NUMARE) )
               I2 = ABS( GEO5(2,NUMARE) )
               NOPO(IP) = I1
               IP = IP + 1
               NOPO(IP) = I2
               IP = IP + 1
    1       CONTINUE
            IA = IA + 1
            IF ( IP .LT. 6 ) GO TO 4
            XG = 0.
            YG = 0.
            ZG = 0.
            DO 2 I=1,IP/2
               XG = GEO6(1,NOPO(I)) + XG
               YG = GEO6(2,NOPO(I)) + YG
               ZG = GEO6(3,NOPO(I)) + ZG
    2       CONTINUE
            XG = XG / FLOAT(IP/2)
            YG = YG / FLOAT(IP/2)
            ZG = ZG  / FLOAT(IP/2)
            DO 3 I=1,IP/2
               I1 = NOPO(2*I-1)
               XX = XG + SHRINK * ( GEO6(1,I1) - XG )
               YY = YG + SHRINK * ( GEO6(2,I1) - YG )
               ZZ = ZG + SHRINK * ( GEO6(3,I1) - ZG )
               CALL MOV3TO(XX,YY,ZZ)
               I2 = NOPO(2*I  )
               XX = XG + SHRINK * ( GEO6(1,I2) - XG )
               YY = YG + SHRINK * ( GEO6(2,I2) - YG )
               ZZ = ZG + SHRINK * ( GEO6(3,I2) - ZG )
               CALL LIN3TO(XX,YY,ZZ)
    3       CONTINUE
            IF ( ITEST .EQ. 1 ) THEN
               CALL THICK(0.01)
            END IF
    4    CONTINUE
      ELSE
C        ---   TRACE DES ARETES EN COMMENCANT PAR L'ARRIERE :
C        ALGORITHME DU PEINTRE
         NBFF  = 0
         IPOIN = 1
         DO 20 I = 1 ,NBF
            NUMLOC = GEO4(IPOIN + 1)
           IF (NUMLOC .LE. 0) THEN
C             TRAITEMENT DES FACES FRONTIERES REMISE A JOUR DU POINTEUR
              IPOIN = IPOIN + ABS(NUMLOC) + 3
              GOTO 20
           END IF
C          CALCUL DE LA DISTANCE DU CENTRE DE GRAVITE A L'OBSERVATEUR
           NBFF  = NBFF + 1
           IARET = IPOIN + 1
C          NUMFAC PERMET DE STOCKER LES ADRESSES DE LA PREMIERE ARETES
C          DE LA IEME FACE DANS GEO5
           NUMFAC(NBFF) = IARET
           XG = 0.
           YG = 0.
           ZG = 0.
           DO 22 J =1,NUMLOC
              NARET = ABS(GEO4(IARET + J))
              I1 = ABS(GEO5(1,NARET))
              I2 = ABS(GEO5(2,NARET))
              DO 21 K = 1 , 3
   21         XG1(K) = (GEO6(K,I1) + GEO6(K,I2))/2
              XG =  XG + XG1(1)
              YG =  YG + XG1(2)
              ZG =  ZG + XG1(3)
   22      CONTINUE
           XG =  XG / NUMLOC
           YG =  YG / NUMLOC
           ZG =  ZG / NUMLOC
           DIST(NBFF) = (XG - OBSS(1)) ** 2 + (YG - OBSS(2)) ** 2 +
     +                  (ZG - OBSS(3)) ** 2
           IPOIN = IPOIN + NUMLOC + 3
   20   CONTINUE
C
C       TRI DES ARETES SUIVANT LA DISTANCE A L'OBSERVATEUR
C
        CALL TRIRE1(DIST,NUMFAC,NBFF)
C
C       DESSIN DES FACES LES PLUS ELOIGNEES OU INVERSE
C       NOMBRE DE COULEURS POSSIBLES DU DEVICE
        IF (ABS(IOPT) .EQ. 6) THEN
          IDEP  = 1
          IARIV = NBFF
          IPAS  = 1
        ELSE
          IDEP  = NBFF
          IARIV = 1
          IPAS  = -1
        ENDIF
        CALL INBCOL(NBCOL)
        DO   23 I = IDEP,IARIV,IPAS
C           DESSIN DES FACES
           IARET  = NUMFAC(I)
           NUMLOC = GEO4(IARET)
C          NUREF DE LA FACE
           NREFF = GEO4(IARET + NUMLOC + 1)
           IF (NBCOL .LE. 2) THEN
              IF ( REMPLI ) THEN
C                PAS LA COULEUR DU FOND POUR LES FACES
                 C1 = 1
C                COULEUR DU FOND POUR LES ARETES
                 C2 = 0
              ELSE
                 C1 = 0
                 C2 = 1
              ENDIF
           ELSE
              IF ( REMPLI ) THEN
C                COULEUR FACE
                 C1 = COULRF(NREFF)
C                COULEUR DE L'ARETE
                 C2 = COULRF(NREFF + 5)
              ELSE
                 C1 = 0
                 C2 = COULRF(-2)
              ENDIF
           END IF
C          CALCUL DU CENTRE DE GRAVITE DE LA FACE
           XG = 0.
           YG = 0.
           ZG = 0.
           DO 26 J =1,NUMLOC
              NARET = ABS(GEO4(IARET + J))
              I1 = ABS(GEO5(1,NARET))
              I2 = ABS(GEO5(2,NARET))
              DO 27 K = 1 , 3
   27         XG1(K) = (GEO6(K,I1) + GEO6(K,I2))/2
              XG =  XG + XG1(1)
              YG =  YG + XG1(2)
              ZG =  ZG + XG1(3)
   26      CONTINUE
           XG =  XG / NUMLOC
           YG =  YG / NUMLOC
           ZG =  ZG / NUMLOC
           DO 24 J = 1 , NUMLOC
              NARET = GEO4(IARET + J)
              IF ( NARET .GT . 0) THEN
                 I1 = ABS(GEO5(1,NARET))
              ELSE
                 I1 = ABS(GEO5(2,-NARET))
              END IF
              XFAC(J) = XG + SHRINK * ( GEO6(1,I1) - XG )
              YFAC(J) = YG + SHRINK * ( GEO6(2,I1) - YG )
              ZFAC(J) = ZG + SHRINK * ( GEO6(3,I1) - ZG )
   24      CONTINUE
C
C          TRACER DE LA FACE ET DU CONTOUR
C
           IFLAG = 2
           CALL POLY3F(XFAC,YFAC,ZFAC,NUMLOC,C1,C2,IFLAG)
C             TRACER DES ARETES SUSPECTES
           DO 29 J = 1 ,NUMLOC
              NARET = ABS(GEO4(IARET + J))
              IF ( NAFF(NARET) .LT. 0 ) THEN
C               --- EPAISSIR LES ARETES SUSPECTES :
                 CALL THICK(1.5)
                 I1 = ABS(GEO5(1,NARET))
                 I2 = ABS(GEO5(2,NARET))
C                 NREFA = GEO5(3,NARET)       OPTIM
                 XFAC(J) = XG + SHRINK * ( GEO6(1,I1) - XG )
                 YFAC(J) = YG + SHRINK * ( GEO6(2,I1) - YG )
                 ZFAC(J) = ZG + SHRINK * ( GEO6(3,I1) - ZG )
                 CALL MOV3TO(XFAC(J),YFAC(J),ZFAC(J))
                 XFAC(J) = XG + SHRINK * ( GEO6(1,I2) - XG )
                 YFAC(J) = YG + SHRINK * ( GEO6(2,I2) - YG )
                 ZFAC(J) = ZG + SHRINK * ( GEO6(3,I2) - ZG )
                 CALL LIN3TO(XFAC(J),YFAC(J),ZFAC(J))
                CALL THICK(0.01)
             END IF
   29      CONTINUE
   23   CONTINUE
      END IF
      END
