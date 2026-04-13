       SUBROUTINE REFTRA(IOPT,GEO2,GEO3,GEO4,GEO5,NAFF,NAF2,GEO6
     &                   ,GEO7,IEN,ITY,IAPO,IPEIN,OBSS,DIST,NUMFAC,ALL
     +                    ,REMPLI,ISELFA,ISELSD,LSSD,INDNOE,COORNO,ROT
     +                    ,SUSGRA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DE REFEXX EQUIVALENT DE TRARET
C  --
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IOPT : OPTION DE CHOIX ( CF IOPTRA(1) )
C     GEO3 : TABLEAU DESCRIPTIF DES NBE ELEMENTS
C     GEO4 : TABLEAU DESCRIPTIF DES NBF FACES DE L'ELEMENT
C     GEO5 : TABLEAU DESCRIPTIF DES NBA ARETES DU MAILLAGE
C     GEO6 : TABLEAU DES COORDONNES DES SOMMETS
C     GEO7 : TABLEAU DES REFERENCES DES POINTS
C     IEN,ITY : OPTION POUR LE TRACE DES NUMEROS
C               PAS DE NUMEROS ELEMENT OU S-D SI IPEIN = 1
C     IAPO : POINTEUR SUR LES POINTS ( INITIALISE DANS TRGEGE )
C     IPEIN : 0 TRACE STANDARD , 1 ALGORITHME DU PEINTRE
C     OBSS : EMPLACEMENT DE L'OBSERVATEUR PAR RAPPORT A L'ORIGINE
C     NAFF : TABLEAU DES ARETES VISIBLES ET SUSPECTES
C     NAF2 : TABLEAU DES ARETES NON COPLANAIRES
C     DIST : TABLEAU DE TRAVAIL
C     NUMFAC : TABLEAU DE TRAVAIL
C     REMPLI : LOGIQUE
C              VRAI ALORS ON DESSINE DANS LE CAS DE L'AGO. DU PEINTRE
C                 LES FACES AVEC UNE COULEUR <> DE CELLE DU FOND
C              FAUX LES FACES SONT REMPLI AVEC LA COULEUR DU FOND
C    ISELFA  : ISELFA(1) NOMBRE DE REFERENCE A DESSINER SI ISELFA(1)=0
C              ON DESSINE TOUT
C              ISELFA(2:ISELFA(1)+1) NUMERO DES REFERENCES A DESSINER
C    ISELSD  : MEME CHOSE QUE ISELFA MAIS POUR LES SD
C    LSSD    : NUMEROS DE SOUS DOMAINES DES 2 COTES D'UNE FACE
C              LISTE CONSTRUIT PAR 'LARGPO' (NECESAIRE SI ISELSD(1)<>0)
C    INDNOE  : > 0 = NOMBRE DE NOEUDS
C              = 0   NOEUDS ET POINTS COINCIDENT
C    COORNO  :    COORDONNEES DES NOEUDS SI INDNOE > 0
C    ROT     : .TRUE. SI LA VUE A SUBIT UNE ROTATION / LA PRECEDANTE
C    SUSGRA  = .TRUE. SI IL FAUT EPAISSIR LES ARETES SUSPECTES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT - INRIA - 1983 B. MULLER -INRIA 1986
C                A.GOLGOLAB 1987-8
C  ...................................................................
      DIMENSION NAFF(*),GEO6(3,*),OBSS(3),DIST(*),XG(3),XG1(3),
     &          NUMFAC(*),XFAC(20),YFAC(20),ZFAC(20),NAF2(*),COORNO(*)
      DIMENSION XA1(20),YA1(20),ZA1(20),XA2(20),YA2(20),ZA2(20)
      INTEGER GEO5(3,*),GEO3(*),GEO4(*),GEO7(*),C1,C2,GEO2(*)
      INTEGER IAPO(*),NOPO(20),NREF(26),ISELFA(*),ISELSD(*),LSSD(2,*)
      LOGICAL FACFRO,FACVIS,FACSUS,ALL,REMPLI,REMPL1,ROT,SUSGRA
      EXTERNAL COULRF
      INTEGER COULRF
C
      NBE = GEO2(5)
      NBF = GEO2(4)
      NBFF = GEO2(13)
      NBA = GEO2(3)
C     ---   PAS LA COULEUR DU FOND  :
      CALL LIGH3(-1,-1,COULRF(-2))
      IENSAV = IEN
      IF (IEN .EQ. 3 .AND. INDNOE .EQ. 0) THEN
        IENSAV = 3
        IEN = 2
      ENDIF
      IF ( IPEIN .EQ. 0 ) THEN
C        ------------------------------------------------------
C        ---   TRACE DES ARETES DANS L'ORDRE D'APPARITION   ---
C        ------------------------------------------------------
         REMPL1 = .FALSE.
         DO 10 I=1,NBA
            IF ( NAFF(I) .EQ. 0 ) THEN
               IF ( ABS(IOPT) .LT. 7 .OR. ABS(IOPT) .EQ. 9  ) GOTO 10
            END IF
            IF ( NAFF(I) .LT. 0 ) THEN
C               --- EPAISSIR LES ARETES SUSPECTES :
                IF ( SUSGRA) CALL THICK(1.0)
            END IF
            I1 = ABS( GEO5(1,I) )
            I2 = ABS( GEO5(2,I) )
            X1 = GEO6(1,I1)
            Y1 = GEO6(2,I1)
            Z1 = GEO6(3,I1)
            X2 = GEO6(1,I2)
            Y2 = GEO6(2,I2)
            Z2 = GEO6(3,I2)
            CALL MOV3TO(X1,Y1,Z1)
            CALL LIN3TO(X2,Y2,Z2)
            IF ( NAFF(I) .LT. 0 ) THEN
                CALL THICK(0.01)
            END IF
C           ---   NUMEROS LIES AU ARETES :
            DX = ABS( X2 - X1 )
            DY = ABS( Y2 - Y1 )
            DZ = 0.
            IF ( IEN .EQ. 2  .OR. IEN .EQ. 5
     &      .OR. IEN .EQ. 6 .OR. IEN .EQ. 7 ) THEN
               NPO = 2
               NOPO(1) = I1
               NOPO(2) = I2
               NREF(1) = GEO7(I1)
               NREF(2) = GEO7(I2)
               CALL TRNOI3(IEN,ITY,NUMERO,XX,YY,ZZ,DX,DY,DZ,NPO,NOPO,
     &                     IAPO,NREF,GEO6,REMPL1)
            END IF
            IF ( IEN .EQ. 8 .OR. IEN .EQ. 5 ) THEN
               NUMERO = ABS( GEO5(3,I) )
               XX = ( X1 + X2 ) / 2.
               YY = ( Y1 + Y2 ) / 2.
               ZZ = ( Z1 + Z2 ) / 2.
               IF ( ITY .NE. 0 ) THEN
                  IF ( NUMERO .NE. ITY ) GO TO 10
               ENDIF
                CALL TRNON3(NUMERO,IEN,XX,YY,ZZ,DX,DY,DZ,REMPL1)
            END IF
   10    CONTINUE
C        ---   NUMEROS LIES AUX FACES :
         IF ( IEN .EQ. 9 .OR. IEN .EQ. 5 ) THEN
            IPOIN = 1
            DO 14 I=1,NBF
               NUMLOC = GEO4(IPOIN + 1 )
               IF ( NUMLOC .LE. 0 ) THEN
                  IPOIN = IPOIN - NUMLOC + 3
                  GO TO 14
               END IF
               NREF(1) = GEO4(IPOIN + NUMLOC + 2 )
               IARET = IPOIN + 1
               IPOIN = IPOIN + NUMLOC + 3
               IF ( NREF(1) .EQ. 0 ) GO TO 14
               IF ( ITY .NE. 0 ) THEN
                  IF ( NREF(1) .NE. ITY ) GO TO 14
               END IF
               XG(1) = 0.
               XG(2) = 0.
               XG(3) = 0.
               DISTX = 0.
               DISTY = 0.
               DO 12 J=1,NUMLOC
                  NARET = ABS( GEO4(IARET + J ) )
                  I1 = ABS( GEO5(1,NARET) )
                  I2 = ABS( GEO5(2,NARET) )
                  DISTX = MAX( ABS( GEO6(1,I1) - GEO6(1,I2) ) , DISTX )
                  DISTY = MAX( ABS( GEO6(2,I1) - GEO6(2,I2) ) , DISTY )
                  DO 11 K=1,3
                     XG(K) = XG(K) + ( GEO6(K,I1) + GEO6(K,I2) ) / 2.
   11             CONTINUE
   12          CONTINUE
               DO 13 K=1,3
                  XG(K) = XG(K) / FLOAT( NUMLOC )
   13          CONTINUE
               DX = DISTX
               DY = DISTY
               DZ = 0.
               CALL TRNON3(NREF(1),IEN,XG(1),XG(2),XG(3),DX,DY,DZ,
     +                     REMPL1)
   14       CONTINUE
         END IF
C        ---   NUMEROS LIES AUX ELEMENTS :
         IF ( IEN .EQ. 1  .OR. IEN .EQ. 4 ) THEN
            IPOIN = 1
            DO 19 I=1,NBE
               ICODE  = 0
               NBPOI  = 0
               XG(1) = 0.
               XG(2) = 0.
               XG(3) = 0.
               DISTX = 0.
               DISTY = 0.
               NBFE   = GEO3( IPOIN ) - 1000 * (GEO3( IPOIN)/1000)
               NBFE   = NBFE - 10 * (NBFE / 10)
               NUMERO = GEO3( IPOIN + NBFE + 1 )
               DO 17 J=1,NBFE
                  IPF = ABS( GEO3( IPOIN + J ) )
                  NUMLOC = GEO4( IPF + 1 )
                  IF ( NUMLOC .LE. 0 ) NUMLOC = - NUMLOC
                  DO 16 K=1,NUMLOC
                     NARET = ABS( GEO4( IPF + 1 + K ) )
                     I1 = ABS( GEO5(1,NARET) )
                     I2 = ABS( GEO5(2,NARET) )
                     DISTX = MAX( ABS( GEO6(1,I1) - GEO6(1,I2) ),DISTX )
                     DISTY = MAX( ABS( GEO6(2,I1) - GEO6(2,I2) ),DISTY )
                     ICODE = ICODE + NAFF(NARET)
                     NBPOI = NBPOI + 2
                     DO 15 L=1,3
                        XG(L) = XG(L) + GEO6(L,I1) + GEO6(L,I2)
   15                CONTINUE
   16             CONTINUE
   17          CONTINUE
               IPOIN = IPOIN + NBFE + 2
               IF ( ICODE .EQ. 0 ) THEN
                  IF ( ABS(IOPT) .LT. 7 .OR. ABS(IOPT) .EQ. 9 ) GOTO 19
               END IF
               DO 18 L=1,3
                  XG(L) = XG(L) / FLOAT( NBPOI )
   18          CONTINUE
               IF ( IEN .EQ. 1 ) NUMERO = I
               DX = DISTX
               DY = DISTY
               DZ = 0.
               CALL TRNOI3(IEN,ITY,NUMERO,XG(1),XG(2),XG(3),DX,DY,DZ,
     &                     NPO,NOPO,IAPO,NREF,GEO6,REMPL1)
   19       CONTINUE
         END IF
         IF ( ABS(IOPT) .EQ. 9 ) THEN
            NBS = GEO2(2)
            DO 200 I = 1 , NBS
               CALL TXT3D('.',1,GEO6(1,I),GEO6(2,I),GEO6(3,I))
  200       CONTINUE
         ENDIF
C
C
      ELSE
C        ---------------------------------------------------------------
C        ---   TRACE DES ARETES EN UTILISANT L'ALGORITHME DU PEINTRE  --
C        ---------------------------------------------------------------
         CALL CALDIS(GEO4,GEO5,GEO6,NBF,DIST,NUMFAC,OBSS,ROT)
C        --------------------------------------------------------------
C        DESSIN EN PREMIER DES FACES LES PLUS ELOIGNEES ( IOPT =/ 3  )
C                          DES FACES LES PLUS PROCHES   ( IOPT =  3  )
C        --------------------------------------------------------------
         CALL INBCOL(NBCOL)
         IF ( ABS(IOPT) .EQ. 3 ) THEN
            IDEP  = 1
            IARIV = NBFF
            IPAS  = 1
         ELSE
            IDEP  = NBFF
            IARIV = 1
            IPAS  = -1
         ENDIF
         IOPT1 = ABS(IOPT)
         DO 38 I = IDEP , IARIV , IPAS
            NARAT = 0
C           ---   DESSIN DES FACES   ---
            IARET  = NUMFAC(I)
            IPF = IARET -1
            IF ( IOPT1.EQ.2 .OR. IOPT1.EQ.3 ) THEN
              CALL TSTFFV(IPF,GEO4,NAFF,FACFRO,FACVIS,FACSUS)
              IF ( FACFRO .AND. ALL ) GOTO 39
              IF ( IOPT1.EQ.2 ) THEN
                 IF ( .NOT. FACVIS ) GOTO 38
              ELSE
                 IF ( FACVIS .AND. .NOT.FACSUS ) GOTO 38
              ENDIF
            ENDIF
39          CONTINUE
            CALL SELFAC(ISELFA,GEO4,IARET,*38)
            CALL SELSD(ISELSD,LSSD,GEO4(IARET-1),*38)
            NUMLOC = GEO4(IARET)
C           NUREF DE LA FACE
            NREFF = GEO4(IARET+NUMLOC+1)
            IF (NBCOL.LE.8) THEN
C             CHOIX DU REMPLISSAGE DES FACES REMPLI = .TRUE. ON REMPLI
C               LES FACES AVEC UNE COULEUR AUTRE QUE CELLE DU FOND
C               IF REMPLI = .FALSE. ON UTILISE LA COULEUR DU FOND
C             DANS CE CAS ON AURA  LES ARETES COPLANAIRES
C              PAS LA COULEUR DU FOND POUR LES FACES
               IF ( IOPT .LT. 0 ) THEN
C                COULEUR DU FOND POUR LES ARETES
                 IF ( REMPLI ) THEN
                    C1 = 1
                    C2 = 0
                  ELSE
                    C1 = 0
                    C2 = 1
                  ENDIF
               ELSE
                 IF ( REMPLI ) THEN
                    C1 = 1
                    C2 = 1
                 ELSE
                    C1 = 0
                    C2 = 0
                 ENDIF
               ENDIF
            ELSE
               IF ( IOPT .LT. 0 ) THEN
                 IF ( REMPLI ) THEN
                    C1 = COULRF(NREFF)
                    C2 = 0
                 ELSE
                    C1 = 0
                    C2 = COULRF(-2)
                  ENDIF
               ELSE
                  IF ( REMPLI ) THEN
                    C1 = COULRF(NREFF)
                    C2 = C1
                  ELSE
                    C1 = 0
                    C2 = C1
                  ENDIF
               ENDIF
            END IF
            DO 30 J = 1 , NUMLOC
               NARET  =  GEO4(IARET+J)
               IF (NARET.GT.0) THEN
                  I1    =  ABS(GEO5(1, NARET))
                  I2    =  ABS(GEO5(2, NARET))
               ELSE
                  I1    =  ABS(GEO5(2,ABS(NARET)))
                  I2    =  ABS(GEO5(1,ABS(NARET)))
               END IF
               XFAC(J) = GEO6(1,I1)
               YFAC(J) = GEO6(2,I1)
               ZFAC(J) = GEO6(3,I1)
               IVIS = NAF2(ABS(NARET))
               IF ( IVIS .NE. 0 ) THEN
                  NARAT = NARAT+1
                  XA1(NARAT) = XFAC(J)
                  YA1(NARAT) = YFAC(J)
                  ZA1(NARAT) = ZFAC(J)
                  XA2(NARAT) = GEO6(1,I2)
                  YA2(NARAT) = GEO6(2,I2)
                  ZA2(NARAT) = GEO6(3,I2)
               ENDIF
   30       CONTINUE
           IFLAG = 2
            CALL POLY3F(XFAC,YFAC,ZFAC,NUMLOC,C1,C2,IFLAG)
            DO 40 J= 1 , NARAT
               IF ( REMPLI ) THEN
                   CALL LIGH3( -1,-1,0 )
               ELSE
                   CALL LIGH3( -1,-1,COULRF(-2) )
               ENDIF
               CALL MOV3TO(XA1(J),YA1(J),ZA1(J))
               CALL LIN3TO(XA2(J),YA2(J),ZA2(J))
40          CONTINUE
            IF ( IEN .EQ. 5  .OR. IEN .EQ. 9 ) THEN
C              ---   NUMEROS LIES AUX FACES  :
               XG(1) = 0.
               XG(2) = 0.
               XG(3) = 0.
               DISTX = 0.
               DISTY = 0.
               DO 31 J=1,NUMLOC
                  NARET = ABS( GEO4( IARET + J ) )
                  I1 =  ABS( GEO5(1,NARET) )
                  I2 =  ABS( GEO5(2,NARET) )
                  XG(1) = XG(1) + XFAC(J) / NUMLOC
                  XG(2) = XG(2) + YFAC(J) / NUMLOC
                  XG(3) = XG(3) + ZFAC(J) / NUMLOC
                  DISTX = MAX( ABS( GEO6(1,I1) - GEO6(1,I2) ) , DISTX )
                  DISTY = MAX( ABS( GEO6(2,I1) - GEO6(2,I2) ) , DISTY )
   31          CONTINUE
               DX = DISTX
               DY = DISTY
               DZ = 0.
               CALL TRNON3(NREFF,IEN,XG(1),XG(2),XG(3),DX,DY,DZ,REMPLI)
            END IF
C           ---   TRACE DES ARETES SUSPECTES   ---
C           ---   TRACE DES NUMEROS LIES AUX ARETES :
            DO 35 J = 1 , NUMLOC
               NARET =  ABS(GEO4(IARET+J))
               IF ( NAFF(NARET) .LT. 0 ) THEN
C                  --- EPAISSIR LES ARETES SUSPECTES :
                  IF ( SUSGRA ) CALL THICK(1.0)
                  I1 =  ABS(GEO5(1,NARET))
                  I2 =  ABS(GEO5(2,NARET))
                  CALL LIGH3(-1,-1,C2)
                  CALL MOV3TO(GEO6(1,I1),GEO6(2,I1),GEO6(3,I1))
                  CALL LIN3TO(GEO6(1,I2),GEO6(2,I2),GEO6(3,I2))
                  CALL THICK(0.01)
               END IF
               IF ( IEN .EQ. 2  .OR. IEN .EQ. 5
     &         .OR. IEN .EQ. 6 .OR. IEN .EQ. 7 ) THEN
                  I1 =  ABS(GEO5(1,NARET))
                  I2 =  ABS(GEO5(2,NARET))
                  X1 = GEO6(1,I1)
                  Y1 = GEO6(2,I1)
                  X2 = GEO6(1,I2)
                  Y2 = GEO6(2,I2)
                  NPO = 2
                  NOPO(1) = I1
                  NOPO(2) = I2
                  NREF(1) = GEO7(I1)
                  NREF(2) = GEO7(I2)
                  DX = ABS( X2 - X1 )
                  DY = ABS( Y2 - Y1 )
                  DZ = 0.
                  CALL TRNOI3(IEN,ITY,NUMERO,XX,YY,ZZ,DX,DY,DZ,NPO,NOPO,
     &                        IAPO,NREF,GEO6,REMPLI)
C
C                 DANS LE CAS DU PEINTRE ON NE PEUT PAS FLAGER LES NUMER
C                 SINON EFFACEMENT DE CECI
                  IAPO(I1) = 1000000
                  IAPO(I2) = 1000000
               END IF
               IF ( IEN .EQ. 5 .OR. IEN .EQ. 8 ) THEN
                  I1 =  ABS(GEO5(1,NARET))
                  I2 =  ABS(GEO5(2,NARET))
                  X1 = GEO6(1,I1)
                  Y1 = GEO6(2,I1)
                  X2 = GEO6(1,I2)
                  Y2 = GEO6(2,I2)
                  Z1 = GEO6(3,I1)
                  Z2 = GEO6(3,I2)
                  XX = ( X1 + X2 ) / 2.
                  YY = ( Y1 + Y2 ) / 2.
                  ZZ = ( Z1 + Z2 ) / 2.
                  DX = ABS( X2 - X1 )
                  DY = ABS( Y2 - Y1 )
                  DZ = 0.
                  NREFA = GEO5(3,NARET)
                  CALL TRNON3(NREFA,IEN,XX,YY,ZZ,DX,DY,DZ,REMPLI)
               END IF
   35       CONTINUE
   38    CONTINUE
        IF ( IEN .EQ. 2  .OR. IEN .EQ. 5
     +         .OR. IEN .EQ. 6 .OR. IEN .EQ. 7 ) THEN
            DO 41 J = 1 , NUMLOC
               NARET =  ABS(GEO4(IARET+J))
                  I1 =  ABS(GEO5(1,NARET))
                  I2 =  ABS(GEO5(2,NARET))
C                 DANS LE CAS DU PEINTRE ON NE PEUT PAS FLAGER LES NUMER
C                 SINON EFFACEMENT DE CECI
                  IAPO(I1) = 1000000
                  IAPO(I2) = 1000000
   41       CONTINUE
         END IF
      END IF
      IF (IEN .EQ. 3) THEN
C        ---- NUMERO DES NOEUDS ----  
        DO 100 KK = 1 , INDNOE
          IPOS = 3 *(KK -1)  
          CALL TRNON3(KK,3,COORNO(IPOS+1),COORNO(IPOS+2),COORNO(IPOS+3),
     +                DX,DY,DZ,REMPL1)
  100   CONTINUE
      ENDIF
      IEN = IENSAV
      END
