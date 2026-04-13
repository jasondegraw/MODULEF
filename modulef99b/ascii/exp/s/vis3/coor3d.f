      SUBROUTINE COOR3D(X,Y,Z,GEO2,GEO3,GEO4,GEO5,GEO6,GEO7,NAFF,LISTPO,
     +                  NUFAC,IREFAC,NUPNT,IREFPN,M)
C ======================================================================
C BUT : CALCULER LES COORDONNES 3D D'UN POINTAGE GRAPHIQUE
C ======================================================================
C ENTREE : X, Y COORDONNEES DANS LE MASQUE 2D DEDUIT PAR PRSPCT
C          LES TABLEAUX DE LA SD GEOM
C          NAFF = TABLEAU DES ARETES VISIBLES
C          LISTPO = LISTE DE POINTEURS DANS GEO4 4 ( TABLEAU DES FACES )
C                   SUR DES FACETTES VISIBLES ORDONNEES
C                   VOIRE COCARF TRIDIS  & EXEMPLE DANS REFEXX
C          NUPNT = 0 COORDONNEES DU POINT LE PLUS PROCHE
C                 SINON COORDONNEES DU POINTAGE
C SORTIE :
C      X Y Z : COORDONNEES TRIDIMENSIONNELLES
C      NUFAC : NUMERO DE LA FACETTE A LAQUELLE APPARTIENT LE POINT
C      IREFAC: REFERENCE DE CETTE FACE
C              DE L'ELEMENT SI POINT DE COUPE
C ET LE CAS ECHEANT
C      NUPNT : NUMERO DU POINT
C      IREFPN: REFERENCE DU POINT
C
C       NUFAC = - 1 SI POINT EXTERIEUR
C             = - 2 SI PAS DE NOEUD A PROXIMITE
C             = - 3 SI POINT APPARTENANT AU PLAN DE COUPE
C
C REMARQUE 1 :
C     EQCUT(0) DONNE LA NATURE DU DESSIN AFFICHE ( EN ENTREE )
C              = 0 --> PAS DE COUPE
C              = 1 --> COUPE OPAQUE
C              = 2 --> COUPE TRANSPARENTE
C              = 3 --> SECTION
C
C REMARQUE 2 :
C     CAS PARTICULIER NUFAC = - 3 A LA SORTIE ( POINTAGE SUR LE PLAN DE
C                                               COUPE )
C        IREFAC = NUMERO DU SOUS DOMAINE DE L'ELEMENT
C        NUPNT  = POINTEUR DE L'ELEMENT DANS GEO3
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AVRIL 1988
C ======================================================================
C
      INTEGER M(*)
      DIMENSION GEO6(*),COORP(3,20),NONO(20),NPOI(20)
     +         ,LISTPO(*),COOR3X(4),BIDON(2)
      INTEGER GEO2(*),GEO3(*),GEO4(*),GEO5(*),GEO7(*),NAFF(*),NUAR(20)
      REAL MAT(4,4),P(4),MAT1(4,4),NSUP,XA1(2),YA1(2),ZA1(2),XA2(2),
     +     YA2(2),ZA2(2),XFAC(20),YFAC(20),ZFAC(20)
      CHARACTER TEXTE*40
      LOGICAL FACFRO,FACVIS,FACSUS,OK,LSHRNK,VUE,ALL
C * IOPTRA(1:6) OPTIONS DE TRACE ( VOIR PLUS BAS )
C * IALSPO : ADRESSE DU TABLEAU LISTPO DE POINTEURS DES FACES FRONTIERES
C * IADRES : ADRESS DE NUMFAC ( DISTANCE A L'OBSERVATEUR )
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
C
200   FORMAT(' ** WARNING TRC3VA : CAS BIZZARD ! ')
300   FORMAT(' %% WARNING TRC3VA : POINT EXTERIEUR ')
C
C     INITIALISATION
      NUFAC = 0
      NSUP = FLOAT(IINFO('GRAND'))
      P(4) = 1.
      Z = -NSUP
C      NSUP = NSUP * .1   OPTIM
      VUE = .TRUE.
      ALL = MIXT
      IOPT1 = ABS(IOPTRA(1))
      IF ( IOPT1 .EQ. 8 ) ALL = .TRUE.
      IF ( ISELFA(1) .NE. 0 ) ALL = .TRUE.
      IF ( ISELSD(1) .NE. 0 ) ALL = .TRUE.
      IF ( EQCUT(0) .EQ. 2 ) ALL = .TRUE.
      LSHRNK = .FALSE.
      IF ( (IOPT1.GE.4 .AND. IOPT1.LE.6) .OR. IOPT1.EQ.8 ) LSHRNK=.TRUE.
      IF ( LSHRNK )  ALL = .TRUE.
      IF ( IOPT1.EQ.3 .OR. IOPT1.EQ.6 ) THEN
         Z = 0.
         VUE = .FALSE.
      ENDIF
C     ---  CALCUL DE LA MATRICE DE CHANGEMENT DE REPERE :
      CALL MATUNI(MAT)
      CALL REPERR(OBSS(1),OBSS(2),OBSS(3),
     +            PVUU(1),PVUU(2),PVUU(3),IVERTC,MAT)
      CALL INVMAT(MAT,MAT1)
C     ---  METHODE :
C          1 - TEST DE TOUTES LES FACES FRONTIERES
C          2 - A CHAQUE FOIS QU'UNE FACE EST VISIBLE EXTRAIRE COORD.
C          3 - CHANGEMENT DE REPERE OBJET --> OBSERVATEUR
C          4 - PROJECTION DE LA FACETTE DANS LE PLAN Z=-1 (OBSERVATEUR)
C          5 - VERIFIER SI LE POINT VISE SE TROUVE A L'INTERIEUR
C          6 - SI 'NON' PASSER A LA FACETTE SUIVANTE
C          7 - SI 'OUI' COMPARER SA DISTANCE A L'OBS. A CELLE TROUVEE
C              POUR UN CALCUL ANTERIEUR : CONSEVER LA PLUS PROCHE
C              ( VALABLE SI IL EXISTE DES PARTIES CACHEES )
C
C     ==================================================================
C     === SI IL Y UNE COUPE OPAQUE OU UNE SECTION ON VERIFIE LA COUPE ==
C     ==================================================================
      NUVOL = 0
      NBFES = 0
      IPES = -1
      NBVOL = GEO2(5)
      NBSDTR = ISELSD(1)
      IF ( EQCUT(0).EQ.1 .OR. EQCUT(0).EQ.3 .AND. NBVOL.NE.0 ) THEN
         IPE = 1
   47    CONTINUE
C        ==== SELECTION DE SD
         NUVOL = NUVOL + 1
         IPES = IPES + NBFES + 2
         NBFES = GEO3(IPES)
C
         NREFE = GEO3(IPE+NBFES+1)
C        === SD SELECTIONNE OU PAS ===
         IF ( NBSDTR .NE. 0 ) THEN
            DO 100 K = 1 , NBSDTR
               IF ( ISELSD(K+1) .EQ. NREFE ) GOTO 101
  100       CONTINUE
C           === NE PAS DESSINER ===
            GOTO 46
         ENDIF
C
  101    CONTINUE
C
         CALL ELECUT(IPE,GEO3,GEO4,M(IALACU),M(IACUTA),3,COORP,NNO,
     +               BIDON)
         IF ( NNO .EQ. 0 ) GOTO 46
         IF ( LSHRNK ) CALL  COPOSH (NNO,COORP,3,SHRINK)
C        === CHANGEMENT DE REPERE
         DO 44  K = 1 , NNO
            DO 42  J = 1 , 3
               P(J) = COORP(J,K)
 42         CONTINUE
            CALL TRSFO1(P,MAT)
C           === REJET SI AU MOINS UN DES PTS SE TROUVE DERRIERE L'OBS
            IF ( P(3) .GE. 0 ) GOTO 46
C           === PROJECTION DANS LE PLAN ( X ET Y SEULEMENT )
            DO 43  J = 1 , 2
               COORP(J,K) = P(J)/ABS(P(3))
 43         CONTINUE
C           === ON CONSERVE LA DISTANCE
            COORP(3,K) = P(3)
 44      CONTINUE
C        === (X,Y) SE TROUVE T-IL  A L'INTERIEUR DE L'ESPACE PROJETE
         IF ( NNO.EQ.3 .OR. NNO.EQ. 6 ) THEN
            NCGF = 3
         ELSE
            NCGF = 4
         ENDIF
         CALL COORSP(COORP,NNO,X,Y,NCGF,COOR3X,MAT1,ITEST)
         IF ( ITEST .NE. 0 ) THEN
            NUFAC = -3
            NUPNT = IPE
C            NBFE = GEO3(IPE)   OPTIM
            IREFAC = NREFE
            GOTO 50
         ENDIF
C
   46    CONTINUE
         IF ( NUVOL .EQ. NBVOL ) GOTO 45
         NBFE = GEO3(IPE)
         IPE = IPE + NBFE + 2
         GOTO 47
      ENDIF
C
C     ==================================================================
   45 CONTINUE
      IF ( EQCUT(0) .EQ. 3 ) THEN
         NUFAC = -1
         RETURN
      ENDIF
C
      NBFF = GEO2(13)
C     === DETERMINER LE SENS DE PARCOURS DE LISTPO
      IF ( .NOT. VUE ) THEN
         IDEP = NBFF
         IARIV = 1
         IPAS = -1
      ELSE
         IDEP = 1
         IARIV = NBFF
         IPAS = 1
      ENDIF
      DO 1 I=IDEP,IARIV,IPAS
         IPE = LISTPO(I) - 1
         IF ( ALL ) GOTO 20
         CALL TSTFFV(IPE,GEO4,NAFF,FACFRO,FACVIS,FACSUS)
         IF (  FACVIS .EQV. VUE ) THEN
            CONTINUE
         ELSE
            GOTO 1
         ENDIF
20       CONTINUE
C        === FACETTE VISIBLE
         CALL SELFAC(ISELFA,GEO4,IPE+1,*1)
         CALL SELSD(ISELSD,M(IALSSD),GEO4(IPE),*1)
C        === COORDONNEES ESPACE OBJET
         IF ( EQCUT(0) .EQ. 0 ) THEN
            CALL COORPF(IPE,GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
C
            CALL COORPO (NNO,NONO,GEO6,COORP)
C
            IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C           === CHANGEMENT DE REPERE
            DO 3  K = 1 , NNO
               DO 2  J = 1 , 3
                  P(J) = COORP(J,K)
 2             CONTINUE
               CALL TRSFO1(P,MAT)
C              === REJET SI AU MOINS UN DES PTS SE TROUVE DERRIERE L'OBS
               IF ( P(3) .GE. 0 ) GOTO 1
C              === PROJECTION DANS LE PLAN ( X ET Y SEULEMENT )
               DO 4  J = 1 , 2
                  COORP(J,K) = P(J)/ABS(P(3))
 4             CONTINUE
C              === ON CONSERVE LA DISTANCE
               COORP(3,K) = P(3)
3           CONTINUE
C           === (X,Y) SE TROUVE T-IL  A L'INTERIEUR DE L'ESPACE PROJETE
            CALL POSINT(X,Y,3,NCGF,COORP,ITEST)
            IF ( ITEST .EQ. 0 ) GOTO 1
C           === (X,Y) EST INTERIEUR A LA SURFACE
            CALL COORSP(COORP,NNO,X,Y,NCGF,COOR3X,MAT1,ITEST)
C
            IF ( ITEST .EQ. 0 ) GOTO 1
            NUFAC = GEO4(IPE)
            IREFAC = GEO4(IPE+NNO+2)
            GOTO 50
C
         ELSE
C           ============== COUPE ======================================
            CALL FACCUT(IPE,GEO4,GEO5,GEO6,M(IALACU),M(IACUTA),M(INAF1),
     +                  NNO,NONO,XFAC,YFAC,ZFAC,XA1,YA1,ZA1,
     +                  XA2,YA2,ZA2,-1,LSHRNK,*1)
            DO 30 IC = 1 , NNO
               COORP(1,IC) = XFAC(IC)
               COORP(2,IC) = YFAC(IC)
               COORP(3,IC) = ZFAC(IC)
 30         CONTINUE
C
            IF ( NNO.EQ.3 ) THEN
               NCGF = 3
            ELSE IF (  NNO.EQ.6 ) THEN
               NCGF = 3
               DO 31 IC = 1 , 3
                  CALL SWAPR ( COORP(IC,2),COORP(IC,5) )
                  CALL SWAPR ( COORP(IC,2),COORP(IC,2) )
                  CALL SWAPR ( COORP(IC,4),COORP(IC,5) )
   31          CONTINUE
            ELSE IF ( NNO.EQ.4 ) THEN
               NCGF = 4
            ELSE IF ( NNO.EQ.8 ) THEN
               NCGF = 4
               DO 32 IC = 1 , 3
                  CALL SWAPR ( COORP(IC,7),COORP(IC,4) )
                  CALL SWAPR ( COORP(IC,2),COORP(IC,5) )
                  CALL SWAPR ( COORP(IC,7),COORP(IC,6) )
                  CALL SWAPR ( COORP(IC,2),COORP(IC,3) )
   32          CONTINUE
            ELSE
               GOTO 1
            ENDIF
C
C           === CHANGEMENT DE REPERE
            DO 36  K = 1 , NNO
               DO 37  J = 1 , 3
                  P(J) = COORP(J,K)
 37             CONTINUE
               CALL TRSFO1(P,MAT)
C              === REJET SI AU MOINS UN DES PTS SE TROUVE DERRIERE L'OBS
               IF ( P(3) .GE. 0 ) GOTO 1
C              === PROJECTION DANS LE PLAN ( X ET Y SEULEMENT )
               DO 38  J = 1 , 2
                  COORP(J,K) = P(J)/ABS(P(3))
 38             CONTINUE
C              === ON CONSERVE LA DISTANCE
               COORP(3,K) = P(3)
36          CONTINUE
C           === (X,Y) EST INTERIEUR A LA SURFACE
            CALL COORSP(COORP,NNO,X,Y,NCGF,COOR3X,MAT1,ITEST)
            IF ( ITEST .EQ. 0 ) GOTO 1
C
            NUFAC = GEO4(IPE)
            NNOR = GEO4(IPE+1)
            IREFAC = GEO4(IPE+NNOR+2)
            GOTO 50
C
         ENDIF
C
1     CONTINUE
C ==== TOUS LES ELEMENTS ONT ETE TESTES POINT EXTERIEUR ===
      NUFAC = -1
      RETURN
C
50    CONTINUE
C
C === SUCCE ===
      IF ( NUPNT .NE. 0 ) THEN
         X = COOR3X(1)
         Y = COOR3X(2)
         Z = COOR3X(3)
         RETURN
      ENDIF
C
C ======================================================================
C RECHERCHE DU POINT LE PLUS PROCHE
C ======================================================================
C
      DMIN = 1.E30
C     ================ PLAN DE COUPE ==================
      IF ( NUFAC .EQ. -3 ) THEN
         DO 51 I = 1 , NNO
            DIS = 0.
            DO 52 J = 1 , 3
               DPF = COORP(J,I) - COOR3X(J)
               DIS = DIS + DPF * DPF
   52       CONTINUE
               IF ( DIS .LT. DMIN ) THEN
                  NUPN = I
                  DMIN = DIS
               ENDIF
   51    CONTINUE
         X = COORP(1,NUPN)
         Y = COORP(2,NUPN)
         Z = COORP(3,NUPN)
         RETURN
      ENDIF
C     =================================
      IF ( EQCUT(0) .EQ. 0 ) THEN
         CALL COORPF(IPE,GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
C
         CALL COORPO (NNO,NONO,GEO6,COORP)
         IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C
      ELSE
         CALL FACCUT(IPE,GEO4,GEO5,GEO6,M(IALACU),M(IACUTA),M(INAF1),
     +                NNO,NONO,XFAC,YFAC,ZFAC,XA1,YA1,ZA1,
     +                XA2,YA2,ZA2,-1,LSHRNK,*1000)
         DO 33 IC = 1 , NNO
            COORP(1,IC) = XFAC(IC)
            COORP(2,IC) = YFAC(IC)
            COORP(3,IC) = ZFAC(IC)
 33      CONTINUE
C
      ENDIF
C
      NUPN = 0
      DO 11 I = 1 , NNO
         IF ( NONO(I) .EQ. -1 ) GOTO 11
         DIS = 0.
         DO 12 J = 1 , 3
            DPF = COORP(J,I) - COOR3X(J)
            DIS = DIS + DPF * DPF
   12    CONTINUE
            IF ( DIS .LT. DMIN ) THEN
               NUPN = I
               DMIN = DIS
            ENDIF
   11 CONTINUE
C
      IF ( NUPN .NE. 0 ) THEN
         NUPNT =  NONO(NUPN)
         IREFPN = GEO7(NUPNT)
         X = GEO6(3*NUPNT - 2 )
         Y = GEO6(3*NUPNT - 1 )
         Z = GEO6(3*NUPNT)
      ELSE
         DO 34 I = 1 , NNO
            DIS = 0.
            DO 35 J = 1 , 3
               DPF = COORP(J,I) - COOR3X(J)
               DIS = DIS + DPF * DPF
   35       CONTINUE
               IF ( DIS .LT. DMIN ) THEN
                  NUPN = I
                  DMIN = DIS
               ENDIF
   34    CONTINUE
         X = COORP(1,NUPN)
         Y = COORP(2,NUPN)
         Z = COORP(3,NUPN)
         NUFAC = -2
      ENDIF
      RETURN
C
 1000 CONTINUE
      PRINT*,'>> COOR3D: ERREUR INTERNE !!!'
      NUFAC = -1
      END
