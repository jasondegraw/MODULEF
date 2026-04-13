      SUBROUTINE TRC3VA( M,X,Y,ICHOIX,IOPTRA,GEO2,GEO4,GEO5,GEO6,NAFF,
     +SOL,SOLV,NPROB,OBS,PVU,IVERT,LISTPO,EXIST,VALEUR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER LA VALEUR D'UNE ISOVALEUR POINTEE EN 3D
C        TRACER LE VECTEUR VITESSE SUR UN POINTAGE D'ECRAN EN 3D
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE :
C ------
C     X,Y    : COORDONNEES COORDONNEES DU POINT DANS LE PLAN Z=-1
C     ICHOIX : CHOIX DE L'ECRITURE
C              = '6' --> UNIQUEMENT DANS LA FENETRE TEXTE
C              = 'S' --> STANDARD ( COULEUR NON FOND SUR LE DESSIN )
C              = 'F' --> COULEUR FOND SUR LE DESSIN
C              = 'X' --> COULEUR INDETERMINEE SUR LE DESSIN !
C              = 'W' --> NUMERO DE L'ISO !
C     IOPT1  : IOPTRA(1)
C     NAFF   : TABLEAU DES ARETES VISIBLES ( DEFARV OPTION -2 )
C     SOL    : TABLEAU DES SOLUTIONS SCALAIRES AUX NOEUDS
C     SOLV   : TABLEAU DES SOLUTIONS VECTORIELLES AUX NOEUDS
C     NPROB  : TYPE DE PROBLEME  : 0 --> MAILLAGE OU DEFORMEE
C                                : 1 --> ISOVALEUR
C                                : 2 --> VITESSE
C     OBS,PVU: POSITIONS DE L'OBSERVATEUR ET DU POINT VU
C     IVERT  : L'AXE VERTICAL
C     LISTPO : LISTE DE POINTEURS DANS GEO4 DES FACES FRONTIERES
C              CONSTRUITE PAR 'COCARF'
C     EXIST  : .TRUE. SI LISYPO EST ORDONNE SELON LA DISTANCE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA AOUT-1987
C ======================================================================
C
      DIMENSION GEO6(*),OBS(*),PVU(*),IOPTRA(*),GEO5(*),
     +         COORP(3,20),NONO(20),NPOI(20),SOL(*)
     +          ,M(*),LISTPO(*),SOLV(3,*),VECT(3),COOR3D(4)
      REAL VALEUR(*)
      INTEGER GEO2(*),GEO4(*),NAFF(*),COULRF,NUAR(20),FLENBR
      REAL MAT(4,4),P(4),MAT1(4,4)
      CHARACTER TEXTE*40 , ICHOIX*1,TNUISO*8
      LOGICAL FACFRO,FACVIS,FACSUS,OK,LSHRNK,EXIST,VUE,ALL,MIXT
      EXTERNAL COULRF
C
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC
     +            ,VALMIN,VALMAX,SHRINK,RAPORT,
     +FLECHE,VMIN,VMAX
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
      COMMON/ COMLOG / BIDON(5),MIXT,LVIDE(13)

       EXTERNAL DICHO
       INTEGER DICHO

  100  FORMAT('  VALEUR ',G10.4,' AU POINT DE COORDONNES ',E13.3,E13.3,
     + E13.3)
  101  FORMAT('  VALUE ',G10.4,' ON POINT ',E13.3,E13.3,E13.3)
  110 FORMAT(' VECTEUR : ( ',G10.4,' , ',G10.4,' , ',G10.4,' )')
  120 FORMAT(' NORME : ',G10.4 )
  150 FORMAT(' COORDONNEES : ( ',G10.4,' , ',G10.4,' , ',G10.4,' )')
  200 FORMAT(' ** WARNING TRC3VA : CAS BIZZARD ! ')
  300 FORMAT(' %% WARNING TRC3VA : POINT EXTERIEUR ')
C     INITIALISATION
      IMPRIM = IINFO('I')
      ILANG=IINFO('LANGUE')
      NSUP = IINFO('GRAND')
      CALL INBCOL(NBCOL)
      P(4) = 1.
      Z = -NSUP
      NSUP = NSUP * .1
      VUE = .TRUE.
      OK = .FALSE.
      ALL = MIXT
      IOPT1 = ABS(IOPTRA(1))
      IOPT2 = ABS(IOPTRA(2))
      IF ( IOPT1 .EQ. 8 ) ALL = .TRUE.
      IF ( IOPT2/10 .EQ. 1 ) ALL = .TRUE.
      LSHRNK = .FALSE.
      IF ( (IOPT1.GE.4 .AND. IOPT1.LE.6) .OR. IOPT1.EQ.8 ) LSHRNK=.TRUE.
      IF ( LSHRNK .AND. IOPT2 .EQ. 0 )  ALL = .TRUE.
      IF ( IOPT1.EQ.3 .OR. IOPT1.EQ.6 ) THEN
         Z = 0
         VUE = .FALSE.
      ENDIF
C     MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE 
      CALL INQFNT(XMI,XMA,YMI,YMA)
      CALL DRW3TX((YMA-YMI)*0.0125,0.,0)
C     ---  CALCUL DE LA MATRICE DE CHANGEMENT DE REPERE :
      CALL MATUNI(MAT)
      CALL REPERR(OBS(1),OBS(2),OBS(3),PVU(1),PVU(2),PVU(3),IVERT,MAT)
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
C          8 - CONTINUER AINSI POUR TOUTES LES FACETTES VISIBLES
C              QUAND LISYPO EST ORDONNE IL N'EST PAS NECESSAIRE
C              DE CONTINUER
C          9 - AFFICHAGE DU RESULTAT
C
      NBFF = GEO2(13)
C     === DETERMINER LE SENS DE PARCOURS DE LISYPO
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
         IF ( ( FACVIS .AND. VUE ) .OR.
     +        ( .NOT.FACVIS  .AND. .NOT.VUE ) ) THEN
            CONTINUE
         ELSE
            GOTO 1
         ENDIF
   20    CONTINUE
C        === FACETTE VISIBLE
C        === COORDONNEES ESPACE OBJET
         CALL COORPF(IPE,GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
C        === REJET SI LE DEGRE DE LIBERTE N'EXISTE PAS
         IF ( NPROB .EQ. 0 ) THEN
            CONTINUE
         ELSE IF ( NPROB .EQ. 1 ) THEN
            IF ( SOL(NONO(1)) .GT. NSUP ) GOTO 1
         ELSE
            IF ( SOLV(1,NONO(1)) .GT. NSUP ) GOTO 1
         ENDIF
         CALL COORPO (NNO,NONO,GEO6,COORP)
         IF ( LSHRNK ) CALL COPOSH (NNO,COORP,3,SHRINK)
C        === CHANGEMENT DE REPERE
         DO 3  K = 1 , NNO
            DO 2  J = 1 , 3
               P(J) = COORP(J,K)
    2       CONTINUE
            CALL TRSFO1(P,MAT)
C           === REJET SI AU MOINS UN DES POINTS SE TROUVE DERIERE L'OBS
            IF ( P(3) .GE. 0 ) GOTO 1
C           === PROJECTION DANS LE PLAN ( X ET Y SEULEMENT )
            DO 4  J = 1 , 2
               COORP(J,K) = P(J)/ABS(P(3))
    4       CONTINUE
C           === ON CONSERVE LA DISTANCE
            COORP(3,K) = P(3)
    3    CONTINUE
C        === (X,Y) SE TROUVE T-IL  A L'INTERIEUR DE L'ESPACE PROJETE
         CALL POSINT(X,Y,3,NCGF,COORP,ITEST)
         IF ( ITEST .EQ. 0 ) GOTO 1
C        === (X,Y) EST INTERIEUR A LA SURFACE
C        === CALCUL DE LA DISTANCE DU CENTRE DE GRAVITE A L'OBSERVATEUR
         CG = 0.
         DO 5  J = 1 , NNO
            CG = CG + COORP(3,J)
    5    CONTINUE
         CG = CG/FLOAT(NNO)
         IF ( (CG.GT.Z .AND. VUE) .OR. (CG.LT.Z .AND..NOT.VUE) ) THEN
C           === FACETTE PLUS PROCHE QUE LA PRECEDENTE CALCULEE OU
C               DE DE LA DISTANCE DE REFERENCE
C           === LA FACETTE DE REFERENCE EST A -(INFINI) OU A 0
C               SUIVANT L'OPTION
            Z = CG
            OK = .TRUE.
C           === CALCUL DE LA VALEUR
            IF ( NPROB .EQ. 0 ) THEN
               CONTINUE
            ELSE IF ( NPROB .EQ. 1 ) THEN
               CALL CALPOT(COORP,X,Y,NNO,NONO,NCGF,SOL,VAL)
            ELSE
               CALL CALVEC(COORP,X,Y,NNO,NONO,NNO,NPOI,NCGF,SOLV,VECT,3)
            ENDIF
            CALL COORSP(COORP,NNO,X,Y,NCGF,COOR3D,MAT1,ITEST)
           IF ( EXIST ) GOTO 50
         ELSE IF ( CG .EQ. Z ) THEN
C           === CAS VICIEUX !
            WRITE ( IMPRIM,200 )
         ENDIF
    1 CONTINUE
C ==== TOUS LES ELEMENTS ONT ETE TESTES ;IMPRESSION DU RESULTAT
   50 CONTINUE
      IF ( OK ) THEN
         IF ( NPROB .EQ. 0 ) THEN
            WRITE(IMPRIM,150) COOR3D(1),COOR3D(2),COOR3D(3)
         ELSE IF ( NPROB .EQ. 1 ) THEN
C           --- CAS DE L'EQUIPOTENTIEL
            CALL LIGH3(-1,-1,COULRF(-1))
            IF ( ICHOIX .EQ. '6' ) GOTO 13
            X = COOR3D(1)
            Y = COOR3D(2)
            Z = COOR3D(3)
C     ---   RECHERCHE DE L'ISOVALEURS :
            IF (ICHOIX .EQ. 'W') THEN
              EPS  = .2
            ELSE
              EPS  = .4
            ENDIF
            DIFFA=EPS*(VALEUR(NEQUI)-VALEUR(1))/NEQUI
            IER  = 0
            K=DICHO(VALEUR,NEQUI,VAL)
            K=MAX(K,1)
            IF(K.LT.NEQUI)THEN
              IF(ABS(VAL-VALEUR(K)).GT.ABS(VAL-VALEUR(K+1)))THEN
                K=K+1
              ENDIF
              IF(ABS(VAL-VALEUR(K)).GT.DIFFA)THEN
                IER = 1
              ENDIF
            ENDIF
            WRITE ( TEXTE , '(G10.4)' ) VAL
            IF ( IER .EQ. 0 ) THEN
              PRINT*,'%%%%%%% LA PLUS PROCHE ISOVALEUR NUMERO ',K
     +              ,'VAUT',VALEUR(K)
            ENDIF
            LONG=LONGG(TEXTE)
            IF ( ICHOIX .EQ. 'S' ) THEN
               ICOL=-1
               CALL LIGH3(-1,-1,COULRF(ICOL))
               CALL TXT3D(TEXTE,LONG,X,Y,Z)
            ELSE IF ( ICHOIX .EQ. 'F' ) THEN
               ICOL = 0
               CALL LIGH3(-1,-1,ICOL)
               CALL TXT3D(TEXTE,LONG,X,Y,Z)
               CALL LIGH3(-1,-1,COULRF(-1))
            ELSE IF ( ICHOIX .EQ. 'X' ) THEN
               ICOL = 1
               CALL LIGH3(-1,-1,COULRF(ICOL))
               CALL TXT3D(TEXTE,LONG,X,Y,Z)
               CALL LIGH3(-1,-1,COULRF(-1))
            ELSE IF (ICHOIX .EQ. 'W') THEN
C             ON MET LE NUMERO DE L'ISO 
              ICOL = -1
              IF(IER.EQ.0)THEN
                TNUISO='       '
                CALL LIGH3(-1,-1,COULRF(ICOL))
                WRITE(TNUISO,'(I8)')K
                LL=LONGG(TNUISO)
                CALL CTRTXT(0.5,0.5)
                CALL TXT3D(TNUISO,LL,X,Y,Z)
                CALL CTRTXT(0.,0.)
              ELSE
                PRINT*,'%%%%%%% TROP LOIN DE L''ISOVALEUR!.',K
              ENDIF
            ENDIF
C           --- RESTAURATION POUR REIMPRESSION
            IF ( FLENBR .GE. 100 ) THEN
               NUMMAN = 1
            ELSE
               FLENBR = FLENBR + 1.
               NUMMAN =  FLENBR
            ENDIF
            COOFLE(1,NUMMAN) = X
            COOFLE(2,NUMMAN) = Y
            COOFLE(3,NUMMAN) = Z
            COOFLE(4,NUMMAN) = FLOAT(LONG)
            IF (ICHOIX .EQ. 'W') THEN
              COOFLE(5,NUMMAN) = K
            ELSE
              COOFLE(5,NUMMAN) = VAL
            ENDIF
            COOFLE(6,NUMMAN) = FLOAT(ICOL)
   13       CONTINUE
            IF (ILANG .EQ. 0) THEN
              WRITE(IMPRIM,100) VAL,X,Y,Z
            ELSE
              WRITE(IMPRIM,101) VAL,X,Y,Z
            ENDIF
         ELSE
C           --- CAS DE LA VITESSE
            WRITE(IMPRIM,110) VECT(1),VECT(2),VECT(3)
            VNORME = SQRT( VECT(1)*VECT(1) + VECT(2)*VECT(2) +
     +                     VECT(3)*VECT(3) )
            WRITE (IMPRIM,120) VNORME
            IF ( ICHOIX .NE. '6' ) THEN
C              --- DETERMINATION DU RAPPORT DE MULTIPLICATION
               NUMFEN = 0
               NUMASQ = 0
               CALL TRFENE(XFIN,XFAX,YFIN,YFAX,NUMFEN)
               CALL TRMSQ3(XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX,NUMASQ)
               SCALE = ( XFAX-XFIN ) / ( XMAX-XMIN )
               FREEL = SCALE * VALMAX
               RAP = FLECHE / FREEL
               CALL FLECH3(COOR3D(1),COOR3D(2),COOR3D(3),
     +                     VECT(1)*RAP,VECT(2)*RAP,VECT(3)*RAP,IFLEC )
C              --- RESTAURATION POUR REIMPRESSION
               IF ( FLENBR .LT. 100 ) THEN
                  FLENBR = FLENBR + 1.
                  NUMMAN = FLENBR
               ELSE
                  NUMMAN = 1
               ENDIF
                  DO 30 NU = 1 , 3
                     COOFLE(NU,NUMMAN) = COOR3D(NU)
   30             CONTINUE
                  DO 31 NU = 4 , 6
                     COOFLE(NU,NUMMAN) = VECT(NU-3) * RAP
   31             CONTINUE
               ENDIF
            ENDIF
      ELSE
         CALL BIP(1)
         WRITE(IMPRIM,300)
      ENDIF
      END
