      SUBROUTINE EXTPEA(ITYP,GEO2,GEO4,GEO5,GEO6,GEO7,NUFICP,NUFICF,
     +                  MPOINT,ISELFB,ISELSB,INV,LSSD)
C ======================================================================
C BUT : EXTRAIRE LA BD DE LA PEAU
C ======================================================================
C ENTREE:
C     ITYP  : TYPE DE DONNEES DEMANDEES
C             = 1 PEAU EXACTE
C             = 2 PEAU DECOUPEE EN TRIANGLES
C             = ... PAS ENCORE PROGRAMME !!
C     GEO2...7 : TABLEAUX DE LA SD GEOM
C     NUFICP   : NUMERO DU FICHIER FORMATTE DES POINTS
C     NUFICF   : NUMERO DU FICHIER FORMATTE DES FACES
C     MPOINT   : TABLEAU DE TRAVAIL DIMENSION = NOMBRE DE POINTS
C SORTIE :
C     PAS DE SORTIE EN PARAMETRE
C     FICHIER FORMATTE DE LA FORME SUIVANTE
C
C     NOMBRE_DE_FACES
C     NB_POINT_FACES IP1 ... IPN REFFAC REFAR1 ... REFARN
C     ...
C     NOMBRE_DE_POINTS
C     X Y Z REFPOI
C     ...
C ======================================================================
C     A.GOLGOLAB  INRIA AOUT 1988
C ======================================================================
C
      INTEGER GEO2(*),GEO4(*),GEO5(3,*),GEO7(*),MPOINT(*),ISELFB(*),
     +ISELSB(*),LSSD(2,*)
      LOGICAL INV
      REAL GEO6(3,*)
      INTEGER NUPOI(8),NUAR(8),NCODE(8)
      DATA NCODE / 1, 2, 3, -4, 5, 6, 7, 8 /
C     < DANS NCODE SEULS LES INDICES 3 ET 4 SONT UTILISES!>
C
C === MARQUAGE DES POINTS INTERNES ===
      NPO = GEO2(2)
      NBF = GEO2(4)
      DO 5 I = 1 , NPO
         MPOINT(I) = 0
    5 CONTINUE
C
      NBPEX = 0
      IA = 0
C
      DO 4 I = 1 , NBF
         IPF = IA + 1
         IA = IA + 2
         NBRAR = GEO4(IA)
         IAS = IA
         IA = IA + ABS(NBRAR) + 1
         CALL SELFAC(ISELFB,GEO4,IAS,*4)
         CALL SELSD(ISELSB,LSSD,GEO4(IAS-1),*4)
         IF ( NBRAR .LT. 0 ) GOTO 4
C        === FACE FRONTIERES --> POINTS FRONTIERES
         CALL COORPF(IPF,GEO4,GEO5,GEO6,NUPOI,NBPOI,NUAR,NCGE)
         DO 6 J = 1 , NBPOI
            IF ( MPOINT(NUPOI(J)) .NE. 0 ) GOTO 6
C           === POINT DE LA PEAU ===
            NBPEX = NBPEX + 1
            MPOINT(NUPOI(J)) = 1
    6    CONTINUE
    4 CONTINUE
C
C === FICHIER DES POINTS ===
      WRITE(NUFICP,*) NBPEX
      N = 0
      DO 1 I = 1 , NPO
         IF ( MPOINT(I) .NE. 0 ) THEN
            WRITE(NUFICP,*) GEO6(1,I),GEO6(2,I),GEO6(3,I),GEO7(I)
            N = N + 1
            MPOINT(I) = N
         ENDIF
    1 CONTINUE
C
C === FICHIER DES FACES ===
      IA = 0
      NBFAC = 0
C
         CALL TRUNIT(NFSCR)
         OPEN(NFSCR,STATUS='SCRATCH')
         NFP = NFSCR
C
      DO 2 I = 1 , NBF
         IPF = IA + 1
         IA = IA + 2
         NBRAR = GEO4(IA)
         IF ( NBRAR .LT. 0 ) THEN
C           === FACE NON FRONTIERE ===
            IA = IA - NBRAR + 1
            GOTO 2
C
         ELSE
C           === FACE FRONTIERE ===
            IAS = IA
            IA = IA + NBRAR + 1
            CALL SELFAC(ISELFB,GEO4,IAS,*2)
            CALL SELSD(ISELSB,LSSD,GEO4(IAS-1),*2)
            CALL COORPF(IPF,GEO4,GEO5,GEO6,NUPOI,NBPOI,NUAR,NCGE)
            NREFFA = GEO4(IA)
            IF ( INV ) THEN
               CALL SWAPI(NUPOI(1),NUPOI(3))
               IF ( NBPOI .EQ. 3 ) THEN
                  CALL SWAPI(NUAR(1),NUAR(3))
               ELSE IF ( NBPOI .EQ. 4 ) THEN
                  CALL SWAPI(NUAR(1),NUAR(2))
                  CALL SWAPI(NUAR(3),NUAR(4))
               ENDIF
            ENDIF
C
            IF ( ITYP .EQ. 1 ) THEN
               WRITE(NFP,*) NBPOI,(MPOINT(NUPOI(J)),J=1,NBPOI),
     +         NREFFA,(GEO5(3,NUAR(K)),K=1,NBPOI)
               NBFAC = NBFAC + 1
C
            ELSE IF ( ITYP .EQ. 2 ) THEN
               IF ( NCGE .EQ. 3 ) THEN
                  NBFAC = NBFAC + 1
C                 === LA FACE EST TRIANGULAIRE ===
                  WRITE(NFP,*) NBPOI,(MPOINT(NUPOI(J)),J=1,NBPOI),NREFFA
     +            ,(GEO5(3,NUAR(K)),K=1,NBPOI)
C
               ELSE IF ( NCGE .EQ. 4 ) THEN
C                 === FACE RECTANGULAIRE-->ON LA DECOUPE EN 2 TRIANGLES:
                  NBFAC = NBFAC + 2
                  D1 = DIST2P(GEO6(1,NUPOI(1)),GEO6(1,NUPOI(3)))
                  D2 = DIST2P(GEO6(1,NUPOI(2)),GEO6(1,NUPOI(4)))
C
                  IF ( D2 .LT. D1 ) THEN
                     WRITE(NFP,*) 3,MPOINT(NUPOI(4)),
     +                MPOINT(NUPOI(1)),MPOINT(NUPOI(2)),
     +                NREFFA,GEO5(3,NUAR(4)),GEO5(3,NUAR(1)),0
C
                     WRITE(NFP,*) 3,MPOINT(NUPOI(2)),
     +               MPOINT(NUPOI(3)),MPOINT(NUPOI(4)),NREFFA,
     +               GEO5(3,NUAR(2)),GEO5(3,NUAR(3)),0
C
                  ELSE
                     WRITE(NFP,*) 3,MPOINT(NUPOI(3)),
     +               MPOINT(NUPOI(4)),MPOINT(NUPOI(1)),NREFFA,
     +               GEO5(3,NUAR(3)),GEO5(3,NUAR(4)),0
C
                     WRITE(NFP,*) 3,MPOINT(NUPOI(1)),MPOINT(NUPOI(2))
     +               ,MPOINT(NUPOI(3)),NREFFA,
     +               GEO5(3,NUAR(1)),GEO5(3,NUAR(2)),0
C
                  ENDIF
C
               ELSE
C                 === GEOMETRIE INCONNUE ===
                  CALL TILT
               ENDIF
C
C
            ELSE
C              === TYPE NON PROGRAMME ===
               CALL TILT
            ENDIF
         ENDIF
    2 CONTINUE
C
C
C === TRANSFERT DE FICHIER SCRATCH SUR NUFICP AVEC INDICATION DU NBFAC
      REWIND(NFP)
      WRITE(NUFICF,*) NBFAC,0
      DO 3 I = 1 , NBFAC
         READ (NFP,*) NBPOI,(NUPOI(J),J=1,NBPOI),NREFFA,
     +   (NUAR(K),K=1,NBPOI)
         WRITE (NUFICF,*) NCODE(NBPOI),(NUPOI(J),J=1,NBPOI),NREFFA,
     +   (NUAR(K),K=1,NBPOI)
    3 CONTINUE
      CLOSE(NFSCR)
      END
