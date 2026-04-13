      SUBROUTINE TRIHE0(M,XM,NEMAX,NPMAX,PT,NSIMP,CENTRE,
     &                  RAYON,NVOIS,NEWNUM,TRADET,NE,NP,
     &                  NA,TABAR,NP2,CODEAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : VORONOI-DELAUNAY 2D
C  ---   MAILLER LA BOITE ENGLOBANTE A PARTIR DES POINTS DONNES :
C        POINTS DU CONTOUR, POINTS FORCES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1989   (MODIFIE 1994)
C  ...................................................................
      DIMENSION M(*),XM(*)
      INTEGER PHASE,NSIMP(3,NEMAX),NVOIS(3,NEMAX),NEWNUM(4*NPMAX)
      INTEGER NA, NP2, TABAR(2,NA),CODEAR(NP2)
      INTEGER DEPART(2),IBOUCL
      REAL CENTRE(2,NEMAX),RAYON(NEMAX),PT(2,NPMAX)
      REAL CENSC(2),GROS,RAYSC,XMIN,XMAX,YMIN,YMAX,GAMMA
      COMMON /V2DINI/IELDEP,GAMMA
      INTEGER TRADET(2*NEMAX),BASE
  100 FORMAT(' DEBUT INSERTION DES ',I6,' POINTS DONNES')               #F
  200 FORMAT(' FIN INSERTION DES POINTS DONNES')                        #F
  300 FORMAT( ' %% WARNING TRIHE0 : POINTS A RECYCLER : ',I6)           #F
  400 FORMAT( ' %% ERREUR  TRIHE0 : CYCLE INFERNAL --> STOP ')          #F
C 100 FORMAT(' INSERTION OF THE ',I6,' GIVEN POINTS')                   #GB
C 200 FORMAT(' END OF GIVEN POINTS INSERTION ')                         #GB
C 300 FORMAT( ' %% WARNING TRIHE0 : POINTS NOT MERGED : ',I6)           #GB
C 400 FORMAT( ' %% ERROR TRIHE0 : INFINITE CYCLE --> STOP ')            #GB
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD') 
C     ----------------------------------------------------------------
C     ------      DECALAGE DE 4 POUR LA BOITE                   ------
C     ----------------------------------------------------------------
      DO 1 J=NP,1,-1
         DO 1 I=1,2
            PT(I,4+J) = PT(I,J)
    1 CONTINUE
      NP = NP + 4
      PHASE = 1
C     ----------------------------------------------------------------
C     ------   CALCUL DU RAYON ET DU CENTRE DE LA SCENE         ------
C     ----------------------------------------------------------------
      GROS = 2.D00
      XMIN = PT(1,5)
      YMIN = PT(2,5)
      XMAX = XMIN
      YMAX = YMIN
      DO 3 I=5,NP
         XMIN = MIN( XMIN , PT(1,I) )
         YMIN = MIN( YMIN , PT(2,I) )
         XMAX = MAX( XMAX , PT(1,I) )
         YMAX = MAX( YMAX , PT(2,I) )
    3 CONTINUE
      DELTAX = XMAX - XMIN
      DELTAY = YMAX - YMIN
      CENSC(1) = XMIN + DELTAX / 2.
      CENSC(2) = YMIN + DELTAY / 2.
      RAYSC = MAX(DELTAX,DELTAY) / 2.D00
C     -----------------------------------------------------------------
C     --   NORMALISATION PUIS INITIALISATION  DE LA TRIANGULATION   ---
C     -----------------------------------------------------------------
      NBINI = NP
      CALL BOITE4(NP,NE,PT,NSIMP,NVOIS,CENTRE,RAYON,GROS,RAYSC,CENSC)
C
      NBELIM = 0 
      GAMMA  = 1. / 512.
      DO 4 I=1,2*NEMAX
         TRADET(I) = 0
    4 CONTINUE 
      BASE = 0 
C     
      NSDEP = NE
      DO 6 I=NBINI+1,NP
         J = I
         BASE = BASE + 1 
         CALL TRIAN2(J,BASE,NSDEP,NP,NE,PT,NSIMP,NVOIS,CENTRE,
     +        RAYON,NCYCL,NEWNUM(NEMAX+1),TRADET,TRADET(NEMAX+1),
     +        NEMAX,NPMAX,PHASE,IMPRE,
     +        NA,TABAR,NP2,CODEAR)
         NSDEP = IELDEP
    6 CONTINUE
C
      NPTOT     = NP
      DEPART(1) = 1
      DEPART(2) = 1
      INSER  = 0
      NP   = NBINI
      IF ( IMPRE .GE. 4 ) THEN
         WRITE (IMPRIM,100)  NPTOT - 12
      END IF
      DO 7 I=5,NP,2
         J = I
         NSDEP = DEPART(1)
         INSER = INSER + 1
         IF ( INSER .GT. NP-4 ) GO TO 7
         BASE = BASE + 1 
         CALL TRIAN2(J,BASE,NSDEP,NP,NE,PT,NSIMP,NVOIS,CENTRE,
     +        RAYON,NCYCL,NEWNUM(NEMAX+1),TRADET,TRADET(NEMAX+1),
     +        NEMAX,NPMAX,PHASE,IMPRE,
     +        NA,TABAR,NP2,CODEAR)
         DEPART(1) = IELDEP
         IF ( NCYCL .EQ. 0 ) THEN
            NBELIM = NBELIM + 1
            NEWNUM(NBELIM) = J
         END IF
         J = NP - MOD(NP,2) - I + 5
         NSDEP = DEPART(2)
         INSER = INSER + 1
         IF ( INSER .GT. NP-4 ) GO TO 7
         BASE = BASE + 1 
         CALL TRIAN2(J,BASE,NSDEP,NP,NE,PT,NSIMP,NVOIS,CENTRE,
     +        RAYON,NCYCL,NEWNUM(NEMAX+1),TRADET,TRADET(NEMAX+1),
     +        NEMAX,NPMAX,PHASE,IMPRE,
     +        NA,TABAR,NP2,CODEAR)
         DEPART(2) = IELDEP
         IF ( NCYCL .EQ. 0 ) THEN
            NBELIM = NBELIM + 1
            NEWNUM(NBELIM) = J
         END IF
    7 CONTINUE
      IF ( IMPRE .LT. 0 .OR. IMPRE .GT. 8 ) CALL CONTO2(NE,NSIMP,NVOIS)
C     -----------------------------------------------------------------
C     ------      RECYCLAGE DES POINTS ELIMINES                  ------
C     -----------------------------------------------------------------
C          ( EN PRINCIPE NBELIM = 0 !! , ICI DEUXIEME CHANCE ) 
      IBOUCL = 0
    8 CONTINUE 
      IBOUCL = IBOUCL + 1 
      IF ( NBELIM .NE. 0 ) THEN
         WRITE (IMPRIM,300) NBELIM
         NBLIM2 = NBELIM
         NBELIM = 0
         DO 11 I=1,NBLIM2
            NSDEP = NE
            BASE = BASE + 1 
            CALL TRIAN2(NEWNUM(I),BASE,NSDEP,NP,NE,PT,NSIMP,NVOIS,
     +           CENTRE,RAYON,NCYCL,NEWNUM(NEMAX+1),TRADET,
     +           TRADET(NEMAX+1),NEMAX,NPMAX,PHASE,IMPRE,
     +           NA,TABAR,NP2,CODEAR)
            IF ( NCYCL .EQ. 0 ) THEN
               NBELIM = NBELIM + 1
               NEWNUM(NPMAX+NBELIM) = NEWNUM(I)
            END IF
   11    CONTINUE
         IF ( NBELIM .NE. 0 ) THEN
            IF ( NBELIM .EQ. NBLIM2 ) THEN 
               GAMMA = GAMMA / 8.
               IF ( IBOUCL .GT. 5 ) THEN
                  WRITE (IMPRIM,400) 
                  CALL TILT 
               END IF 
            ELSE
               IBOUCL = 0
            END IF
            DO 12 I=1,NBELIM
               NEWNUM(I) = NEWNUM(NPMAX+I)
   12       CONTINUE
            GO TO 8
         END IF
      END IF
      NP = NPTOT
      IF ( IMPRE .GE. 4 ) THEN
         WRITE (IMPRIM,200)
      END IF
      END
