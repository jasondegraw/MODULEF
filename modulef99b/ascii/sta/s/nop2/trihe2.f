      SUBROUTINE TRIHE2(NEMAX,NPMAX,COOR,POIDS,SIMP,
     &                  CENTRE,RAYON,VOIS,NEWNUM,TRADET,
     +                  IOPT,NPROPA,FRONT,LFRO,NE,NP,NBRINT,
     +                  NA,TABAR,NP2,CODEAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : VORONOI-DELAUNAY 2D
C  ---  ( CREATION DE POINTS INTERNES DANS UN MAILLAGE FRONTALIER )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1989
C  ...................................................................
      PARAMETER (IBLOC=2**7)
      INTEGER NA, NP2, TABAR(2,NA),CODEAR(NP2)
      INTEGER TETE(0:IBLOC,0:IBLOC)
      INTEGER SIMP(3,NEMAX),VOIS(3,NEMAX),NEWNUM(4*NPMAX)
      INTEGER PHASE,DEPART,COIN,FRONT(2,LFRO),LISTE(3000)
      REAL POIDS(NPMAX),CENTRE(2,NEMAX),RAYON(NEMAX)
      REAL COOR(2,NPMAX),GAMMA
      INTEGER TRADET(2*NEMAX),BASE
      CHARACTER*6 SORTIE
      COMMON /V2DINI/IELDEP,GAMMA
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C     
      IF ( IOPT .EQ. 0 ) THEN
C        ---   PAS DE POINTS INTERNES   ---
         CALL TASS2B(SIMP,VOIS,NE,CENTRE,RAYON)
         RETURN
      END IF 
C
      SEUIL = 1.98 
      GAMMA = 1. / 512.
C     ----------------------------------------------------------------
C     ------      POIDS FRONTALIERS ET INTERNES ( H LOCAUX )     -----
C     ----------------------------------------------------------------
      CALL INIPO2(FRONT,LFRO,NP,NBRINT,NEWNUM,COOR,POIDS)
C     ----------------------------------------------------------------
C     ------              ESPACE DE CONTROLE                    ------
C     ----------------------------------------------------------------
      CALL INICON(COOR,NP,TETE,IBLOC,IBLOC,NEWNUM,NPMAX)
C     ----------------------------------------------------------------
C     ------     CREATION DE POINTS INTERNES                   -------
C     ----------------------------------------------------------------
      DO 1 I=1,2*NEMAX
         TRADET(I) = 0
    1 CONTINUE 
      BASE = 0
C
      PHASE = 3
      IF ( NPROPA .LT. 0 ) THEN
         ITYPE = 1
      ELSE
         ITYPE = 0
      END IF
      PROPA = 1. + FLOAT(ABS(NPROPA) - 1) / 20.
      IF ( IMPRE .GE. 4 ) THEN
         WRITE (IMPRIM,104)
         IF ( ITYPE .EQ. 1 ) THEN
            WRITE (IMPRIM,100)
         ELSE
            WRITE (IMPRIM,101)
         END IF
         WRITE (IMPRIM,102) PROPA
      END IF
      ITOUR = 0
      DEPART = NE
   10 CONTINUE
      NPFIX = NP
         INI    = 1
         IPILE  = 0
    3    CONTINUE
         CALL STRATE(COOR,POIDS,SIMP,VOIS,INI,
     +              ITYPE,PROPA,NE,NP,NPFIX,NEMAX,NPMAX,
     +              SORTIE,ILIST,TETE,IBLOC,NEWNUM,
     +              NA,TABAR,NP2,CODEAR)
         IF ( SORTIE .EQ. 'FIN   ' ) THEN
            DO 4 I=1,IPILE
               NSDEP = DEPART
               J = NPFIX + I 
               BASE = BASE + 1 
               CALL TRIAN2(J,BASE,NSDEP,NP,NE,COOR,SIMP,VOIS,CENTRE,
     +              RAYON,NCYCL,NEWNUM(NEMAX+1),TRADET,TRADET(NEMAX+1),
     +              NEMAX,NPMAX,PHASE,IMPRE,
     +              NA,TABAR,NP2,CODEAR)
               DEPART = IELDEP
C
    4       CONTINUE
            IF ( IMPRE .GE. 4 ) THEN
               WRITE (IMPRIM,105) IPILE
            END IF
            LONMAX = 1000
            ITMAX  = 64
            CRIMAX = 1.
            CALL MESQUA(COOR,SIMP,1,NE,QUALMI,QUALMA) 
            IF ( IPILE .EQ. 0 .OR. QUALMA .LE. SEUIL ) THEN
               ITOUR = 10
            END IF
            IF ( ITOUR .EQ. 10 ) THEN
C
C     ----------------  SWAPPING INCONDITIONNEL ("COINS")  : 
C              
               ISWAP = 0
               DO 40 IEL = 1,NE 
                  IS1 = SIMP(1,IEL) 
                  IF ( IS1 .GT. 0 ) THEN 
                     COIN = 0 
                     JELV = 0
                     DO 32 J=1,3 
                        IELV = VOIS(J,IEL)
                        IF ( IELV .LE. 0 ) THEN 
                           COIN = COIN + 1  
                        ELSE IF ( SIMP(1,IELV) .LE. 0 ) THEN
                           COIN = COIN + 1 
                        ELSE
                           JELV = J
                        END IF
   32                CONTINUE 
                     IF ( COIN .EQ. 2 ) THEN 
                      ISWAP = 1
C                     ---   SWAPP A TENTER :
                      IA1  = SIMP(JELV,IEL) 
                      JELV = VOIS(JELV,IEL) 
                      DO 31 J=1,3 
                        IF ( VOIS(J,JELV) .EQ. IEL ) THEN
                           IA2  = SIMP(J,JELV) 
                       CALL SWACOI(IEL,JELV,SIMP,VOIS,COOR,IA1,IA2,IER)
                           GO TO 40
                        END IF
   31                 CONTINUE
                     END IF 
                  END IF
   40          CONTINUE 
               IF ( ISWAP .EQ. 1 ) THEN
                  CALL MESQUA(COOR,SIMP,1,NE,QUALMI,QUALMA)
               END IF 
            END IF
C
C     ----------------  DECLENCHEMENT D'UNE OPTIMISATION   : 
C
            IF ( QUALMA .GT. SEUIL ) THEN
               IF ( IMPRE .GE. 4 ) THEN
                  WRITE (IMPRIM,103)
               END IF
C
               DO 5 I=NPFIX+1,NP
                  NEWNUM(NPMAX+I-1) = 0
    5          CONTINUE
               DO 7 I=1,NE
                  DO 6 J=1,3
                     ISOM = SIMP(J,I)
                     IF ( ISOM .GT. NPFIX ) NEWNUM(NPMAX+ISOM-1) = I
    6             CONTINUE
    7          CONTINUE
               DO 8 I=NPFIX+1,NP
                  LISTE(1) = NEWNUM(NPMAX+I-1)
                  CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
                  CALL REGPOI(SIMP,CENTRE,RAYON,LISTE,LONG,COOR,POIDS,I,
     +                     ITMAX,CRIMAX,IRET)
    8          CONTINUE 
            END IF
            ITOUR = ITOUR + 1
            IF ( ITOUR .LE. 2 ) GO TO 10
            GO TO 20
         ELSE IF ( SORTIE .EQ. 'INSERT' ) THEN
            IPILE = IPILE + ILIST
            INI = INI + 1
            GO TO 3
         END IF
   20 CONTINUE
C     ----------------------------------------------------------------
C     -----     COMPRESSION DE LA B.D.                       ---------
C     ----------------------------------------------------------------
      CALL TASS2B(SIMP,VOIS,NE,CENTRE,RAYON)
C     ----------------------------------------------------------------
C     -----    CONTROLE ET APPRECIATION FINALE               ---------
C     ----------------------------------------------------------------
      CALL MESQUA(COOR,SIMP,1,NE,QUALMI,QUALMA)
C
  100 FORMAT(' PROGRESSION ARITHMETIQUE ')                              #F
  101 FORMAT(' PROGRESSION GEOMETRIQUE ')                               #F
  102 FORMAT(' RAISON DE LA PROGRESSION : ',F15.7)                      #F
  103 FORMAT(' OPTIMISATION INTERNE ')                                  #F
  104 FORMAT(' DEBUT CREATION DES POINTS INTERNES')                     #F
  105 FORMAT(' FIN INSERTION DES ',I8,' POINTS INTERNES CREES')         #F
C
C 100 FORMAT(' ARITHMETIC DISTRIBUTION ')                               #GB
C 101 FORMAT(' GEOMETRIC DISTRIBUTION ')                                #GB
C 102 FORMAT(' RATIO OF THE DISTRIBUTION : ',F15.7)                     #GB
C 103 FORMAT(' INTERNAL OPTIMIZATION ')                                 #GB
C 104 FORMAT(' START OF CREATION OF INTERNAL POINTS')                   #GB
C 105 FORMAT(' END INSERTION OF THE ',I8,' INTERNAL POINTS CREATED')    #GB
C
      END
