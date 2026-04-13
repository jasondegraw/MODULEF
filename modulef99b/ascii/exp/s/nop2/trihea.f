      SUBROUTINE TRIHEA(NEMAX,NPMAX,COOR,POIDS,HCON,TETE,IBLOC,JBLOC,
     +                  SIMP,CENTRE,RAYON,VOIS,NEWNUM,TRADET,
     +                  IOPT,NPROPA,ARETES,NE,NP,NBRINT,  
     +                  FRONT,LFRO,
     +                  X0,Y0,X1,Y1,HMIN,ECHAN,HECHAN,MAXECHAN,
     +                  CHAINE,MAXCHA,
     +                  NA,TABAR,NP2,CODEAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : VORONOI-DELAUNAY 2D
C  ---  ( CREATION DE POINTS INTERNES DANS UN MAILLAGE FRONTALIER ) 
C       ( A PARTIR DE TRIHE2 )
C  IN : TETE IBLOC : CONTROLE
C  --   CHAINE :TABLEAU DES SOMMETS RELIES A UN SOMMET DONNE PAR UNE 
C               ARETE QUE L'ON A JUGE CORRECTE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ERIC BRIERE DE L'ISLE INRIA 1993  
C                ( A PARTIR DE TRIHE2 )
C  ................................................................... 
      INTEGER TETE(0:IBLOC,0:JBLOC)  ,ARETES(2,2*NEMAX)
      REAL    HCON(0:IBLOC,0:JBLOC),HMIN,X0,Y0,X1,Y1
      INTEGER CHAINE(MAXCHA,NPMAX)
      INTEGER SIMP(3,NEMAX),VOIS(3,NEMAX),NEWNUM(4*NPMAX)
      INTEGER PHASE,LISTE(3000)
      INTEGER FRONT(2,LFRO),COIN
      INTEGER NA, NP2, TABAR(2,NA),CODEAR(NP2)
      REAL POIDS(NPMAX),CENTRE(2,NEMAX),RAYON(NEMAX)
      REAL COOR(2,NPMAX),ECHAN(2,MAXECHAN),HECHAN(MAXECHAN),GAMMA
      COMMON /V2DINI/IELDEP,GAMMA
      INTEGER TRADET(2*NEMAX),BASE
      CHARACTER*6 SORTIE
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      SEUIL  = 1.85
      MAXAR  = 2*NEMAX
C     
      IF ( IOPT .EQ. 0 ) THEN
C        ---   PAS DE POINTS INTERNES   ---
         CALL TASS2B(SIMP,VOIS,NE,CENTRE,RAYON)
         RETURN
      END IF  
C
C     ----------------------------------------------------------------
C     ------      POIDS FRONTALIERS ET INTERNES ( H LOCAUX )     -----
C     ---------------------------------------------------------------- 
      CALL INIPO2(FRONT,LFRO,NP,NBRINT,NEWNUM,COOR,POIDS)  
C     ----------------------------------------------------------------
C     ------              ESPACE DE CONTROLE                    ------
C     ----------------------------------------------------------------
      CALL INICON(COOR,NP,TETE,IBLOC,JBLOC,NEWNUM,NPMAX)
C     ----------------------------------------------------------------
C     ------     CREATION DE POINTS INTERNES                   -------
C     ----------------------------------------------------------------
C     ------------------------------------------------------------
C     INITIALISATION DU CHAINAGE : AUCUNE ARETE N'EST SUPPOSEE DE 
C     LONGUEUR CORRECTE
C     ------------------------------------------------------------

      DO 50 I=1,NP 
         CHAINE(1,I)=0
50    CONTINUE      

      DO 1 I=1,2*NEMAX
         TRADET(I) = 0
    1 CONTINUE  
      BASE = 0 
C      WRITE(*,*) 'MAXIMUM DE VAGUES (10 PAR EXEMPLE) ?'
C      READ(*,*) MAXITOUR 
C     !!!!!!!!
       MAXITOUR   = 10
C
      PHASE = 3
      IF ( IMPRE .GE. 4 ) THEN
         WRITE (IMPRIM,104)
      END IF
      ITOUR = 0 

CCC
      NPDATA = NP 
      GAMMA = 1. / 512. 
10    CONTINUE                      
      ILIST=0
      IF (ITOUR.GE.MAXITOUR) GOTO 11
      WRITE(IMPRIM,*)'NP = ',NP
      WRITE(IMPRIM,*)' *****  (TRIHEA) VAGUE NUMERO ',ITOUR + 1 
      CALL TABAR2 (SIMP,VOIS,NE,ARETES,NAR,MAXAR,CHAINE,MAXCHA)
      WRITE(IMPRIM,*)' -----  AVEC ',NAR,' ARETES LIBRES' 
      NPFIX=NP
      CALL STRATA(COOR,POIDS,SIMP,VOIS,ARETES,NAR,
     +            NE,NP,NEMAX,NPMAX,SORTIE,ILIST,
     +            X0,Y0,X1,Y1,HMIN,TETE,HCON,IBLOC,JBLOC,NEWNUM,
     +            ECHAN,HECHAN,MAXECHAN,CHAINE,MAXCHA)
11    IF (ILIST.GT.0)THEN
         WRITE(IMPRIM,*)' INSERTION DE ',ILIST,' SOMMETS'
         DEPART = NE 
            DO 4 I=1,ILIST
               NSDEP = DEPART
               J = NPFIX + I 
               BASE = BASE + 1 
               CALL TRIAN2(J,BASE,NSDEP,NP,NE,COOR,SIMP,VOIS,CENTRE,
     +              RAYON,NCYCL,NEWNUM(NEMAX+1),TRADET,TRADET(NEMAX+1),
     +              NEMAX,NPMAX,PHASE,IMPRE, 
     +              NA,TABAR,NP2,CODEAR)
               DEPART = IELDEP
    4       CONTINUE

            LONMAX = 1000
            ITMAX  = 64
            CRIMAX = 1.
         ITOUR = ITOUR + 1

         GO TO 10  
      
      ELSE
         WRITE(IMPRIM,*)' PAS D''INSERTION DE SOMMETS'

         WRITE(IMPRIM,*)' SWAPPING POUR ',NE,' TRIANGLES'
C     ----------------  SWAPPING INCONDITIONNEL ("COINS")  : 
C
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
C                     ---   SWAPP A TENTER :
                        IA1  = SIMP(JELV,IEL) 
                        JELV = VOIS(JELV,IEL) 
                        DO 31 J=1,3 
                           IF ( VOIS(J,JELV) .EQ. IEL ) THEN
                              IA2  = SIMP(J,JELV) 
                           END IF
   31                  CONTINUE
                     CALL SWACOI(IEL,JELV,SIMP,VOIS,COOR,IA1,IA2,IER)
                     END IF 
                  END IF
   40          CONTINUE 
               CALL MESQUA(COOR,SIMP,1,NE,QUALMI,QUALMA) 
C
C     ----------------  DECLENCHEMENT D'UNE OPTIMISATION   : 
C
            IF ( QUALMA .GT. SEUIL ) THEN
               IF ( IMPRE .GE. 4 ) THEN
                  WRITE (IMPRIM,103)
               END IF
C
C               DO 5 I=NPDATA+1,NP
C                  NEWNUM(NPMAX+I-1) = 0
C    5          CONTINUE
               DO 7 I=1,NE
                  DO 6 J=1,3
CCC                     ISOM = SIMP(J,I)
CCC                     IF ( ISOM .GT. NPDATA ) NEWNUM(NPMAX+ISOM-1) = I
                     NEWNUM(NPMAX+SIMP(J,I)-1) = I
    6             CONTINUE
    7          CONTINUE
               DO 8 I=NPDATA+1,NP
                  LISTE(1) = NEWNUM(NPMAX+I-1)
                  CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
                  CALL REGPOI(SIMP,CENTRE,RAYON,LISTE,LONG,COOR,POIDS,I,
     +                     ITMAX,CRIMAX,IRET)
    8          CONTINUE 
            END IF 

      ENDIF    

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
