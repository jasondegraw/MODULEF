       SUBROUTINE TRIAN2(IP,BASE,NSDEP,NP,NE,COOR,NSIMP,NVOIS,CENTRE,
     +      RAYON,NBELIM,NDET,TRAITE,DETRUI,NEMAX,NPMAX,PHASE,IMPRE,
     &                  NA,TABAR,NP2,CODEAR)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CHERCHE LES NBDET ELEMENTS A DETRUIRE ( TABLEAU NDET ) 
C  ---   PAR L'ARRIVEE DU POINT IP
C        LES ELEMENTS SONT TESTES VIA D/R  AVEC 
C            D = DIST( IP A CENTRE BOULE ) ET R RAYON BOULE
C  OUT : NBELIM   
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL G INRIA 1988 ET SUIVANTES
C  ...............................................................  
      INTEGER LON1,NBPILE,LONG,IP,NSDEP,NP,NE,NBELIM,
     +        NEMAX,NPMAX
      PARAMETER ( LON1 = 1024 , NBPILE = 2*LON1 , LONG = 4*LON1,
     +            IAFA1 = LONG + 1 )
C       TABLEAUX LOCAUX :
      INTEGER NPILE(NBPILE),FACOUT(4,LONG)
C
      REAL    COOR(2,NPMAX),CENTRE(2,NEMAX),RAYON(NEMAX)
      INTEGER NSIMP(3,NEMAX),NVOIS(3,NEMAX)
      INTEGER TRAITE(NEMAX),DETRUI(NEMAX),NDET(NEMAX) 
C
      REAL*8  XYZIP(2)
      INTEGER NA, NP2, TABAR(2,NA),CODEAR(NP2), NUM(2)
      INTEGER BASE,NEDEPA,BOUCLE,DELETE
      INTEGER NSVOI,IB,IFAC,JFAC,NPMAX1,IDET,IELP,
     +        ISELED,NBPOFA,IELNEW,I,K,NBPOTE,ITOPIL,IEL,IER,IFACE,
     +        NBFAC,NVC,NBDEP,NBDET,IPILE,NEPIL,NSFIN,NBPIL3
      REAL*8 DRAYON,DIST,DPT 
      INTEGER NFACE(2,3)
      INTEGER PEAUAS
      EXTERNAL PEAUAS
C
      DATA NFACE /3,2, 1,3, 2,1/
C     
      IMPRIM = IINFO('IMPRIMANTE')  
C      
      NBELIM = 1  
      NBDET  = 0 
      NBPIL3 = NBPILE - 3
C     ---    MISE A JOUR MARQUAGE EN CAS DE DEBORDEMENT : 
      IF ( BASE .GE. NPMAX - 2 ) THEN  
         DO IB=1,NEMAX
             NDET(IB)   = 0
             TRAITE(IB) = 0
         END DO 
         BASE = 1 
      END IF
C     -----------------------------------------------------------------
C     ----------------------------------------------------------------- 
C     --      RECHERCHE DU SIMPLEXE DE DEPART A PARTIR DE NSDEP      -- 
C     --      OUT : POINT DANS UN ELEMENT ===> UN ELEMENT            --
C     --            POINT SUR UNE FACE    ===> DEUX ELEMENTS         --
C     --            (SORTIE SELON IER DE TRIDEP)                     --
C     -----------------------------------------------------------------
C     -----------------------------------------------------------------
   30 CONTINUE
      IF ( NSIMP(1,NSDEP) .LE. 0 ) THEN
         NSDEP = NSDEP - 1 
         GO TO 30
      END IF 
C
      CALL TRIDEP(COOR,NE,NSIMP,NVOIS,IP,NSDEP,NSFIN,IER,
     +            TRAITE,BASE,NEMAX,IMPRE) 
      BASE = BASE + 1  
C
      IF ( IER .LT. 0 ) THEN 
         WRITE (IMPRIM,200) IP
         NBELIM = 0
         RETURN
      END IF
C
      ITOPIL = 1 
      XYZIP(1) = DBLE( COOR(1,IP) )
      XYZIP(2) = DBLE( COOR(2,IP) )
      IF ( IER .EQ. 0 ) THEN 
C        -------------------------------------------------------------
C        ---   IP EST DANS L'ELEMENT NSFIN                         --- 
C        -------------------------------------------------------------
         NEPIL  = 1
         NBDEP  = 1 
         NEDEPA = 3
         NPILE(1)      = NSFIN
         TRAITE(NSFIN) = BASE  
      ELSE 
C        -------------------------------------------------------------
C        ---   IP ,SUR UNE FACE, EST DANS LES 2 ELEMENTS VOISINS   ---  
C        -------------------------------------------------------------
         NEPIL  = 2 
         NBDEP  = 2 
         NEDEPA = 4 
         NPILE(1)      = NSFIN
         TRAITE(NSFIN) = BASE 
         NSVOI = NVOIS(IER,NSFIN)
         NPILE(2)      = NSVOI 
         TRAITE(NSVOI) = BASE 
      END IF
      IER  = 0
      GO TO 3  
C     ---------------------------------------------------------------
C     --  RECHERCHE DES ELEMENTS A DETRUIRE DE PROCHE EN PROCHE  ----
C     ---------------------------------------------------------------
    2 NSFIN = NPILE(ITOPIL)   
C     !!! PAS LA PEINE DE TESTER !!!
      IF ( ITOPIL .LE. NBDEP ) GO TO 3 
C     !!!                        !!!
      IF (NSIMP(1,NSFIN) .LT. 0 ) GO TO 5
C     --  CONSTRUIRE UNE LISTE LOCALE PLUS LARGE    --------------
      DIST = 0.D+00
      DO I=1,2
         DPT = XYZIP(I) - DBLE(CENTRE(I,NSFIN))
         DIST = DIST + DPT*DPT 
      ENDDO 
      DRAYON = DBLE( RAYON(NSFIN) )
C     ------   DECISION   ------
      IF ( DIST .GT. DRAYON ) THEN  
C        ---  NE PAS METTRE DANS LA TACHE : 
         GO TO 5
      END IF
C     -- ELEMENT EMPILE : 
    3 NBDET = NBDET + 1 
      IF ( NBDET .GT. LON1 ) THEN
         WRITE (IMPRIM,400)
         NBELIM = 0
         RETURN
      END IF
      NDET(NBDET)   = NSFIN
C
      IF ( NEPIL .GT. NBPIL3 ) THEN 
         WRITE (IMPRIM,500)
         NBELIM = 0
         RETURN
      END IF
C
      DO 4 I=1,3
         NVC = NVOIS(I,NSFIN) 
         IF ( NVC .LE. 0  ) GO TO 4 
         IF ( NSIMP(1,NVC) .LE. 0  ) GO TO 4 
         IF ( TRAITE(NVC)  .EQ. BASE ) GO TO 4 
C        INTERROGER L'ARETE DE NUMEROS NSIMP(NFACE(1,I),NSFIN)
C                                      NSIMP(NFACE(2,I),NSFIN)
C     CAS ARETE INTERNE
C
            NUM(1) = NSIMP(NFACE(1,I),NSFIN)
            NUM(2) = NSIMP(NFACE(2,I),NSFIN)
            IF ( NUM(1)+ NUM(2) .LE. NP2 ) THEN
               IF( PEAUAS(TABAR,NA,CODEAR,NP2,NUM) .NE. 0 )GO TO 4
            END IF
C        SI CONTRAINTE ==> GO TO 4 
         TRAITE(NVC) = BASE
         NEPIL = NEPIL + 1
         NPILE(NEPIL) = NVC  
    4 CONTINUE
    5 ITOPIL = ITOPIL + 1
      IF ( NEPIL .GE. ITOPIL ) GO TO 2
C
      IF ( NBDET .EQ. 0 ) THEN 
         WRITE (IMPRIM,600) EPS
         NBELIM = 0
         RETURN
      END IF
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BILAN ET SIMULATION :
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
      IELNEW = 0 
      ISELED = 0  
      DELETE = 0
      BOUCLE = MAX(20 * ABS( NBDET  - NBDEP), 20 )  
      IF ( BASE .GE. NPMAX - BOUCLE ) THEN  
         DO IB=1,NEMAX
             TRAITE(IB) = 0
         END DO  
         BASE = 1 
      END IF
C
      NPMAX1 = NPMAX + 1 
    8 CONTINUE 
      BASE   = BASE + 1 
      IFACE  = 2*NBDET 
      IPILE  = IFACE + IFACE
C
      IF ( IPILE .GE. LONG ) THEN
C        ---   DEBORDEMENT DE FACOUT :
         NBELIM = 0
         RETURN
      END IF
C
      DO I=1,NBDET
         K         = NDET(I)
         TRAITE(K) = BASE
      ENDDO
      CALL VOITRI(NBDET,NDET,NBDEP,NPILE,NSIMP,NVOIS,BASE,NPMAX1,
     +            NDET(IFACE),NDET(IPILE),TRAITE,IP,NBFAC,FACOUT) 
C
      IF ( NBFAC .LT. NEDEPA ) THEN 
          NBELIM = 0
          RETURN
      END IF 
C
      IF ( NBFAC .GT. LON1 ) THEN 
C        ---   DEBORDEMENT DANS UPDAT3 :
         NBELIM = 0
         RETURN
      END IF
C
      CALL POIARE(NBFAC,FACOUT,NBPOFA,DETRUI(IAFA1),LONG)
      IF ( NBPOFA .EQ. 0  ) THEN
         NBELIM = 0
         RETURN
      END IF 
C
      CALL POITRA(NBDET,NDET,NSIMP,NBPOTE,DETRUI,LONG,
     +            DETRUI(IAFA1),NBPOFA)
C
      IF ( NBPOTE .NE. 0 ) THEN
         IER = 8 
C         PRINT *,' ** WARNING : PROBLEME D''ETOILE ',NBPOTE,NBPOFA,
C     +           ' POINT ',IP 
         DELETE = 1 
         CALL SELED3(NSIMP,NVOIS,NBDET,NDET,NBDEP,NPILE,NBPOTE,
     +               IELP,IP,IER) 
         ISELED = ISELED + 1 
         IF ( IER .EQ. 8 ) THEN 
            NBELIM = 0
            RETURN
         ELSE IF ( IER .EQ. 0 ) THEN  
            GO TO 16
         END IF
      END IF 
C 
      CALL VERTAK(NE,IP,NBDET,NDET,COOR,NSIMP,
     +     NVOIS,CENTRE,RAYON,PHASE,NBFAC,FACOUT,IFAC,NEMAX,NPMAX) 
C   
      IF ( IFAC .EQ. 0 ) THEN  
C     ---   VERIFICATION OK :
         RETURN
      ELSE 
C        ---   ETOILE INCORRECTE :
CC         IF ( IMPRE .EQ. 1 ) THEN
CC            PRINT *,' ** WARNING TRIAN2 : POUR ',IP,' PB ETOILE ',
CC     +              IFAC,NBFAC,NEDEPA  
CC         END IF
         IF ( BOUCLE .EQ. ISELED ) THEN 
            NBELIM = 0
            RETURN
         END IF
         ISELED = ISELED + 1  
C
         IF ( DELETE .EQ. 1 ) THEN 
            IFAC =  ABS(IFAC)
         END IF
C 
         IF ( IFAC .GT. 0 ) THEN 
C           -----------------------------------------------------------
C           ---   ENLEVER DE LA LISTE ( LABEL 16 )                -----
C           ----------------------------------------------------------- 
            IELP = FACOUT(4,IFAC)
            JFAC = FACOUT(3,IFAC)
            DO  K=1,NBDEP
                IF ( IELP .EQ. NPILE(K) ) THEN  
                   NBELIM = 0
                   RETURN
                END IF
             ENDDO
             GO TO 16
         ELSE
            IFAC = - IFAC
C           -----------------------------------------------------------
C           ---   METTRE LE VOISIN DANS LA LISTE ( LABEL 15 )     -----
C           -----------------------------------------------------------
            IELP = FACOUT(4,IFAC)
            JFAC = FACOUT(3,IFAC)
            IEL  = IELP
            IELP = NVOIS(JFAC,IELP)
            IF ( IELP .NE. IELNEW .AND. IELP .NE. 0 ) THEN 
               IF ( NSIMP(1,IELP) .GT. 0 ) THEN   
C                 ------   ELEMENT INTERNE :
                  NBDET = NBDET + 1
                  NDET(NBDET)  = IELP
               ELSE
C                 ------   ELEMENT EXTERNE :
                  DELETE = 1 
                  IELP =  IEL
                  GO TO 16
               END IF
C            ---------------------------------------------------------
CCC           PRINT *,' ** TRIAN2 : ON AJOUTE ',IELP,' DANS LA LISTE'
C            ---------------------------------------------------------
            ELSE
               IELP = IEL
               DO K=1,NBDEP
                  IF ( IELP .EQ. NPILE(K) ) THEN  
                     NBELIM = 0
                     RETURN
                  END IF
               ENDDO
               GO TO 16
            END IF
            GO TO 8 
         END IF
      END IF 
C
   16 CONTINUE
      IDET = 0
      DO 17 I=1,NBDET 
         IF ( NDET(I) .NE. IELP ) THEN 
            IDET = IDET + 1
            NDET(IDET) = NDET(I)
         END IF
   17 CONTINUE  
      IELNEW = IELP
      NBDET = NBDET - 1
C           ----------------------------------------------------------
CCC         PRINT *,' ** TRIAN2 : ON ENLEVE ',IELP,' DANS LA LISTE (2)' 
C           ---------------------------------------------------------- 
      GO TO 8 
C
  200 FORMAT(' %% TRIAN2 : PB DANS TETDEP POUR ',I6)                    #F
  300 FORMAT(' %% TRIAN2 : FACE SUSPECTE ')                             #F
  400 FORMAT(' %% WARNING TRIAN2 : PILE SOUS DIMENSIONNEE (1) ')        #F
  500 FORMAT(' %% WARNING TRIAN2 : PILE TROP PETITE (2)' )              #F
  600 FORMAT(' %% TRIAN2 : WARNING EPS TROP PETIT ',E15.7)              #F
  700 FORMAT(' %% TRIAN2 : TACHE VIDE POUR  ',I6)                       #F
C
C 200 FORMAT(' %% TRIAN2 : PB IN ETDEP FOR ',I6)                        #GB
C 300 FORMAT(' %% TRIAN2 : SUSPECT FACE ')                              #GB
C 400 FORMAT(' %% WARNING TRIAN2 : STACK UNDER DIMENSIONED (1) ')       #GB
C 500 FORMAT(' %% WARNING TRIAN2 : STACK TOO SMALL         (2)' )       #GB
C 600 FORMAT(' %% TRIAN2 : WARNING EPS TOO SMALL ',E15.7)               #GB
C 700 FORMAT(' %% TRIAN2 : TASK EMPTY FOR  ',I6)                        #GB
C
      END
               
               
