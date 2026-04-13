      SUBROUTINE TRIH00(ARETE,NAMAX,NA,TABAR,CODEAR,NP2)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : MARQUER ARETES IMPOSEES 
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C      PROGRAMMEUR : L. FRANCEZ           SIMULOG      FEVRIER 1995
C     ...............................................................  
C
      INTEGER NAMAX, ARETE(2,NAMAX),NP2
      INTEGER TABAR(2,NAMAX),CODEAR(NP2)
      INTEGER NMIN,SOMME,JPRINT 
      INTEGER I,IA,NUM1,NUM2
      INTEGER II
      INTEGER  IINFO
      EXTERNAL IINFO
C
      IMPRIM = IINFO('IMPRIMANTE')
C
C      PRINT *,' TRIH00 : DEBUT CONSTRUCTION PEAU ',NP2,NP3
C     ------             INITIALISATIONS             ------
      DO 1 I=1,NP2 
         CODEAR(I) = 0
    1 CONTINUE 
      DO 4 I=1,NAMAX
         TABAR(1,I) = 0
         TABAR(2,I) = 0
    4 CONTINUE
C     ------             REMPLISSAGE                 ------  
      NAMAX1 = NAMAX
      NA     = 0 
      JPRINT = 0
      DO 20 I=1,NAMAX 
C
         NUM1 = ARETE(1,I)
         NUM2 = ARETE(2,I)
         NMIN  = MIN(NUM1,NUM2)
         SOMME = NUM1 + NUM2 
         IA    = CODEAR(SOMME)
 81      CONTINUE
         IF ( IA .EQ. 0 ) THEN
C     ---  ARETE NOUVELLE  ---
            NA = NA + 1 
            TABAR(1,NA)   = NMIN 
            TABAR(2,NA)   = CODEAR(SOMME) 
            CODEAR(SOMME) = NA  
         ELSE 
C     ---  PARCOURS DU CHAINAGE POUR VOIR  --- 
            IF ( NMIN .NE. TABAR(1,IA) ) THEN
               IA = TABAR(2,IA)
               GO TO 81 
            ELSE
               JPRINT = JPRINT + 1
               IF ( JPRINT .LT. 32 ) THEN
                  WRITE(IMPRIM,'(A,2(1X,I10))')
     +             '%% TRIH00 : DEUX FOIS LA MEME ARETE IMPOSEE :',
     +                 (ARETE(II,I),II=1,2)
               END IF
               CALL TRTATA(ARETE(1,I+1),ARETE(1,I),(NAMAX-I)*2)
               NAMAX1 = NAMAX1-1
            END IF
         END IF
C
 20   CONTINUE 
cc      PRINT *,' TRIH00 : FIN CONSTRUCTION PEAU : ',
cc     +        NA, ' ARETES' ,NP2       
      NAMAX = NAMAX1
      END
