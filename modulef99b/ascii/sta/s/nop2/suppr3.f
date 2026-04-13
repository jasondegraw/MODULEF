      SUBROUTINE SUPPR3(NBRNOE,NBRINT,NP,NPMAX,COOR,
     +                  NE,LGEOM,GEOM,NQUAD,NOEL,
     +                  MARQPT,ELMSUP,MARQEL,NNOUVP)  

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ELIMINATION D'ARETES INTERNES, DONT LES SOMMETS APPARTIENNENT
C ---   A 3 QUADRANGLES EXACTEMENT.
C
C                       NP6                        NP5 
C                        *--------------------------*
C                       / \                        / \
C                      /   \        NQAQI         /   \
C                     /     \                    /     \
C                    /       \ NP2           NP1/       \
C                NP8*   NQ2   *----------------*   NQ1   *NP7 
C                    \       /                  \       /
C                     \     /                    \     /
C                      \   /          I           \   /
C                       \ /                        \ / 
C                        *--------------------------* 
C                       NP3                        NP4 
C
C
C                           /                    \
C                          /          OU          \
C                         /                        \       
C                        /                          \  
C                        
C
C                NP6     NP5                    NP6     NP5
C                 *-------*                      *-------*
C                /\         \                   /        /\  
C               /  \         \                 /        /  \
C              /    \  NQAQI  \               / NQAQI  /    \
C             /      \         \             /        /      \
C         NP8*        \         *NP7     NP8*        /        *NP7
C             \        \       /             \      /        /
C              \   I    \     /               \    /   I    /
C               \        \   /                 \  /        /
C                \        \ /                   \/        /
C                 *--------*                     *-------* 
C                NP3      NP4                   NP3     NP4
C
C IN :
C --
C NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER.
C NBRINT : NOMBRE DE POINTS INTERNES FOURNIS.
C NPMAX  : MAJORANT DU NOMBRE DE SOMMETS A GENERER.
C NE     : NOMBRE DE TRIANGLES DU MAILLAGE INITIAL.
C
C IN/OUT :
C ------
C NP     : NOMBRE DE POINTS DU MAILLAGE.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE.
C GEOM   : TABLEAU DES NUMEROS DES SOMMETS DES ELEMENTS DU MAILLAGE.
C LGEOM  : LONGUEUR DE CE TABLEAU.
C NQUAD  : NOMBRE DE QUADRANGLES DU MAILLAGE.
C NOEL   : TABLEAU RESTITUANT POUR CHAQUE POINT LES ELEMENTS DONT IL EST
C          SOMMET.
C ELMSUP : TABLEAU DES ELEMENTS SUPPRIMES. 
C MARQEL : TABLEAU DE MARQUE DES ELEMENTS SUPPRIMES.
C MARQPT : TABLEAU DE MARQUE DES POINTS A SUPPRIMER.
C NNOUVP : TABLEAU DE CORRESPONDANCE ANCIEN POINT NOUVEAU POINT.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      INTEGER NBRNOE,NBRINT,NP,NPMAX,NE,LGEOM,NQUAD
      REAL COOR(2,NPMAX)
      INTEGER GEOM(4,NE),NOEL(10,NPMAX)
      INTEGER MARQPT(NPMAX),ELMSUP(NE),MARQEL(NE),NNOUVP(NPMAX)
      INTEGER SIMP(4),MOD4(4)
      DATA MOD4/2,3,4,1/

      NBELMS = 0

      NBPFIX = NBRNOE + NBRINT

      CALL AZEROI(1,1,NE,ELMSUP)

      CALL AZEROI(1,1,NPMAX,MARQPT)

      CALL AZEROI(1,1,NE,MARQEL)

      DO 10 I = 1,NQUAD
         
         IF (MARQEL(I).EQ.0) THEN

            INDIC = 0

            J = 1
 20         CONTINUE
            IF ((J.LE.4).AND.(INDIC.EQ.0)) THEN
            
C---- ON NUMEROTE LES SOMMETS DU QUADRANGLE I. -------------------------

               NP1 = GEOM(J,I)
               J1 = MOD4(J) 
               NP2 = GEOM(J1,I)
               J1 = MOD4(J1)
               NP3 = GEOM(J1,I)
               J1 = MOD4(J1)
               NP4 = GEOM(J1,I)
               
               IF ((NP1.GT.NBPFIX).AND.(NP2.GT.NBPFIX).AND.
     +              ((NP3.GT.NBPFIX).OR.(NP4.GT.NBPFIX))) THEN

                  IF ((NOEL(1,NP1).EQ.3).AND.(NOEL(1,NP2).EQ.3)) THEN

C---- ON DETERMINE L'ELEMENT NQAQI ADJACENT AU QUADRANGLE I PAR L'ARETE
C---- D'EXTREMITES NP1 ET NP2. -----------------------------------------
 
                     CALL NOQADJ(NE,GEOM,NPMAX,NOEL,I,NP1,NP2,NQAQI,
     +                           NQUAD)

                     IF (NQAQI.LE.NQUAD) THEN

C---- ON DETERMINE L'INDICE K TEL QUE GEOM(K,NQAQI) = NP1. -------------

                        K = 1
 30                     CONTINUE
                        IF (GEOM(K,NQAQI).NE.NP1) THEN
                           K = K + 1
                           GOTO 30
                        ENDIF

C---- ON NUMEROTE LES AUTRES POINTS DU QUADRANGLE NQAQI. ---------------

                        K1 = MOD4(K)
                        NP5 = GEOM(K1,NQAQI)
                        K1 = MOD4(K1)
                        NP6 = GEOM(K1,NQAQI)

                        IF ((NP5.GT.NBRNOE).OR.(NP6.GT.NBRNOE)) THEN

C---- ON DETERMINE LE TROISIEME ELEMENT DONT LE POINT NP1 EST SOMMET ET
C---- ON NUMEROTE LE QUATRIEME POINT DE CET ELEMENT SI L'ELEMENT EST UN
C---- QUADRANGLE, SINON ON NOTE NP7 = 0. -------------------------------

                           CALL POELSO(NE,GEOM,NPMAX,NOEL,NP1,I,NQAQI,
     +                                 NP7,NQ1,NQUAD)

C---- ON DETERMINE LE TROISIEME ELEMENT DONT LE POINT NP2 EST SOMMET ET
C---- ON NUMEROTE LE QUATRIEME POINT DE CET ELEMENT SI L'ELEMENT EST UN
C---- QUADRANGLE, SINON ON NOTE NP8 = 0. -------------------------------

                           CALL POELSO(NE,GEOM,NPMAX,NOEL,NP2,I,NQAQI,
     +                                 NP8,NQ2,NQUAD)

C---- ON CONSTRUIT LES NOUVEAUX ELEMENTS S'ILS SONT CONVEXES. ----------
                                     
                           NBPAS1 = 0
                           NBPAS2 = 0  

 50                        CONTINUE
                           IF ( ((NOEL(1,NP3)+NOEL(1,NP5)).LE.
     +                          (NOEL(1,NP4)+NOEL(1,NP6))
     +                     .OR.NBPAS1.EQ.-1)
     +                     .AND. NBPAS2.NE.-1
     +                     ) THEN

                              NBPAS1 = 1
C---------------------------- SIMULER ----------------------------------
                                                       
                              SIMP(1) = NP5
                              SIMP(2) = NP3
                              SIMP(3) = NP4
                              SIMP(4) = NP7
                              CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                              IF (IRET.EQ.0) THEN

                                 SIMP(1) = NP3
                                 SIMP(2) = NP5
                                 SIMP(3) = NP6
                                 SIMP(4) = NP8
                                 CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,
     +                                       IRET)
                                 IF (IRET.EQ.0) THEN

C---------------------------------- FAIRE -----------------------------

                                    GEOM(1,I) = NP5
                                    GEOM(2,I) = NP3
                                    GEOM(3,I) = NP4
                                    GEOM(4,I) = NP7

                                    GEOM(1,NQAQI) = NP3
                                    GEOM(2,NQAQI) = NP5
                                    GEOM(3,NQAQI) = NP6
                                    GEOM(4,NQAQI) = NP8
                        
                                    CALL CHNGNO(NPMAX,NOEL,NP3,NQ2,
     +                                          NQAQI)
                                    CALL CHNGNO(NPMAX,NOEL,NP5,NQ1,I)
                                    CALL CHNGNO(NPMAX,NOEL,NP7,NQ1,I)
                                    CALL CHNGNO(NPMAX,NOEL,NP8,NQ2,
     +                                          NQAQI)
                     
                                    CALL SUPPNO(NPMAX,NOEL,NP4,NQ1)
                                    CALL SUPPNO(NPMAX,NOEL,NP6,NQ2)
                                             
                                    INDIC = 1

                                 ELSEIF (NBPAS2.EQ.0)THEN
C                                  POUR ALLER DANS LA BRANCHE ELSE
                                   NBPAS2=-1
                                   GOTO 50
                                 ENDIF

                              ELSEIF (NBPAS2.EQ.0)THEN
C                                POUR ALLER DANS LA BRANCHE ELSE
                                 NBPAS2=-1
                                 GOTO 50
                              ENDIF

                           ELSE
                              NBPAS2 = 1             

C---------------------------- SIMULER ----------------------------------

                              SIMP(1) = NP3
                              SIMP(2) = NP4
                              SIMP(3) = NP6
                              SIMP(4) = NP8
                              CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,IRET)
                              IF (IRET.EQ.0) THEN

                                 SIMP(1) = NP5
                                 SIMP(2) = NP6
                                 SIMP(3) = NP4
                                 SIMP(4) = NP7
                                 CALL MESELQ(COOR,SIMP,1,QUAL,SURFAC,
     +                                       IRET)
                                 IF (IRET.EQ.0) THEN
                                                                        
C---------------------------------- FAIRE ------------------------------

                                    GEOM(1,I) = NP3
                                    GEOM(2,I) = NP4
                                    GEOM(3,I) = NP6
                                    GEOM(4,I) = NP8
                            
                                    GEOM(1,NQAQI) = NP5
                                    GEOM(2,NQAQI) = NP6
                                    GEOM(3,NQAQI) = NP4
                                    GEOM(4,NQAQI) = NP7
                        
                                    CALL CHNGNO(NPMAX,NOEL,NP4,NQ1,
     +                                          NQAQI)
                                    CALL CHNGNO(NPMAX,NOEL,NP6,NQ2,I)
                                    CALL CHNGNO(NPMAX,NOEL,NP7,NQ1,
     +                                          NQAQI)
                                    CALL CHNGNO(NPMAX,NOEL,NP8,NQ2,I)
                           
                                    CALL SUPPNO(NPMAX,NOEL,NP3,NQ2)
                                    CALL SUPPNO(NPMAX,NOEL,NP5,NQ1)
                                           
                                    INDIC = 1
                           
                                 ELSEIF (NBPAS1.EQ.0)THEN
                                   NBPAS1=-1
                                   GOTO 50
                                 ENDIF
                              
                              ELSEIF (NBPAS1.EQ.0)THEN
                                 NBPAS1=-1
                                 GOTO 50
                              ENDIF

                           ENDIF
                                             
                           IF (INDIC.EQ.1) THEN
C---- ON INSERE LES ELEMENTS NQ1 ET NQ2 DANS LE TABLEAU DES ELEMENTS A 
C---- SUPPRIMER. ------------------------------------------------------
                              CALL INSTRI(NE,ELMSUP,NBELMS,NQ1)
                              CALL INSTRI(NE,ELMSUP,NBELMS,NQ2)

C---- ON MARQUE LES ELEMENTS A SUPPRIMER. -----------------------------
                              MARQEL(NQ1) = 1
                              MARQEL(NQ2) = 1

C---- ON MARQUE LES POINTS A SUPPRIMER. -------------------------------
                              MARQPT(NP1) = 1
                              MARQPT(NP2) = 1
                           ENDIF

                        ENDIF
                        
                     ENDIF

                  ENDIF

               ENDIF
            
               J = J + 1

               GOTO 20

            ENDIF
         
         ENDIF   

 10   CONTINUE

      CALL RECTAB(NE,NP,NPMAX,NQUAD,GEOM,LGEOM,COOR,NOEL,
     +            ELMSUP,NBELMS,NBRNOE,
     +            MARQPT,NNOUVP)

      END
