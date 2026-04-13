      SUBROUTINE SUPPR1(NBRNOE,NBRINT,NP,NPMAX,COOR,
     +                  NE,LGEOM,GEOM,NQUAD,NOEL,
     +                  MARQPT,ELMSUP,NNOUVP)  

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ELIMINATION D'ELEMENTS DONT DEUX SOMMETS OPPOSES SONT SOMMETS
C ---   D'EXACTEMENT TROIS ELEMENTS.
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
C MARQPT : TABLEAU DE MARQUE DES POINTS A SUPPRIMER.
C NNOUVP : TABLEAU DE CORRESPONDANCE ANCIEN POINT NOUVEAU POINT.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      INTEGER NBRNOE,NBRINT,NP,NPMAX,NE,LGEOM,NQUAD
      REAL COOR(2,NPMAX)
      INTEGER GEOM(4,NE),NOEL(10,NPMAX)
      INTEGER MARQPT(NPMAX),ELMSUP(NE),NNOUVP(NPMAX)
      INTEGER NUMP(4),G(4)
      INTEGER MOD4(4)
      DATA MOD4/2,3,4,1/

      NBELMS = 0

      NBPFIX = NBRNOE + NBRINT

      CALL AZEROI(1,1,NE,ELMSUP)

      CALL AZEROI(1,1,NPMAX,MARQPT)

      DO 10 I = 1,NQUAD

         NP1 = GEOM(1,I)
         NP2 = GEOM(2,I)
         NP3 = GEOM(3,I)
         NP4 = GEOM(4,I)

         IF ((NOEL(1,NP1).EQ.3).AND.(NOEL(1,NP3).EQ.3)) THEN

            IF ((NP1.GT.NBPFIX).AND.(NP3.GT.NBPFIX)) THEN

               DO 20 J = 2,4

                  NTJ = NOEL(J,NP1)

                  IF (NTJ.NE.I) THEN

                     K = 1
 25                  CONTINUE
                     IF (GEOM(K,NTJ).NE.NP1) THEN
                        K = K + 1
                        GOTO 25
                     ENDIF
                     GEOM(K,NTJ) = NP3

                     NOEL(1,NP3) = NOEL(1,NP3) + 1
                     NOEL(NOEL(1,NP3)+1,NP3) = NTJ

                  ENDIF

 20            CONTINUE

               CALL SUPPNO(NPMAX,NOEL,NP3,I)
               CALL SUPPNO(NPMAX,NOEL,NP2,I)
               CALL SUPPNO(NPMAX,NOEL,NP4,I)

               COOR(1,NP3) = 0.5 * (COOR(1,NP1) + COOR(1,NP3))
               COOR(2,NP3) = 0.5 * (COOR(2,NP1) + COOR(2,NP3))
            
               NBELMS = NBELMS + 1
               ELMSUP(NBELMS) = I

               MARQPT(NP1) = 1

            ENDIF

         ELSE

            IF ((NOEL(1,NP2).EQ.3).AND.(NOEL(1,NP4).EQ.3)) THEN

               IF ((NP2.GT.NBPFIX).AND.(NP4.GT.NBPFIX)) THEN

                  DO 30 J = 2,4

                     NTJ = NOEL(J,NP2)

                     IF (NTJ.NE.I) THEN

                        K = 1
 35                     CONTINUE
                        IF (GEOM(K,NTJ).NE.NP2) THEN
                           K = K + 1
                           GOTO 35
                        ENDIF
                        GEOM(K,NTJ) = NP4

                        NOEL(1,NP4) = NOEL(1,NP4) + 1
                        NOEL(NOEL(1,NP4)+1,NP4) = NTJ

                     ENDIF

 30               CONTINUE

                  CALL SUPPNO(NPMAX,NOEL,NP4,I)
                  CALL SUPPNO(NPMAX,NOEL,NP1,I)
                  CALL SUPPNO(NPMAX,NOEL,NP3,I)
            
                  COOR(1,NP4) = 0.5 * (COOR(1,NP2) + COOR(1,NP4))
                  COOR(2,NP4) = 0.5 * (COOR(2,NP2) + COOR(2,NP4))
            
                  NBELMS = NBELMS + 1
                  ELMSUP(NBELMS) = I

                  MARQPT(NP2) = 1

               ENDIF

            ENDIF

         ENDIF
         
 10   CONTINUE

      CALL RECTAB(NE,NP,NPMAX,NQUAD,GEOM,LGEOM,COOR,NOEL,
     +            ELMSUP,NBELMS,NBRNOE,
     +            MARQPT,NNOUVP)

      END
