C/MEMBR ADD NAME=SUPPR2,SSI=0
      SUBROUTINE SUPPR2(NBRNOE,NBRINT,NP,NPMAX,COOR,
     +                  NE,LGEOM,GEOM,NQUAD,NOEL,
     +                  MARQPT,ELMSUP,NNOUVP)  
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ELIMINATION DES NOEUDS INTERNES, QUI SONT SOMMETS DE DEUX 
C ---   QUADRANGLES EXACTEMENT.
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
C PROGRAMMEUR : JF. BOUGEL  - 1993
C ......................................................................
      INTEGER NBRNOE,NBRINT,NP,NPMAX,NE,LGEOM,NQUAD
      REAL COOR(2,NPMAX)
      INTEGER GEOM(4,NE),NOEL(10,NPMAX)
      INTEGER MARQPT(NPMAX),ELMSUP(NE),NNOUVP(NPMAX)
      INTEGER NUMP(4),G(4)
      INTEGER NEXT(4)
      DATA NEXT/2,3,4,1/

      NBELMS = 0

      CALL AZEROI(1,1,NE,ELMSUP)

      CALL AZEROI(1,1,NPMAX,MARQPT)

      DO 10 I = 1,NQUAD

         DO 20 J = 1,4
            NUMP(J) = GEOM(J,I)
 20      CONTINUE
         
         DO 30 J = 1,4

            IF ( NOEL(1,NUMP(J)) .EQ. 2 .AND.
     +           NUMP(J) .GT. (NBRNOE + NBRINT) .AND. 
     +           MARQPT(NUMP(J)) .EQ. 0 ) THEN

               NELADJ = NOEL(2,NUMP(J))
               IF (NELADJ.EQ.I) THEN
                  NELADJ = NOEL(3,NUMP(J))
               ENDIF

               K = 1
 35            CONTINUE
               IF (GEOM(K,NELADJ).NE.NUMP(J)) THEN
                  K = K + 1
                  GOTO 35
               ENDIF

               J1   = NEXT(J)
               G(1) = GEOM(J1,I)
               CALL SUPPNO(NPMAX,NOEL,G(1),I)

               J1   = NEXT(J1)
               G(2) = GEOM(J1,I)
               CALL CHNGNO(NPMAX,NOEL,G(2),I,NELADJ)

               J1   = NEXT(J1)
               G(3) = GEOM(J1,I)
               CALL SUPPNO(NPMAX,NOEL,G(3),I)

               IF (NELADJ.LE.NQUAD) THEN
                  GEOM(4,NELADJ) = GEOM(NEXT(NEXT(K)),NELADJ)
               ENDIF
               
               DO 40 L = 1,3
                  GEOM(L,NELADJ) = G(L)
 40            CONTINUE

               NBELMS = NBELMS + 1
               ELMSUP(NBELMS) = I
               
               MARQPT(NUMP(J)) = 1

               GOTO  50

            ENDIF

 30      CONTINUE

 50      CONTINUE

 10   CONTINUE

      CALL RECTAB(NE,NP,NPMAX,NQUAD,GEOM,LGEOM,COOR,NOEL,
     +            ELMSUP,NBELMS,NBRNOE,MARQPT,NNOUVP)

      END

