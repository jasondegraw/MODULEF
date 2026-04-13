      SUBROUTINE ESPCON(NP,NPMAX,COOR,NE,NEMAX,SIMP,VOIS,POIDS,SEGMIN,
     +           X0,Y0,X1,Y1,DC,CX,CY,NPROPA,POIGRI,LONGRI,MARK)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CONSTRUIT UN ESPACE DE CONTROLE DE LA TAILLE DES TRIANGLES.
C ---
C
C IN :
C --
C NP     : NOMBRE DE POINTS DU PREMIER MAILLAGE DE VORONOI.
C NPMAX  : NOMBRE DE POINTS MAXIMAL DU MAILLAGE FINAL.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE DE VORONOI.
C NE     : NOMBRE DE TRIANGLES DU PREMIER MAILLAGE DE VORONOI. 
C NEMAX  : NOMBRE D'ELEMENTS MAXIMAL DU MAILLAGE FINAL.
C SIMP   : TABLEAU DES NUMEROS DES SOMMETS DES TRIANGLES DE CE MAILLAGE.
C VOIS   : TABLEAU DES NUMEROS DES ELEMENTS VOISINS DES TRIANGLES.
C POIDS  : TABLEAU DES POIDS DES SOMMETS DU PREMIER MAILLAGE DE VORONOI.
C SEGMIN : LONGUEUR DU PLUS PETIT SEGMENT DU CONTOUR.
C X0,Y0  : COORDONNEES DU COIN INFERIEUR GAUCHE DU MAILLAGE VIRTUEL.
C X1,Y1  : COORDONNEES DU COIN SUPERIEUR DROIT DU MAILLAGE VIRTUEL.
C NPROPA : COEFFICIENT DE PROPAGATION ET TYPE DE CELLE-CI.
C MARK   : COULEUR 
C
C OUT :
C ---
C DC     : PAS DE LA GRILLE DES POIDS (EN X ET EN Y).
C CX,CY  : NOMBRE DE CASES EN ABSCISSE ET EN ORDONNEE DE LA GRILLE.
C POIGRI : TABLEAU DES POIDS DES NOEUDS DE LA GRILLE.
C
C APPELLE TETDEP.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................
           
      INTEGER NE,NEMAX,CX,CY,NPROPA
      INTEGER SIMP(3,NEMAX),VOIS(3,NEMAX),MARK(NEMAX),BASE
      INTEGER NP,NPMAX
      REAL COOR(2,NPMAX),POIDS(NPMAX),POIGRI(2*LONGRI) 
      REAL SEGMIN,X0,Y0,X1,Y1,DC(2) 
      REAL*8  DCX,DCY,DPMAX
             
      INTEGER IP,NSDEP,NSFIN,INDI,INDJ,DEBLIG,FINLIG,PAS,IER,NOP,A,I
      INTEGER ISOM,NEXT(3),NI,NNI,IMPRES
      REAL XP,YP,X(3),Y(3),H(3),D(3)
      REAL AIRE(3),SOMAIR,SIGMA,OMEGA,FACT,COEFDC
      PARAMETER (COEFDC=1.15)
      DATA NEXT /2,3,1/
C
      BASE  = 0 
      DO 1 I=1,NE 
         MARK(I) = 0
    1 CONTINUE 
      BASE = 1  
C
C     ---- PAS DE LA GRILLE DES POIDS ---------------------------------
C
C     A PRIORI SEGMIN MAIS IL FAUT TENIR COMPTE DES POINTS FIXES
C     
      DO 2 I=1,NP
         IF ( POIDS(I) .GT. 0.0001  ) THEN
         SEGMIN = MIN(SEGMIN,POIDS(I)) 
         END IF
    2 CONTINUE
      DC(1) = SEGMIN * COEFDC
      DC(2) = SEGMIN * COEFDC

C---- NOMBRE DE CASES EN ABSCISSE ET EN ORDONNEE DU MAILLAGE VIRTUEL ---
      DPMAX = DBLE(LONGRI) 
      IBOUCL = 0
    5 CONTINUE 
      IF (DC(1) .NE. 0.0 .AND. DC(2) .NE. 0.0 ) THEN
        CX    = (X1-X0) / DC(1)
        CY    = (Y1-Y0) / DC(2) 
        CX    = MAX(CX,5)
        CY    = MAX(CY,5)
        DC(1) = (X1-X0) / CX 
        DC(2) = (Y1-Y0) / CY 
      ELSE
        WRITE(*,*) ' %% ERREUR ESPCON : LE PAS DE LA GRILLE EST NUL ' 
        CALL TILT
      ENDIF 
      DCX = DBLE(CX) + 1.
      DCY = DBLE(CY) + 1.
      IF (DCX*DCY .GT. 2*DPMAX) THEN 
        DC(1) = COEFDC * DC(1) 
        DC(2) = COEFDC * DC(2) 
        WRITE(*,*) ' ** WARNING ESPCON : PAS DE LA GRILLE GROSSI.'
        WRITE(*,*) '             ',DC(1),DC(2),CX,CY,LONGRI,IBOUCL 
        WRITE(*,*) '             ',DCX,DCY,DPMAX
        WRITE(*,*) '             ',X0,Y0,X1,Y1
        IBOUCL = IBOUCL + 1 
        GO TO 5
      ENDIF 
      IF ( IBOUCL .GE. 12 ) THEN
         WRITE(*,*) ' ** WARNING TRIFRO : QUADTREE PREFERABLE'
         WRITE(*,*) ' NON PREVU, ON CONTINUE NEANMOINS !! '
      END IF

C---- ADRESSE DE TOUS LES NOEUDS ET NUMERO DU PREMIER TRIANGLE DE DEPART

      IP = NP + 1
      NSDEP = 1

C---- PARCOURS EN LACETS DE TOUTES LES LIGNES DE LA GRILLE -------------
      DO 50 INDJ = 0,CY

C------ CHOIX DU SENS DE LA LIGNE POUR PARCOURIR LA GRILLE EN LACETS ---

        IF (MOD(INDJ,2) .EQ. 0) THEN
          DEBLIG = 0
          FINLIG = CX
          PAS = 1
        ELSE
          DEBLIG = CX
          FINLIG = 0
          PAS = -1
        ENDIF

C------ PARCOURS DE TOUS LES NOEUDS P DE LA MEME LIGNE DE LA GRILLE ----

        DO 40 INDI = DEBLIG,FINLIG,PAS

C-------- NUMERO ET COORDONNES DU NOEUD P ------------------------------

          NOP = INDI + 1 + INDJ*(CX+1)  
          XP = X0 + INDI * DC(1)
          YP = Y0 + INDJ * DC(2)
          COOR(1,IP) = XP
          COOR(2,IP) = YP

C-------- RECHERCHE DU TRIANGLE DU MAILLAGE DE VORONOI CONTENANT P -----

          IMPRES = -20
          CALL TRIDEP(COOR,NE,SIMP,VOIS,IP,NSDEP,NSFIN,IER,
     +            MARK,BASE,NEMAX,IMPRES) 
          BASE = BASE + 1  
C          CALL TETDEP(COOR,NE,SIMP,VOIS,IP,NSDEP,NSFIN,IER,IMPRES)

C-------- NUMEROS, COORDONNEES, POIDS DES SOMMETS DU TRIANGLE ----------

          DO 10 I = 1,3
            ISOM   = ABS(SIMP(I,NSFIN))
            X(I) = COOR(1,ISOM) - XP
            Y(I) = COOR(2,ISOM) - YP
            H(I) = POIDS(ISOM)
10        CONTINUE

C-------- CALCUL DU POIDS AU NOEUD P PAR INTERPOLATION P1 --------------

          SOMAIR = 0.0
          SIGMA  = 0.0
          DO 20 I = 1,3
            NI  = NEXT(I)
            NNI = NEXT(NI)
            AIRE(I) = X(NI)*Y(NNI) - X(NNI)*Y(NI)
            IF (H(I) .NE. 0.0) THEN
              SOMAIR = SOMAIR + AIRE(I)
              SIGMA  = SIGMA  + AIRE(I)*H(I) 
            ENDIF
20        CONTINUE 
          IF (SOMAIR .NE. 0.0) THEN  
            POIGRI(NOP) = SIGMA / SOMAIR
          ELSE
            POIGRI(NOP) = 0.0
          ENDIF

C-------- DILUTION EVENTUELLE ------------------------------------------

          A = ABS(NPROPA)
          IF (A .GT. 1) THEN
C---------- CALCUL DU NOMBRE FACT DE FOIS OU L'ON APPLIQUE LA RAISON ---
            FACT = 0.0
            DO 30 I = 1,3
              D(I) = SQRT((X(I)-XP)*(X(I)-XP) + (Y(I)-YP)*(Y(I)-YP))
              IF (H(I) .NE. 0.0) THEN
                FACT = FACT + D(I) / H(I) * AIRE(I)
              ENDIF
30          CONTINUE
            IF (SOMAIR .NE. 0.0) THEN
              FACT = FACT / SOMAIR
            ELSE
              FACT = 0.0
            ENDIF
C---------- CORRECTION DU POIDS EN P PAR UN COEFFICIENT DE DILUTION ----
            IF (FACT .GT. 1) THEN
              IF (NPROPA .GT. 0) THEN
C-------------- DILUTION AVEC UNE RAISON GEOMETRIQUE -------------------
                OMEGA = 1. + (A - 1) / 20.
                POIGRI(NOP) = POIGRI(NOP) * OMEGA ** FACT
              ELSE IF (NPROPA .LT. 0) THEN
C-------------- DILUTION AVEC UNE RAISON ARITHMETIQUE ------------------
                OMEGA = (A - 1) / 20.
                POIGRI(NOP) = POIGRI(NOP) * (1 + OMEGA * FACT)
              ENDIF
            ENDIF
          ENDIF

C-------- LA PROCHAINE RECHERCHE DE TRIANGLE PARTIRA DU DERNIER TROUVE -

          NSDEP = NSFIN

40      CONTINUE

50    CONTINUE

      END

