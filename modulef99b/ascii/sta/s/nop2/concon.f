      SUBROUTINE CONCON(X0,Y0,X1,Y1,
     +                  POIDS,COOR,NP,POIGRI,LONGX,LONGY,SIMP,VOIS,NE,
     +                  MARK,NEMAX)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER LES POIDS DE L'ESPACE DE CONTROLE
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER LONGX,LONGY
      REAL POIDS(NP),COOR(2,NP+1),POIGRI(0:LONGX,0:LONGY)
      INTEGER SIMP(3,NE),VOIS(3,NE),MARK(NEMAX),BASE 
      INTEGER ISOM,CX,CY,DEBLIG,FINLIG,PAS
      REAL    X0,Y0,X1,Y1,X(3),Y(3),H(3),AIRE(3)
C
      INTEGER NEXT(3)
      DATA NEXT /2,3,1/
C
C     ---   CONSTRUITE LES POIDS DE LA "BOITE DE CONTROLE"  ---
      DELTAX  = X1 - X0
      DELTAY  = Y1 - Y0  
      CX      = DELTAX / LONGX  
      CY      = DELTAY / LONGY  
C
C---- ADRESSE DE TOUS LES NOEUDS ET NUMERO DU PREMIER TRIANGLE DE DEPART
C
      IP    = NP + 1
      NSDEP = 1  
      BASE  = 0 
      DO 1 I=1,NE 
         MARK(I) = 0
    1 CONTINUE 
      BASE = 1
C
C---- PARCOURS EN LACETS DE TOUTES LES LIGNES DE LA GRILLE -------------
C        
      print *,' concon : longx longy cx cy ',longx,longy,cx,cy
      DO 50 INDJ = 0,LONGY
C                    
C------ CHOIX DU SENS DE LA LIGNE POUR PARCOURIR LA GRILLE EN LACETS ---
C
        IF (MOD(INDJ,2) .EQ. 0) THEN
          DEBLIG = 0
          FINLIG = LONGX
          PAS = 1
        ELSE
          DEBLIG = LONGX
          FINLIG = 0
          PAS = -1
        ENDIF
C
C------ PARCOURS DE TOUS LES NOEUDS P DE LA MEME LIGNE DE LA GRILLE ----
C
        DO 40 INDI = DEBLIG,FINLIG,PAS

C-------- NUMERO ET COORDONNES DU NOEUD P ------------------------------

          XP         =  X0 + INDI * CX
          YP         =  Y0 + INDJ * CY
          COOR(1,IP) = XP
          COOR(2,IP) = YP
C
C-------- RECHERCHE DU TRIANGLE DU MAILLAGE DE VORONOI CONTENANT P -----
C          
          IMPRES = -20  
          CALL TRIDEP(COOR,NE,SIMP,VOIS,IP,NSDEP,NSFIN,IER,
     +            MARK,BASE,NEMAX,IMPRES) 
          BASE = BASE + 1  
C         CALL TETDEP(COOR,NE,SIMP,VOIS,IP,NSDEP,NSFIN,IER,IMPRES) 
          NSDEP = NSFIN
C          PRINT *,' POINT ',INDI,INDJ,IER,NSFIN
C
C-------- NUMEROS, COORDONNEES, POIDS DES SOMMETS DU TRIANGLE ----------
C
          DO 10 I = 1,3
            ISOM   = ABS(SIMP(I,NSFIN))
            H(I)   = POIDS(ISOM) 
            IF ( H(I) .LE. 0.0 ) THEN
                POIGRI(INDI,INDJ) = 0.  
                GO TO 40
            END IF
            X(I)   = COOR(1,ISOM) - XP
            Y(I)   = COOR(2,ISOM) - YP
10        CONTINUE

C-------- CALCUL DU POIDS AU NOEUD P PAR INTERPOLATION P1 --------------

          AIRE(1) = X(2)*Y(3) - X(3)*Y(2)
          AIRE(2) = X(3)*Y(1) - X(1)*Y(3)
          AIRE(3) = X(1)*Y(2) - X(2)*Y(1)
          SOMAIR = 0.0
          SIGMA  = 0.0
          DO 20 I = 1,3
             SOMAIR = SOMAIR + AIRE(I)
             SIGMA  = SIGMA  + AIRE(I)*H(I) 
20        CONTINUE 
          POIGRI(INDI,INDJ) = SIGMA / SOMAIR
C            WRITE(*,*) '      (CONCON NO) : POIGRI(',INDI,INDJ,') =',
C     +          POIGRI(INDI,INDJ)
40      CONTINUE

50    CONTINUE 
C      print *,' long = ',long
C      write (*,'(10(1X,F8.1))') ((poigri(i,j),i=0,longx),j=0,longy) 
      END                                                
