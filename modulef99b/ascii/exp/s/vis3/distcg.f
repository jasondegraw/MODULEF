       SUBROUTINE DISTCG(NBF,GEO4,GEO5,GEO6,OBSS,DIST,NUMFAC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES DISTANCES DES FACETTES FRONTIERES A L'OBSERVATEUR
C  --
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     GEO4 : TABLEAU DESCRIPTIF DES NBF FACES DE L'ELEMENT
C     GEO5 : TABLEAU DESCRIPTIF DES NBA ARETES DU MAILLAGE
C     GEO6 : TABLEAU DES COORDONNES DES SOMMETS
C     OBSS : EMPLACEMENT DE L'OBSERVATEUR PAR RAPPORT A L'ORIGINE
C     DIST : TABLEAU DE TRAVAIL
C     NUMFAC : TABLEAU DE TRAVAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA JUILLET-1987
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION GEO6(3,*),OBSS(3),DIST(NBF),XG(3),XG1(3), NUMFAC(*)
      INTEGER GEO5(3,*),GEO4(*)
C
         NBFF  = 0
         IPOIN = 1
         DO 25 I = 1 ,NBF
            NUMLOC = GEO4(IPOIN + 1)
            IF (NUMLOC .LE. 0) THEN
C              TRAITEMENT DES FACES FRONTIERES REMISE A JOUR DU POINTEUR
               IPOIN = IPOIN + ABS(NUMLOC) + 3
               GO TO 25
            END IF
C           CALCUL DE LA DISTANCE DU CENTRE DE GRAVITE A L'OBSERVATEUR
            NBFF = NBFF + 1
            IARET = IPOIN + 1
C           NUMFAC PERMET DE STOCKER LES ADRESSES DE LA PREMIERE ARETES
C           LA IEME FACE DANS GEO5
            NUMFAC(NBFF) = IARET
            DO 20 J = 1 , 3
   20       XG(J) = 0.
            DO 23 J = 1 , NUMLOC
               NARET = ABS(GEO4(IARET + J))
               I1 = ABS(GEO5(1,NARET))
               I2 = ABS(GEO5(2,NARET))
               DO 21 K = 1 ,3
   21          XG1(K) =  (GEO6(K,I1) + GEO6(K,I2))/2
               DO 22 K = 1 ,3
   22          XG(K) = XG(K) + XG1(K)
   23       CONTINUE
            DIST(NBFF) = 0.
            DO 24 K = 1 ,3
               XG(K) = XG(K) / NUMLOC
               DIST(NBFF) = DIST(NBFF) + (XG(K) - OBSS(K)) ** 2
   24       CONTINUE
            IPOIN = IPOIN + NUMLOC + 3
   25    CONTINUE
C        ---   TRI DES ARETES SUIVANT LA DISTANCE A L'OBSERVATEUR   ---
         CALL TRIRE1(DIST,NUMFAC,NBFF)
         END
