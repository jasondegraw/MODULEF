      SUBROUTINE CALDIS(GEO4,GEO5,GEO6,NBF,DIST,NUMFAC,OBSS,ROT)
C ======================================================================
C BUT : CALCUL DES DISTANCES DES FACETTES A L'OBSERVATEUR ET TRI DANS
C       L'ORDRE CROISSANT DES DISTANCES
C ======================================================================
C ENTREE :
C     GEO4,...,GEO6 : TABLEAUX DE LA SD GEOM
C    NBF : NOMBRE DE FACES
C    OBSS : POSITION DE L'OBSERVATEUR
C    ROT  : .TRUE. SI IL FAUT EXECUTER LE PRESENT SOUS PROGRAMME
C SORTIE :
C    NUMFAC : TABLEAU ORDONNE DE POINTEUR DANS GEO4 DE LA FACE
C    DIST   : TABLEAU CONTENANT LES DISTANCES
C    ROT    : .FALSE. A LA SORTIE
C
C REMARQUE : SI L'OBJET N'A PAS SUBIT DE ROTATION / OBSERVATEUR
C            ( ROT=.FALSE. ) IL N'EST PAS NECESSAIRE DE RECALCULER
C             LES DISTANCES
C
C ======================================================================
C PROGRAMMEURS : F.HECHT & A.GOLGOLAB INRIA AVRIL 1988
C ======================================================================
C
      INTEGER GEO4(*),GEO5(3,*),NUMFAC(*)
      REAL GEO6(3,*),DIST(*),OBSS(3),XG(3),XG1(3)
      LOGICAL ROT
C
C
      IF ( .NOT. ROT ) RETURN
C
      NBFF  = 0
      IPOIN = 1
      DO 25 I = 1 ,NBF
         NUMLOC = GEO4(IPOIN + 1)
         IF (NUMLOC .LE. 0) THEN
C           TRAITEMENT DES FACES FRONTIERES REMISE A JOUR DU POINTEUR
            IPOIN = IPOIN + ABS(NUMLOC) + 3
            GO TO 25
         END IF
C        CALCUL DE LA DISTANCE DU CENTRE DE GRAVITE A L'OBSERVATEUR
         NBFF = NBFF + 1
         IARET = IPOIN + 1
C        NUMFAC PERMET DE STOCKER LES ADRESSES DE LA PREMIERE ARETES
C        LA IEME FACE DANS GEO5
         NUMFAC(NBFF) = IARET
         DO 20 J = 1 , 3
            XG(J) = 0.
   20    CONTINUE
         DO 23 J = 1 , NUMLOC
            NARET = ABS(GEO4(IARET + J))
            I1 = ABS(GEO5(1,NARET))
            I2 = ABS(GEO5(2,NARET))
            DO 21 K = 1 ,3
               XG1(K) =  (GEO6(K,I1) + GEO6(K,I2))/2
   21       CONTINUE
            DO 22 K = 1 ,3
               XG(K) = XG(K) + XG1(K)
   22       CONTINUE
   23    CONTINUE
         DIST(NBFF) = 0.
         DO 24 K = 1 ,3
            XG(K) = XG(K) / NUMLOC
            DIST(NBFF) = DIST(NBFF) + (XG(K) - OBSS(K)) ** 2
   24    CONTINUE
         IPOIN = IPOIN + NUMLOC + 3
   25    CONTINUE
C        ---   TRI DES ARETES SUIVANT LA DISTANCE A L'OBSERVATEUR   ---
         IF (NBFF .EQ. 0) RETURN
         CALL TRIRE1(DIST,NUMFAC,NBFF)
C
      END
