      SUBROUTINE P3AXE3(POINT,AXE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  FORMER LES AXES ORTHONORMES A PARTIR DES 3 POINTS
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :  POINT(I,J) : COORDONNEE I DU POINT J
C  --
C  OUT : AXE(I,J) : COORDONNEE I DE L'AXE J
C  ---   AXE(.1) = P1 P2 / NORME (P1 P2)
C        AXE(.3) = AXE(.1) PRODUIT VECT P1 P3 / NORME (P1 P3)
C        AXE(.2) = AXE(.3) PRODUIT VECT AXE(.1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. PERRONNET PL. GEORGE INRIA 1986
C  ...................................................................
      DIMENSION POINT(3,3),AXE(3,3)
  100 FORMAT(' %% ERREUR P3AXE3 : VECTEUR NUL ')
      IMPRIM = IINFO('I')
C     ---   AXE(.1) :
      DO 1 I=1,3
         AXE(I,1) = POINT(I,2) - POINT(I,1)
         AXE(I,2) = POINT(I,3) - POINT(I,1)
    1 CONTINUE
      S = AXE(1,1)*AXE(1,1) + AXE(2,1)*AXE(2,1) + AXE(3,1)*AXE(3,1)
      IF ( S .GT. 0. ) THEN
         DO 2 I=1,3
            AXE(I,1) = AXE(I,1) / SQRT(S)
    2    CONTINUE
      ELSE
         WRITE (IMPRIM,100)
         CALL ARRET(100)
      END IF
      S = AXE(1,2)*AXE(1,2) + AXE(2,2)*AXE(2,2) + AXE(3,2)*AXE(3,2)
      IF ( S .GT. 0. ) THEN
         DO 3 I=1,3
            AXE(I,2) = AXE(I,2) / SQRT(S)
    3    CONTINUE
      ELSE
         WRITE (IMPRIM,100)
         CALL ARRET(200)
      END IF
C     ---   AXE(.3) :
      CALL PROVEC(AXE(1,1),AXE(1,2),AXE(1,3))
      S = AXE(1,3)*AXE(1,3) + AXE(2,3)*AXE(2,3) + AXE(3,3)*AXE(3,3)
      IF ( S .GT. 0. ) THEN
         DO 4 I=1,3
            AXE(I,3) = AXE(I,3) / SQRT(S)
    4    CONTINUE
      ELSE
         WRITE (IMPRIM,100)
         CALL ARRET(300)
      END IF
C     ---   AXE(.2) :
      CALL PROVEC(AXE(1,3),AXE(1,1),AXE(1,2))
      END
