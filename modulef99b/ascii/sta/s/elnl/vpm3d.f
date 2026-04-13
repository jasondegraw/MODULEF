      SUBROUTINE VPM3D(A,C3INV,PI3,EPS,DLAM,VPROP)
C *******************************************************************
C     BUT : CALCULER LES VALEURS PROPRES ET LES VECTEURS
C     ---   PROPRES D UNE MATRICE SYMETRIQUE
C -------------------------------------------------------------------
C     ENTREES : A(*)  = DEMI MATRICE INFERIEURE RANGEE LIGNE PAR
C                       LIGNE
C               C3INV  = 1./3.
C               PI3    =  PI/3
C               EPS    =  PRECISION DU CALCUL
C     SORTIES : DLAM(3) VALEURS PROPRES
C                       RANGEES PAR ORDRE CROISSANT
C               VPROP(3,3) VPROP(I,J) = I COMPOSANTE
C                           DU JIEME VECTEUR PROPRE
C -------------------------------------------------------------------
C        ON UTILISE UNE METHODE DIRECTE AVEC TRIDIAGONALISATION
C        SI 3 = 3 ET SI NECESSAIRE
C -------------------------------------------------------------------
      DOUBLE PRECISION A,C3INV,PI3,EPS,DLAM,VPROP,
     +                 B1,B2,B3,C1,C2,V2,V3,AN
      DIMENSION A(*),VPROP(3,3),DLAM(3)
C
C C          2.1 TRIDAGONALISATION
C
           IF(ABS(A(4)).GT.EPS) THEN
                CALL TRIDIA(A,B1,B2,B3,C1,C2,V2,V3,AN)
           ELSE
                B1 = A(1)
                B2 = A(3)
                B3 = A(6)
                C1 = A(2)
                C2 = A(5)
           END IF
C
C                 2.2 CALCUL DE VP
           CALL VP3TRI(B1,B2,B3,C1,C2,C3INV,PI3,DLAM,VPROP,EPS)
C
C                 2.3 RECTIFICATION DES VECTEURS PROPRES SI
C                      TRIDIAGONALISATION
           IF(ABS(A(4)).GT.EPS) THEN
                DO 1 J = 1,3
                     C1 = VPROP(2,J)
                     C2 = VPROP(3,J)
                     B1 = AN*(V2*C1+V3*C2)
                     VPROP(2,J) = C1-B1*V2
                     VPROP(3,J) = C2-B1*V3
    1           CONTINUE
           END IF
      END
