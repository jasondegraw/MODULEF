      SUBROUTINE  PSVR(U,V,NDCC,N,PROD)
C ********************************
C *                              *
C *           UTILITAIRE  PSVR   *
C *           ------------       *
C ********************************
C *                              *
C
C ......................................................................
C BUT:
C ---
C     CALCULER LE PRODUIT SCALAIRE DE NDCC VECTEURS U ET V DE DIM N
C ----------------------------------------------------------------------
C
C
      DOUBLE PRECISION  S
      DIMENSION  PROD(*) ,U(NDCC,*),V(NDCC,*)
C
      DO 1 K=1,NDCC
         S=0.D0
         DO 2 I=1,N
         S=S+U(K,I)*V(K,I)
    2    CONTINUE
           PROD(K)=S
    1 CONTINUE
      END
