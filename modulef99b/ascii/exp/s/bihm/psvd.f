      SUBROUTINE  PSVD(U,V,NDCC,N,PROD)
C ********************************
C *                              *
C *           UTILITAIRE  PSVD   *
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
      DOUBLE PRECISION  U,V,PROD
      DIMENSION  PROD(*) ,U(NDCC,*),V(NDCC,*)
C
      DO 1 K=1,NDCC
         PROD(K)=0.D0
         DO 2 I=1,N
         PROD(K)=PROD(K)+U(K,I)*V(K,I)
    2    CONTINUE
    1 CONTINUE
      END
