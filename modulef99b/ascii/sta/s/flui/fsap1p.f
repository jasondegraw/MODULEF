      SUBROUTINE FSAP1P (B,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        FSAP1P
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     LE SP FSAP1P CALCULE LES SECONDS MEMBRES ELEMENTAIRES DU PROBLEME
C     I EN PSI.
C
C PE : B: TAB. DE DIM. 3 CONTENANT LA VAL. DE OMEGA AUX NOEUDS
C ----
C PS : BE : TAB. DE DIM (1,3), CONTIENT LE SECOND MEMBRE EL.
C ----
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION B(*),BE(1,*),AUX(3,3)
      COMMON /COEL00/ R21,Z21,R31,Z31,R32,Z32,S1M,S2M,S3M,
     +                DELTA,S1M3,S2M3,S3M3,SGN
C
C
      A=-ABS(DELTA)/12.
      AUX(1,1)=S1M+S3M
      AUX(1,2)=S1M
      AUX(2,1)=AUX(1,2)
      AUX(1,3)=S3M
      AUX(3,1)=AUX(1,3)
      AUX(2,2)=S1M+S2M
      AUX(2,3)=S2M
      AUX(3,2)=AUX(2,3)
      AUX(3,3)=S2M+S3M
C
      DO 1 I=1,3
      BE(1,I)=0.
      DO 2 J=1,3
    2 BE(1,I)=BE(1,I)+AUX(I,J)*B(J)
    1 BE(1,I)=BE(1,I)*A
C
C     FIN DU SP FSAP1P
      END
