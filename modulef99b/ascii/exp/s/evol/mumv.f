      SUBROUTINE MUMV(A,B,L,M,V)
C **************************************************
C      SOUS-PROGRAMME MUMV
C **************************************************
C    BUT:MULTIPLICATION D UNE MATRICE A D ORDRE L*M
C        PAR UN VECTEUR B
C        LE RESULTAT EDT DONNE DANS V
C **************************************************
C   PROGRAMMEUR:HERMELINE
C **************************************************
      DIMENSION A(L,*),B(*),V(*)
      DO 1 I=1,L
      V(I)=0
      DO 3 K=1,M
    3 V(I)=V(I)+A(I,K)*B(K)
    1 CONTINUE
      END
