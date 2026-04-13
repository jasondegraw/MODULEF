      SUBROUTINE EA06CD(A,VALUE,VECTOR,M,IA,IV,W)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               SP EA06CD
C               ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER LES VALEURS ET VECTEURS PROPRES DE LA MATRICE A
C ------SYMETRIQUE :VERSION DOUBLE PRECISION
C PARAMETRES D ENTREE
C -------------------
C A     :MATRICE SYMETRIQUE
C VALUE :TABLEAU DES VALEURS PROPRES
C VECTOR:TABLEAU DES VECTEURS PROPRES
C M     :ORDRE DE LA MATRICE A
C IA    :1 ERE DIMENSION DE A
C IV    :1 ERE DIMENSION DE VECTOR
C W     :TABLEAU DE TRAVAIL DE DIMENSION 5*M AU MOINS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C E CE SP EST ISSUE DE LA BIBLIOTHEQUE HARWELL OU IL SE NOMME EA06CD
C ......................................................................
C ###### 18/05/70 LAST LIBRARY UPDATE
      DOUBLE PRECISION A,VALUE,VECTOR,W,PP
      DIMENSIONA(IA,M),VALUE(M),VECTOR(IV,M),W(*)
      M1=M+1
      W(1)=A(1,1)
      IF(M-2)60,10,15
   10 W(2)=A(2,2)
      W(4)=A(2,1)
      GO TO 60
   15 CALLMC04BD(A,W,W(M1),M,IA,W(M+M1))
   60 CALLEA08CD(W,W(M1),VALUE,VECTOR,M,IV,W(M+M1))
      IF(M.LE.2)RETURN
      DO 56 L=1,M
      DO 56 II=3,M
      I=M-II+1
      IF(W(M1+I))57,56,57
   57 PP=0.0D0
      I1=I+1
      DO 58 K=I1,M
   58 PP=PP+A(I,K)*VECTOR(K,L)
      PP=PP/(A(I,I+1)*W(M1+I))
      DO 59 K=I1,M
   59 VECTOR(K,L)=VECTOR(K,L)+PP*A(I,K)
   56 CONTINUE
      END
