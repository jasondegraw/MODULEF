      SUBROUTINE REORLD(VP,V,N,NC1,NC,NP,W,S)
C **********************************************************************
C                            REORLD
C **********************************************************************
C BUT : ORTHONORMALISATION DE V PAR RAPPORT AUX VECTEURS
C ---  (NC1+1) A(NC1+NC) DE VP
C VP  : VECTEUR ORTHONORMALISES DE DIMENSION N
C V   : VECTEUR A ORTHONORMALISER
C N   : DIMENSION  D UN VECTEUR
C NC1,NC : ON ORTHONORMALISE V A PARTIR DES VECTEURS NC1+1 A NC1+NC
C NP  : NBRE DE VECTEUR ORTHONORMALISES
C W   : VECTEUR AUXILIAIRE DE DIMENSION N
C S   : NORME DE V
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      DOUBLE PRECISION S,V,W,VP
      DIMENSION VP(N,*),V(*),W(*)
      DO 7 L=1,N
    7 W(L)=V(L)
      IF (NC.EQ.0) GOTO 1
      NP1=NC1+1
      NP2=NC1+NC
      DO 2 I=NP1,NP2
      S=0.D0
       DO 3 L=1,N
        S=S+VP(L,I)*V(L)
    3 CONTINUE
      DO 4 L=1,N
       W(L)=W(L)-S*VP(L,I)
    4  CONTINUE
    2 CONTINUE
    1 S=0.D0
      DO 5 L=1,N
      S=S+W(L)*W(L)
    5 CONTINUE
      S=DSQRT(S)
      DO 6 L=1,N
      V(L)=W(L)/S
    6 CONTINUE
      END
