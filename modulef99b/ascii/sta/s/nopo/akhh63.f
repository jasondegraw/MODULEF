      SUBROUTINE AKHH63(I,J,N,MAT1,MAT2,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DOIT PERMUTER DEUX ELEMENTS DU TABLEAU A TRIER .
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER MAT1,MAT2,I,J,L,N
      DIMENSION A(*),MAT1(*),MAT2(*)
      V=A(I)
      A(I)=A(J)
      A(J)=V
      MAT2(MAT1(I))=J
      MAT2(MAT1(J))=I
      L=MAT1(I)
      MAT1(I)=MAT1(J)
      MAT1(J)=L
      END
