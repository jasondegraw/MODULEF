      SUBROUTINE SOMD(Q,Q1,Q2,N)
C *****************************************************************
C     BUT       :SOMME DE DEUX POLYNOMES DE DEGRE N
C
C     PARAMETRES:
C       ENTREES :Q,POLYNOME
C               :Q1,POLYNOME
C               :N,DEGRE DES POLYNOMES
C       SORTIES :Q2=Q+Q1
C *****************************************************************
C     PROGRAMMEUR:J.N.RICHET      LAN189
C *****************************************************************
      DOUBLE PRECISION Q(N,N,N),Q1(N,N,N),Q2(N,N,N)
      DO 1 I=1,N
      DO 1 J=1,N
      DO 1 K=1,N
    1 Q2(I,J,K)=Q1(I,J,K)+Q(I,J,K)
      END
