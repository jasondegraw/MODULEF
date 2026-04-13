       SUBROUTINE MUPOLD(R1,N1,R2,N2,R3,N3)
C *****************************************************************
C
C *****************************************************************
C     BUT       :MULTIPLICATION D UN POLYNOME R1 DE DEGRE N1
C                PAR UNPOLYNOME R2 DE DEGRE N2
C                LE POLYNOME PRODUIT R3 EST DE DEGRE N3=N1+N2-1
C     PARAMETRES:
C       ENTREES :R1,POLYNOME
C                N1,DEGRE DE R1
C                R2,POLYNOME
C                N2,DEGRE DE R2
C                N3=N1+N2-1,DEGRE DU POLYNOME PRODUIT
C       SORTIES :R3,POLYNOME PRODUIT
C *****************************************************************
C     PROGRAMMEUR:J.N.RICHET   LAN189  1979
C *****************************************************************
      DOUBLE PRECISION R1(N1,N1,N1),R2(N2,N2,N2),R3(N3,N3,N3),T
      DO 1 I=1,N3
      DO 1 J=1,N3
      DO 1 K=1,N3
    1 R3(I,J,K)=0D0
      DO 2 I3=1,N1
      DO 2 I2=1,N1
      DO 2 I1=1,N1
      T=R1(I1,I2,I3)
           DO 2 J3=1,N2
           DO 2 J2=1,N2
           DO 2 J1=1,N2
    2      R3(I1+J1-1,I2+J2-1,I3+J3-1)=
     +     R3(I1+J1-1,I2+J2-1,I3+J3-1)+T*R2(J1,J2,J3)
      END
