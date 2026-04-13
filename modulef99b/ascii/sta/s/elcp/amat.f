      SUBROUTINE AMAT(A,ENU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DES PRODUITS SCALAIRES A(U,V) POUR
C        L'ELEMENT ASHE H31D
C  PARAMETRES D'ENTREE
C     ENU : COEFFICIENT DE POISSON
C  PARAMETRES RESULTATS
C     A   : TABLEAU RESULTATS. SEULE LA PARTIE TRIANGULAIRE SUPERIEURE
C           DE HAUT EN BAS EST STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: D.MARINI, LAN-CNR,PAVIA ET IRIA,JANVIER 80
C ....................................................................
      DOUBLE PRECISION A,ENU,ENU1,ENU2,ENU3,A1,A2,A3,
     +A4
      DIMENSION A( *)
      ENU1=(1.-ENU)*2.
      ENU2=1.-ENU*ENU
      ENU3=ENU/ENU2
      DO 1 I=1,45
    1 A(I)=0.
      A(1)=9.
      A(2)=-3.
      A(3)=9.
      A(4)=-3.
      A(5)=-3.
      A(6)=9.
      DO 2 I=1,6
    2 A(I)=A(I)/ENU2
      A(10)=9.
      A(14)=-3.
      A(15)=9.
      A(19)=-3.
      A(20)=-3.
      A(21)=9.
      DO 3 I=10,21
    3 A(I)=A(I)/ENU1
      A1=-9.*ENU3
      A2=3.*ENU3
      A3=-3./ENU2
      A4=-3.*A3
      A(22)=A1
      A(23)=A2
      A(24)=A2
      A(28)=A4
      A(29)=A2
      A(30)=A1
      A(31)=A2
      A(35)=A3
      A(36)=A4
      A(37)=A2
      A(38)=A2
      A(39)=A1
      A(43)=A3
      A(44)=A3
      A(45)=A4
      END
