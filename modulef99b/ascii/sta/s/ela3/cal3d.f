      SUBROUTINE CAL3D(U,V,W)
C     CE SP CALCULE L'INTEGRALE SUR LE TETRAEDRE UNITE
C     D'UN POLYNOME DU 4-IEME DEGRE EN LES VARIABLES X,Y,Z
C    U,V: COEFFICIENTS DES POLYNOMES DU 2-IEME DEGRE
C   SUIVANT LA BASE :
C   X2,Y2,Z2,XY,XZ,YZ,X,Y,Z,1
C
C
      DOUBLE PRECISION U,V,W
      DIMENSION U(*),V(*)
      W=(U(1)*V(1)+U(2)*V(2)+U(3)*V(3))/210.
      W=W+(U(1)*V(2)+U(2)*V(1)+U(4)*V(4)+U(1)*V(3)+U(3)*V(1)
     ++U(5)*V(5)+U(2)*V(3)+U(3)*V(2)+U(6)*V(6))/1260.
      W=W+(U(1)*V(4)+U(4)*V(1)+U(1)*V(5)+U(5)*V(1)+U(2)*V(4)
     ++U(4)*V(2)+U(2)*V(6)+U(6)*V(2)+U(3)*V(5)
     ++U(5)*V(3)+U(3)*V(6)+U(6)*V(3))/840.
      W=W+(U(1)*V(6)+U(6)*V(1)+U(4)*V(5)+U(5)*V(4)
     ++U(2)*V(5)+U(5)*V(2)+U(4)*V(6)+U(6)*V(4)
     ++U(3)*V(4)+U(4)*V(3)+U(5)*V(6)+U(6)*V(5))/2520.
      W=W+(U(1)*V(7)+U(7)*V(1)+U(2)*V(8)+U(8)*V(2)
     ++U(3)*V(9)+U(9)*V(3))/120.
      W=W+(U(1)*V(8)+U(8)*V(1)+U(4)*V(7)+U(7)*V(4)+U(1)*V(9)
     ++U(9)*V(1)+U(7)*V(5)+U(5)*V(7)+U(2)*V(7)+U(7)*V(2)
     ++U(4)*V(8)+U(8)*V(4)+U(2)*V(9)+U(9)*V(2)+U(8)*V(6)
     ++U(6)*V(8)+U(3)*V(7)+U(7)*V(3)+U(5)*V(9)+U(9)*V(5)
     ++U(3)*V(8)+U(8)*V(3)+U(9)*V(6)+U(6)*V(9))/360.
      W=W+(U(4)*V(9)+U(9)*V(4)+U(5)*V(8)+U(8)*V(5)
     ++U(6)*V(7)+U(7)*V(6))/720.
      W=W+(U(1)*V(10)+U(10)*V(1)+U(7)*V(7)+U(2)*V(10)+U(10)*V(2)
     ++U(8)*V(8)+U(3)*V(10)+U(10)*V(3)+U(9)*V(9))/60.
      W=W+(U(4)*V(10)+U(10)*V(4)+U(7)*V(8)+U(8)*V(7)
     ++U(5)*V(10)+U(10)*V(5)+U(7)*V(9)+U(9)*V(7)
     ++U(6)*V(10)+U(10)*V(6)+U(8)*V(9)+U(9)*V(8))/120.
      W=W+(U(7)*V(10)+U(10)*V(7)+U(8)*V(10)+U(10)*V(8)
     ++U(9)*V(10)+U(10)*V(9))/24.+U(10)*V(10)/6.
      END
