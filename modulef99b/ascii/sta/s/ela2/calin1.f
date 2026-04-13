      SUBROUTINE CALIN1(U,V,W)
      DOUBLE PRECISION U(*),V(*),W
      W=(U(3)*V(3))/2.D0+(U(1)*V(2)+U(2)*V(1))/24.D0
     ++(U(1)*V(1)+U(2)*V(2))/12.D0+(U(3)*(V(1)+V(2))+V(3)*
     +(U(1)+U(2)))/6.D0
      END
