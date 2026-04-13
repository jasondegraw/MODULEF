      SUBROUTINE DPRDVC(V1,V2,V)
C     PRODUIT VECTORIEL       V=V1*V2
      DOUBLE PRECISION V1(3),V2(3),V(3)
C-----------------------------------------------------------------------
      V(1)=V1(2)*V2(3)-V2(2)*V1(3)
      V(2)=V1(3)*V2(1)-V2(3)*V1(1)
      V(3)=V1(1)*V2(2)-V2(1)*V1(2)
      END
