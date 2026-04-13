      SUBROUTINE INITBB(BB)
C    INITIALISE LE TABLEAU BB (13,12)  CONTENANT
C    LA MATRICE DES INTEGRALES MIXTES
C
      DOUBLE PRECISION BB(13, *),X
C
      DO 1 I=1,13
      DO 2 J=1,12
    2 BB(I,J)=0.D0
    1 CONTINUE
C
      X=1./120.
      BB(1,1)=2*X
      BB(1,3)=BB(1,1)
      BB(1,4)=BB(1,1)
      BB(1,6)=BB(1,1)
      BB(1,7)=BB(1,1)
      BB(1,9)=BB(1,1)
      DO 3 I=2,8,3
    3 BB(1,I)=-4*X
      DO 5 I=2,4
      J=(I-2)*3+1
      BB(I,J)=-3.*X
      BB(I,J+1)=2.*X
      BB(I,J+2)=X
    5 CONTINUE
      BB(2,8)=BB(2,2)
      BB(3,2)=BB(2,2)
      BB(4,5)=BB(2,8)
      BB(2,9)=-BB(2,2)
      BB(3,3)=-BB(2,2)
      BB(4,6)=-BB(2,2)
      BB(2,11)=-X
      BB(3,12)=-X
      BB(4,10)=-X
      BB(2,12)=X
      BB(3,10)=X
      BB(4,11)=X
      BB(5,1)=4*X
      BB(5,2)=BB(5,1)
      BB(5,3)=12.*X
      BB(5,7)=BB(5,3)
      BB(5,8)=BB(5,1)
      BB(5,9)=BB(5,1)
      BB(7,1)=BB(5,3)
      BB(7,6)=BB(5,3)
      DO 6 I=2,5
    6 BB(7,I)=BB(5,1)
      BB(9,4)=BB(5,3)
      BB(9,9)=BB(5,3)
      DO 7 I=5,8
    7 BB(9,I)=BB(5,1)
      BB(6,1)=-4*X
      BB(6,11)=BB(6,1)
      BB(8,4)=BB(6,1)
      BB(8,12)=BB(6,1)
      BB(10,7)=BB(6,1)
      BB(10,10)=BB(6,1)
      BB(6,2)=12.*X
      BB(6,10)=BB(6,2)
      BB(8,5)=BB(6,2)
      BB(8,11)=BB(6,2)
      BB(10,8)=BB(6,2)
      BB(10,12)=BB(6,2)
      BB(6,3)=BB(6,2)
      BB(6,12)=BB(6,3)
      BB(8,6)=BB(6,3)
      BB(8,10)=BB(6,3)
      BB(10,9)=BB(6,3)
      BB(10,11)=BB(6,3)
      BB(11,7)=9*X
      BB(11,9)=-BB(11,7)
      BB(11,10)=BB(11,7)
      BB(11,11)=-BB(11,7)
      BB(12,1)=BB(11,7)
      BB(12,3)=-BB(11,7)
      BB(12,11)=BB(11,7)
      BB(12,12)=-BB(11,7)
      BB(13,4)=BB(11,7)
      BB(13,6)=-BB(11,7)
      BB(13,10)=-BB(11,7)
      BB(13,12)=BB(11,7)
      END
