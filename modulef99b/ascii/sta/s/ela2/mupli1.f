      SUBROUTINE MUPLI1(U,V,W)
C **************************************************
C             SOUS PROGRAMME MUPLI1
C **************************************************
C   BUT:CALCUL DE LA VALEUR W DE L INTEGRALE SUR
C       (0,1) DU PRODUIT D UN POLYNOME DONT LES COEFFICIENTS
C       SUIVANT LA BASE,
C                         S,1
C       SONT STOCKES DANS LE TABLEAU U,PAR UN POLYNOME DONT
C       LES COEFFICIENTS SUIVANT LA BASE,
C                S*(S-1)*(1-2S),S*S,S,1
C       SONT STOCKES DANS LE TABLEAU V
C **************************************************
C   PROGRAMMEUR:HERMELINE
C **************************************************
      DOUBLE PRECISION U,V,W,Z
      DIMENSION U(*)
      DIMENSION V(*)
      DIMENSION Z(4)
      Z(1)=U(1)*V(1)
      Z(2)=U(1)*V(2)+U(2)*V(1)
      Z(3)=U(1)*V(3)+U(2)*V(2)
      Z(4)=U(2)*V(3)
      W=Z(1)/4+Z(2)/3+Z(3)/2+Z(4)
      END
