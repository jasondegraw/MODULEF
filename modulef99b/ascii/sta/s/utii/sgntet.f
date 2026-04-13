      SUBROUTINE SGNTET(X,Y,Z,XX,YY,ZZ,XD,YD,ZD,SENS)
C *********************************************************************
C                       SP :SGNTET
C                       ---------
C *********************************************************************
C BUT :
C -----
C CALCUL DU SIGNE DE CHAQUE FACE D UN TETRAEDRE
C *********************************************************************
C PARAMETRES D ENTREE:
C --------------------
C X : TABLEAU DES ABSCISSES DES POINTS DE L ELEMENT
C Y : TABLEAU DES ORDONNEES DES POINTS DE L ELEMENT
C Z : TABLEAU DES COTES DES POINTS DE L ELEMENT
C              -----------------------
C PARAMETRE DE SORTIE :
C ---------------------
C SENS : TABLEAU DU SENS DES FACES
C *******************************************************************
C PROGRAMMEUR:DUPUY J M,LAB: LAN189,PARIS,JANVIER 1981
C *********************************************************************
C ......................................................................
C .....................................................................
      DIMENSION X(*),Y(*),Z(*),XX(*),YY(*),ZZ(*),XD(*),YD(*),ZD(*),
     +SENS(*)
C
      XX(1)=X(2)-X(1)
      YY(1)=Y(2)-Y(1)
      ZZ(1)=Z(2)-Z(1)
      XX(2)=X(3)-X(1)
      YY(2)=Y(3)-Y(1)
      ZZ(2)=Z(3)-Z(1)
      XX(3)=X(4)-X(1)
      YY(3)=Y(4)-Y(1)
      ZZ(3)=Z(4)-Z(1)
      XX(4)=X(3)-X(2)
      YY(4)=Y(3)-Y(2)
      ZZ(4)=Z(3)-Z(2)
      XX(5)=X(4)-X(2)
      YY(5)=Y(4)-Y(2)
      ZZ(5)=Z(4)-Z(2)
C
      XD(1)=YY(2)*ZZ(1)-YY(1)*ZZ(2)
      YD(1)=ZZ(2)*XX(1)-ZZ(1)*XX(2)
      ZD(1)=XX(2)*YY(1)-XX(1)*YY(2)
      SENS(1)=ISIGNO(XD(1),YD(1),ZD(1))
C
      XD(2)=YY(3)*ZZ(2)-YY(2)*ZZ(3)
      YD(2)=ZZ(3)*XX(2)-ZZ(2)*XX(3)
      ZD(2)=XX(3)*YY(2)-XX(2)*YY(3)
      SENS(2)=ISIGNO(XD(2),YD(2),ZD(2))
C
      XD(3)=YY(1)*ZZ(3)-YY(3)*ZZ(1)
      YD(3)=ZZ(1)*XX(3)-ZZ(3)*XX(1)
      ZD(3)=XX(1)*YY(3)-XX(3)*YY(1)
      SENS(3)=ISIGNO(XD(3),YD(3),ZD(3))
C
      XD(4)=YY(4)*ZZ(5)-YY(5)*ZZ(4)
      YD(4)=ZZ(4)*XX(5)-ZZ(5)*XX(4)
      ZD(4)=XX(4)*YY(5)-XX(5)*YY(4)
      SENS(4)=ISIGNO(XD(4),YD(4),ZD(4))
C
      END
