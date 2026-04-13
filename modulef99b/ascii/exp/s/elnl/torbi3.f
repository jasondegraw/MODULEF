      SUBROUTINE TORBI3(NOP,CS1,CS2,CS3,DQ,BEQN)
C *********************************************************************
C                  SOUS-PROGRAMME TORBI3
C                  ---------------------
C *********************************************************************
C   BUT : CALCUL ET ASSAMBLAGE DES SECONDS MEMBRES VARIABLES.
C         ELEMENT TRIA2P1D.CE SOUS-PROGRAMME EST APPELLE
C         PAR LE MODULE TORBIN
C *********************************************************************
C   PROGRAMMEUR : RODRIGUEZ IGLESIAS ,CARMEN
C   -----------   UNIV.SANTIAGO DE COMPOSTELA.ESPAGNE
C                 MARS 1983
C *********************************************************************
C   PARAMETRES :
C   ----------
C   NOP                 : TABLEAU DES NUMEROS DES NOEUDS
C                         DE L'ELEMENT
C   CS1,CS2,CS3         : COORDONNEES DES SOMMETS 1,2,3
C   DQ                  : VECTEUR Q CONCERNE
C   BEQN                : TABLEAU DES SECONDS MEMBRES
C *********************************************************************
      DIMENSION BEQN(*),NOP(*),CS1(*),CS2(*),CS3(*),DQ(*),XMAT(6)
      XMAT(1)=(CS2(2)-CS3(2))/2.
      XMAT(2)=(CS3(2)-CS1(2))/2.
      XMAT(3)=(CS1(2)-CS2(2))/2.
      XMAT(4)=(CS3(1)-CS2(1))/2.
      XMAT(5)=(CS1(1)-CS3(1))/2.
      XMAT(6)=(CS2(1)-CS1(1))/2.
      DO 1 K=1,3
      II=NOP(K)
      BEQN(II)=BEQN(II)+DQ(1)*XMAT(K)+DQ(2)*XMAT(K+3)
    1 CONTINUE
      END
