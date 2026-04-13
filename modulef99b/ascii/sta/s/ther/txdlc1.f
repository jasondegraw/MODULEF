      SUBROUTINE TXDLC1(X,Y,U)
C***********************************************************************
C BUT : CALCUL DE DIFFERENTES QUANTITES UTILES POUR LES SOUS-PROGRAMMES
C ---   DE L' ELEMENT P1 DLC1 .
C PARAMETRES D' ENTREE : X,Y : COORDONNES DES POINTS DE L' ELEMENT (SOMM
C --------------------   U(3,2) : COMPOSANTES DE LA VITESSES AUX SOMMETS
C***********************************************************************
C PROGRAMMEUR : T.DUMONT . LAN LYON 1 . OCT. 1990
C***********************************************************************
      PARAMETER (UN12=1.0/12.0)
      PARAMETER (UN24=1.0/24.0)
*   ---LE PARAMETRE UPW FIXE LE TAUX DE DIFFUSION DANS LA DIRECTION
*      DU COURANT .
      PARAMETER (UPW=1.0)
      DIMENSION X(3),Y(3),U(2,3)
      DIMENSION AMREF(3,3)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     $          AM(3,3),DW(3,2),HMAX,G(3,3),RESTE(988)
      DATA AMREF/UN12,3*UN24,UN12,3*UN24,UN12/
C
      X21 = X(2)-X(1)
      Y21 = Y(2)-Y(1)
      X31 = X(3)-X(1)
      Y31 = Y(3)-Y(1)
      X32 = X(3)-X(2)
      Y32 = Y(3)-Y(2)
      DELTA = X21*Y31 - X31*Y21
C----MATRICE DE MASSE SUR LE TRIANGLE COURANT :
      CALL SCOPY(9,AMREF,1,AM,1)
      CALL SSCAL(9,DELTA,AM,1)
*----LONGUEUR DU PLUS GRAND COTE :
      HMAX=UPW*SQRT(
     $     MAX( X21**2+Y21**2,X31**2+Y31**2,X32**2+Y32**2 )        )
*----DERIVEES DES FONCTIONS DE FORME DANS LE TRIANGLE COURANT :
      DW(1,1)=(Y21-Y31)/DELTA
      DW(1,2)=(X31-X21)/DELTA
      DW(2,1)=Y31/DELTA
      DW(2,2)=-X31/DELTA
      DW(3,1)=-Y21/DELTA
      DW(3,2)=X21/DELTA
*----MATRICE UTILE POUR LA MASSE ET LA RAIDEUR :
      CALL AZEROR(3,3,1,G)
      DO 10 K=1,3
         DO 20 J=1,3
             DO 30 I=1,3
                G(I,J)=G(I,J)+ AM(I,J)*(DW(K,1)*U(1,K)+DW(K,2)*U(2,K))
     $                       + AM(K,I)*(DW(J,1)*U(1,K)+DW(J,2)*U(2,K))
30           CONTINUE
20       CONTINUE
10    CONTINUE
*
      INDICS=1
*
      END
