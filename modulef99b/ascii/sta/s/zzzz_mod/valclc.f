      COMPLEX FUNCTION VALCLC(I,X,Y,Z)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  :  DESCRIPTION  DES CONDITIONS AUX LIMITES   BLOQUEES
C  ...................................................................
C   PARAMETRES D'ENTREE
C   -------------------
C    I       : NUMERO DE LA LIGNE DU TABLEAU NOFR DECRIVANT LE TRIPLET 
C    X, Y, Z : COORDONNEES DU NOEUD  
C
C   PARAMETRES DE SORTIE
C   --------------------
C    VALCLR  : VALEUR DE BLOCAGE
C ...................................................................
      INTEGER I
      REAL X, Y, Z 
  100 FORMAT(' ** ERREUR VALCLD: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      VALCLC=CMPLX(0.D0,0.D0)
      END
