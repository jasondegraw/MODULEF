      SUBROUTINE INDZ(I1,I2,I3,I4,I5,I6,I7,I8,MU,IK,J)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP INDZ
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     CALCUL DU NUMERO DES SOMMETS DE L ELEMENT J
C PARAMETRES D ENTREE
C     MU -TABLEAU DES NUMERO DE SOMMETS  MU(IK,MT)
C     IK -NOMBRE DE SOMMETS DE LELEMENT
C     J -NUMERO DE L ELEMENT CONSIDERE
C PARAMETRES DE SORTIE
C     NUMERO DES NOEUDS I1,I2,I3,I4,I5,I6,I7,I8
C     4 PREMIERS,6PREMIERS OU TOUS SELON LE CAS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEUR: MARROCCO.A  IRIA.LABORIA     JAN 1978
C
C ......................................................................
      DIMENSION MU(IK,*)
      I1=MU(1,J)
      I2=MU(2,J)
      I3=MU(3,J)
      I4=MU(4,J)
      IF(IK.EQ.4) RETURN
      I5=MU(5,J)
      I6=MU(6,J)
      IF(IK.EQ.6) RETURN
      I7=MU(7,J)
      I8=MU(8,J)
      END
