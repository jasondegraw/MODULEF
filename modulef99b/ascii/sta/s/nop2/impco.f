      SUBROUTINE IMPCO(COORD,NS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  UTILITAIRE IMPCO
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   IMPRESSION DU TABLEAU COORD DE NS SOMMETS
C  ---
C ....................................................................
      DIMENSION COORD(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/,' COORDONNEES DES SOMMETS :')
  200 FORMAT(/,1X,78('-'),/,2(' | SOMMET |      X       |      Y      ')
     +,/,1X,78('-'))
  201 FORMAT(3(' | ',I6,' | ',G12.5,' | ',G12.5))
C
      WRITE (IMPRIM,100)
      WRITE (IMPRIM,200)
      I3=2*NS-2
         DO 1 I1=1,I3,4
         I2=(I1+1)/2
         I4=I2+1
         I6=I1+1
         WRITE (IMPRIM,201) I2,COORD(I1),COORD(I6),I4,(COORD(I1+I5),
     +   I5=2,3)
    1    CONTINUE
      IF(I4.NE.NS) WRITE (IMPRIM,201) NS,COORD(2*NS-1),COORD(2*NS)
      WRITE (IMPRIM,200)
      END
