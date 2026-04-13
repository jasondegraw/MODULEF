      SUBROUTINE TANOV6 (IVEC,IN)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C                      *****************
C                      * S. P.  TANOV6 *
C                      *****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C IMPRIMER LA LISTE DES VOISINS DU NOEUD NO IN
C
C PARAMETRES D'ENTREE :
C ---------------------
C IVEC: TABLEAU CONTENANT CETTE LISTE
C IN: NO DU NOEUD
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION IVEC(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    3 FORMAT(1X,'NO DU NOEUD:',I6,2X,'N EST PAS SUR LA FRONTIERE',
     +       2X,'NB DE VOISINS:',I3,/,1X,'VOISINS:')
    4 FORMAT(1X,'NO DU NOEUD:',I6,2X,'EST SUR LA FRONTIERE',
     +       2X,'NB DE VOISINS:',I3,/,1X,'VOISINS:')
    6 FORMAT (1X,19(I6,1X),3X)
      IF (IVEC(1)) 1,1,2
    1 WRITE (IMPRIM,3) IN,IVEC(2)
      GOTO 5
    2 WRITE (IMPRIM,4) IN,IVEC(2)
    5 J=IVEC(2)+2
      WRITE (IMPRIM,6) (IVEC(I),I=3,J)
      END
