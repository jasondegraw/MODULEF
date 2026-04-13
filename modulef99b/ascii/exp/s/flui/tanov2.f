      SUBROUTINE TANOV2 (NOE,MAXABS,IDMAX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C                 *****************
C                 * S. P.  TANOV2 *
C                 *****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C CALCULER ET METTRE  DANS LE COMMUN /TABCOM/ :
C - LE NB DE TABLEAUX NECESSAIRES POUR STOCKER LE TABLEAU ITAB
C - LE NB DE COLONNES DE ITAB A STOCKER DS UNE LIGNE D'UN TAB. ASSOCIE
C - LE NB ENTIER UTILISE POUR LA CONCATENATION
C - LE NB TOTAL DE TABLEAUX ASSOCIES A LA SDS MAIL
C
C PARAMETRES D'ENTREE :
C ---------------------
C NOE: NB DE NOEUDS DU MAILLAGE
C MAXABS: MAX DE LA VALEUR ABSOLUE D'UN NB ENTIER ACCEPTE PAR LA MACHINE
C IDMAX: NB MAX DE COLONNES PLEINES DU TAB. ITAB
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      COMMON/TABCOM/NBTAB,NBCOL,NENT,NTAM
C
      NENT=1+INT(ALOG(FLOAT(NOE+1))/ALOG(2.))
      NENT=2**NENT
      NBCOL=INT(ALOG(FLOAT(MAXABS))/ALOG(FLOAT(NENT)))
      N=(IDMAX-1)/NBCOL
      IF (N) 4,4,1
    1 A=FLOAT(IDMAX-1)/FLOAT(NBCOL)
      IF (A-N) 2,2,3
    2 NBTAB=N
      GOTO 5
    3 NBTAB=N+1
      GOTO 5
    4 NBTAB=1
      NBCOL=IDMAX-1
    5 RETURN
      END
