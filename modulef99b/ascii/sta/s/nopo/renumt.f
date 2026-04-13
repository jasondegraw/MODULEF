      SUBROUTINE RENUMT(M,NOCODE,MNOUVO,NF1,NI1,NF2,NI2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RENUMEROTER LES NOEUDS ET LES ELEMENTS D'UNE S.D. NOPO
C  ---   A PARTIR D'UN TABLEAU DE CORRESPONDANCE.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C   M      : SUPER-TABLEAU
C   NOCODE : 0 RENUMEROTATION DES NOEUDS SEULEMENT
C            1 RENUMEROTATION DES NOEUDS ET DES ELEMENTS
C              (SI MNOUVO(1) = 0, REN. DES ELEMENTS SEULEMENT)
C   MNOUVO : TABLEAU DE CORRESPONDANCE TEL QUE MNOUVO(I)
C            = NOUVEAU NUMERO DU NOEUD DONT L'ANCIEN NUMERO ETAIT I
C            SI MNOUVO(1) = 0, LE S.P. SE COMPORTE LOGIQUEMENT
C            COMME SI ON AVAIT MNOUVO(I) = I POUR I = 1, ..., NBNOEU
C   NF(NI)1(2) : NUMERO DE FICHIER ET NIVEAU DES S.D.E (S) NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PATRICK LAUG ; INRIA
C  ....................................................................
      DIMENSION M(*),MNOUVO(*),MPTR(1),MVOIS(1)
      MPTR(1) = 0
      MVOIS(1) = 0
      CALL RENUM1(M,NOCODE,MPTR,MVOIS,MNOUVO,NF1,NI1,NF2,NI2)
      END
