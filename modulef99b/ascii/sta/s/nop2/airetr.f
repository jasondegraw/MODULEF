      SUBROUTINE AIRETR(NS1,NS2,NS3,NTRI,COOR,IER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP AIRETR :  CALCUL DE L'AIRE D'UN TRIANGLE
C  ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C   NS1,NS2,NS3 : NUMERO DES 3 SOMMETS DU TRIANGLE
C   NTRI        : NUMERO DE L'ELEMENT
C   COOR        : TABLEAU DES COORDONNEES
C  PARAMETRES DE RETOUR :
C  --------------------
C   IER         :  0 SI L'AIRE EST POSITIVE
C                  1 SINON
C  ...................................................................
      DIMENSION COOR(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/,' %% ERREUR AIRETR : ',/,
     +' LE TRIANGLE',I6,' , DE SOMMETS :',3I7,' N EST PAS NUMEROTE DANS
     +LE SENS DIRECT'/' RELANCER TRIGEO EN MODIFIANT LA POSITION DE CES
     +SOMMETS OU DE LEURS VOISINS')
      IER  = 2*NS1
      AIRE = COOR(IER-1)
      AIRE = ( COOR(2*NS2-1) - AIRE) * (COOR(2*NS3) - COOR(IER)) -
     +       ( COOR(2*NS3-1) - AIRE) * (COOR(2*NS2) - COOR(IER) )
      IER = 0
      IF ( AIRE .GT. 0 ) RETURN
      WRITE (IMPRIM,100) NTRI,NS1,NS2,NS3
      IER = 1
      END
