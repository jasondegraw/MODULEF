      SUBROUTINE FLUBIN(V,PDLAM,OMEGA,DCPLAS)
C *********************************************************************
C                  SOUS-PROGRAMME FLUBIN
C                  ---------------------
C *********************************************************************
C   BUT : MISE AU JOUR DU MULTIPLICATEUR DE LAGRANGE POUR
C         LE PROBLEME DU FLUIDE DE BINGHAM
C *********************************************************************
C   PROGRAMMEUR : RODRIGUEZ IGLESIAS ,CARMEN
C   -----------   UNIV.SANTIAGO DE COMPOSTELA.ESPAGNE
C                 MARS 1983
C *********************************************************************
C   PARAMETRES D'APPEL :
C   ------------------
C   V                   : DERNIERES GRADIENTS DES VITESSES CALCULEES
C                         POUR LE PROBLEME DU FLUIDE DE BINGHAM
C   PDLAM,OMEGA         : PARAMETRES DE L'ALGORITHME ITERATIF
C   DCPLAS              : CONSTANTE INTERVENANT DANS LE CRITERE
C                         DE PLASTICITE
C *********************************************************************
      DIMENSION V(*)
      ALFA=1.-PDLAM*OMEGA
      XNOR=(V(1)**2.+V(2)**2.)**0.5/PDLAM
      IF(XNOR-DCPLAS+0.01*DCPLAS) 1,1,2
    1 V(1)=V(1)/PDLAM
      V(2)=V(2)/PDLAM
      GO TO 3
    2 V(1)=((V(1)/PDLAM)*DCPLAS/XNOR-OMEGA*V(1))/ALFA
      V(2)=((V(2)/PDLAM)*DCPLAS/XNOR-OMEGA*V(2))/ALFA
    3 RETURN
      END
