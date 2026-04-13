      SUBROUTINE TORSEL(V,PDLAM,OMEGA,DCPLAS)
C *********************************************************************
C                  SOUS-PROGRAMME TORSEL
C *********************************************************************
C   BUT : MISE AU JOUR DU MULTIPLICATEUR DE LAGRANGE POUR
C         LE PROBLEME DE LA TORSION ELASTOPLASTIQUE
C *********************************************************************
C   PROGRAMMEUR : RODRIGUEZ IGLESIAS ,CARMEN
C   -----------   UNIV.SANTIAGO DE COMPOSTELA.ESPAGNE
C                 MARS 1983
C *********************************************************************
C   PARAMETRES D'APPEL :
C   ------------------
C   V                   :DERNIERES CONTRAINTES CALCULEES POUR LE
C                        PROBLEME DE LA TORSION ELASTOPLASTIQUE
C   PDLAM,OMEGA         :PARAMETRES DE L'ALGORITHME ITERATIF
C   DCPLAS              :CONSTANTE INTERVENANT DANS LE CRITERE
C                        DE PLASTICITE
C *********************************************************************
      DIMENSION V(*)
      ALFA=1.-PDLAM*OMEGA
      XNOR=(V(1)**2.+V(2)**2.)**0.5/ALFA
      IF(XNOR-DCPLAS+0.01*DCPLAS) 1,1,2
    1 V(1)=-OMEGA*V(1)/ALFA
      V(2)=-OMEGA*V(2)/ALFA
      GO TO 3
    2 V(1)=(V(1)-(V(1)/ALFA)*DCPLAS/XNOR)/PDLAM
      V(2)=(V(2)-(V(2)/ALFA)*DCPLAS/XNOR)/PDLAM
    3 RETURN
      END
