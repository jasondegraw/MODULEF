      SUBROUTINE INTE2(COORBA,POIDS,I)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: SCHEMA D'INTEGRATION NUMERIQUE.
C ----
C PARAMETRES D'ENTREE:
C --------------------
C    I     :NUMERO DU NOEUD D'INTEGRATION
C PARAMETRES DE SORTIE:
C ---------------------
C    COORBA :COORDONNEE BARYCENTRIQUE DU I-EME POINT D'INTEGRATION
C            NUMERIQUE
C    POIDS  :POIDS DU I-EME POINT D'INTEGRATION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: S.MEHREZ UNIV. DE NICE ET INRIA OCT. 1986
C ......................................................................
      DOUBLE PRECISION COORBA,POIDS,AL,EPSI(2)
      DATA AL/0.577350269189626/
      DATA EPSI/-1.D0,1.D0/
      COORBA=(EPSI(I)*AL+1.0)*0.5
      POIDS=0.5D0
      END
