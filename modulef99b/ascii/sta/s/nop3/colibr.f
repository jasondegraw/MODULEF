      SUBROUTINE COLIBR (M,NFNOPO,NINOPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MAILLAGE 2-D ET 3-D PAR APPEL DE COLIB2 ( DONNEES PAR CARTES )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M      : LE SUPER TABLEAU
C  NF(NI)NOPO : NUMERO DU FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  F.PISTRE  INRIA  MARS 82
C  ...................................................................
      DIMENSION M(*)
      CALL COLIB0(M,M,NFNOPO,NINOPO)
      END
