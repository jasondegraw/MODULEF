      SUBROUTINE QUEXCO
C
C***********************************************************************
C     BUT : QUESTIONS E EXPLICAS DE EUXENE(MATELE).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1990                :
C-----------------------------------------------------------------------
C
      CHARACTER       EXPLIC(20)*660,QUESTI(20)*132
      COMMON /PARLAR/ QUESTI,EXPLIC
C
      QUESTI( 1) = '(''  NOM DEL FICHIER POBA ?'')'
*
      QUESTI(11) = '(''  NOM DU FICHIER POBA ?'')'
C
      EXPLIC( 1) = '(''  PER TRABALHAR SOTA L''''IPOTESI DE SIMETRIA DE 
     .REVOLUCION,''/''  ES NECESSARI LO FICHIER DE LOS POLINOMES DE BASA
     .QUE SONAM POBA.'')'
*
      EXPLIC(11) = '(''  POUR TRAVAILLER SOUS L''''HYPOTHESE DE SYMETRIE
     . DE REVOLUTION,''/''  LE FICHIER DES POLYNOMES DE BASE, QU''''ON A
     .PPELLE POBA, EST NECESSAIRE.'')'
C
      END
