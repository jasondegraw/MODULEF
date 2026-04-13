       SUBROUTINE IMATR1(NP,NTY,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRIMER LES NP COLONNES  DE LA MATRICE A TRIANGULAIRE DE TYPE
C  --- NTY . TRAITEMENT PAR D.L.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. FORGES LAN189 PARIS JANVIER 1978
C  .....................................................................
      DIMENSION A(*)
      CHARACTER*7 NAME(2)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    3 FORMAT(/1X,9('-'),A7,I7,2X,57('-'))
    2 FORMAT(/1X,79('-')/)
      ILANG = IINFO('LANGUE')
      NAME(1) = ' D.L   '
      NAME(2) = ' D.O.F.'
      K  = 0
      K1 = 1
      DO 1 I=1,NP
         K2 = K + I
         WRITE (IMPRIM,3) NAME(ILANG+1),I
         CALL IMPRIA('    ',NTY,K1,K2,A,A,A,A)
         K1 = K2 + 1
         K  = K2
    1 CONTINUE
      WRITE (IMPRIM,2)
      END
