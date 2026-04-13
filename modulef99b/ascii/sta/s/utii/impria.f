       SUBROUTINE IMPRIA(NOMTA,NTY,K1,K2,IA,AR,AD,AC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRIMER LES VALEURS K1 A K2 DU TABLEAU A SELON SON TYPE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1975
C  .....................................................................
      CHARACTER*4 NOMTA
       DOUBLE PRECISION AD
       COMPLEX AC
       DIMENSION AR(*),AD(*),AC(*),IA(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/,' CONTENU DU TABLEAU : ',A4,'  : ',/)
  101 FORMAT(6(I6,I12))
  102 FORMAT(6(I6,G14.7))
  103 FORMAT(6(I6,L1))
  104 FORMAT(6(I6,A4))
  105 FORMAT(6(I6,G14.7))
  106 FORMAT(3(I6,2G14.7))
C
      IF ( NOMTA .NE. '    ' ) THEN
         WRITE (IMPRIM,100) NOMTA
      END IF
      IF ( NTY .EQ. 1 ) THEN
C        ENTIER
         WRITE (IMPRIM,101) (L,IA(L),L=K1,K2)
      ELSE IF ( NTY .EQ. 2 ) THEN
C        REEL
         WRITE (IMPRIM,102) (L,AR(L),L=K1,K2)
      ELSE IF ( NTY .EQ. 3 ) THEN
C        LOGIQUE
         WRITE (IMPRIM,103) (L,IA(L),L=K1,K2)
      ELSE IF ( NTY .EQ. 4 ) THEN
C        CARACTERE
         WRITE (IMPRIM,104) (L,IA(L),L=K1,K2)
      ELSE IF ( NTY .EQ. 5 ) THEN
C        REEL DOUBLE PRECISION
         WRITE (IMPRIM,105) (L,AD(L),L=K1,K2)
      ELSE IF ( NTY .EQ. 6 ) THEN
C        COMPLEXE
         WRITE (IMPRIM,106) (L,AC(L),L=K1,K2)
      END IF
      END
