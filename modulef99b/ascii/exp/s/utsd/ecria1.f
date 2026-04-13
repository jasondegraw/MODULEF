      SUBROUTINE ECRIA1(NP1,NP2,NTY,MU,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRIMER LES NP COLONNES DE LA MATRICE PROFIL A DE TYPE NTY
C  ---   DE LA COLONNE NP1 A LA COLONNE NP2
C      MU TABLEAU POINTEUR SUR LES COEFFICIENTS DIAGONAUX DE A
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS SEPTEMBRE 1977
C  ...................................................................
      DIMENSION MU(*),A(*)
    6 FORMAT(/1X,9('-'),' D.L ---',I7,2X,45('-'))
    1 FORMAT(1X,71('-')/)
    3 FORMAT(1X,9('-'),' MATRICE DIAGONALE DU D.L. ',I10,' AU D.L.',I10,
     +2X,10('-'))
C
      IMPRIM = IINFO('IMPRIMANTE')
      K=MU(NP1)
      IF(MU(2).NE.1) GOTO 2
C     ------      MATRICE NON DIAGONALE      ------
         DO 4 I=NP1,NP2
            K1=K+1
            K2=K+MU(I+1)-MU(I)
            WRITE (IMPRIM,6) I
            CALL IMPRIA('    ',NTY,K1,K2,A,A,A,A)
            K=K2
    4    CONTINUE
         WRITE (IMPRIM,1)
         RETURN
C     ------      MATRICE DIAGONALE      ------
    2 WRITE (IMPRIM,3) NP1,NP2
         CALL IMPRIA('    ',NTY,NP1,NP2,A,A,A,A)
      END
