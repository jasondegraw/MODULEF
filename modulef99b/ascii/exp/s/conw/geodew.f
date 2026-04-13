      SUBROUTINE GEODEW(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :  PROGRAMME D'APPEL DE GEODET
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC
  100 FORMAT(1X,15('*')/' APPEL DE GEODET : ( VERIFICATION ',
     +       'D''UN MAILLAGE ) '/1X,15('*')/)
  130 FORMAT(' -- NOM DU FICHIER CONTENANT LA S.D.E. NOPO ?')
C
      WRITE (IMPRIM,100)
    2 WRITE (IMPRIM,130)
      CALL LIBCAR(NOMFIC)
      NFNOPO = 10
      CALL TRUNIT (NFNOPO)
      CALL OUVRIR(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 2
      NINOPO = 0
      CALL GEODET(M,M,M,'NOPO',NFNOPO,NINOPO)
      CLOSE (NFNOPO)
      END
