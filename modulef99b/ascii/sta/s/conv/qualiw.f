      SUBROUTINE QUALIW(M,XM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PREPROCESSEUR DE QUALNO
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),XM(*)
      CHARACTER*72 NOMFIC,TYPESD*4
C
 1000 FORMAT(1X,17('*')/1X,' APPEL DE QUALNO '/1X,17('*')/)             #F
 1010 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. NOPO ? ')                 #F
 1020 FORMAT(' -- SEUIL DE COMPTAGE (PAR EXEMPLE 2.) ? ')               #F
C1000 FORMAT(1X,17('*')/1X,' EXECUTING QUALNO '/1X,17('*')/)            #GB
C1010 FORMAT(' -- INITIAL FILE NAME (I.D.S. NOPO) ? ')                  #GB
C1020 FORMAT(' -- COUNTING THRESHOLD (2. IS SUGGESTED) ? ')             #GB
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,1000)
10    WRITE (IMPRIM,1010)
      CALL LIBCAR(NOMFIC)
C
      NFNOPO = 10
      LONREC = 0
      CALL TRUNIT (NFNOPO)
      CALL OUVRIR(NFNOPO,NOMFIC,'OLD,UNFORMATTED',LONREC,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 10
      WRITE (IMPRIM,1020)
      CALL LIBRSP(SEUIL)
C      
      CALL NIVLIB(M,'NOPO',NINOPO,1)
      IMPRE = 5
      CALL BAVARD(IMPRE)
C---------------------------------------------------------------
C  APPEL DE QUALNO
C---------------------------------------------------------------
      CALL QUALNO(M,XM,NFNOPO,NINOPO,SEUIL)
      CLOSE (NFNOPO)
      END
