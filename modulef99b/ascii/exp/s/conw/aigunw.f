      SUBROUTINE AIGUNW(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PREPROCESSEUR DE AIGUNO
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      CHARACTER*72 NOMFIC,TYPESD*4
      INTEGER NCHOIX
C
 1000 FORMAT(1X,17('*')/1X,' APPEL DE AIGUNO '/1X,17('*')/)             #F
 1010 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. NOPO ? ')                 #F
 1020 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. NOPO  ? '/      #F
     +       ' ** NIVEAU DIFFERENT DE : ',I6)                           #F
 1030 FORMAT(' -- PARAMETRE D''IMPRESSION ? ')                          #F
 1035 FORMAT(' -- NOMBRE D''ITERATIONS (2 EN GENERAL)  ? ')             #F
 1036 FORMAT(' -- MARQUAGE UNIQUEMENT SI 0, CALCUL SINON ? ')           #F
 1040 FORMAT(' %% WARNING AIGUNW : LE MAILLAGE N''EST PAS 2D')          #F
 1050 FORMAT(' ** ERREUR AIGUNW : LE MAILLAGE N''EST PAS P1 !!!')       #F
 1060 FORMAT(' ** ERREUR AIGUNW : LE MAILLAGE NE CONTIENT PAS QUE',     #F
     +            ' DES TRIANGLES ')                                    #F
C1000  FORMAT(1X,17('*')/1X,' EXECUTING AIGUNO '/1X,17('*')/)           #GB
C1010  FORMAT(' -- INITIAL FILE NAME (I.D.S. NOPO) ? ')                 #GB
C1020  FORMAT(' -- RESULTS FILE NAME AND LEVEL OF THE O.D.S. NOPO ? '/  #GB
C    +       ' ** LEVEL DIFFERENT FROM : ',I6)                          #GB
C1030  FORMAT(' -- PRINT PARAMETRE ? ')                                 #GB
C1035  FORMAT(' -- NUMBER OF ITERATIONS (2 IN GENERAL)  ? ')            #GB
C1036  FORMAT(' -- ONLY MARQING IF 0, RUN OTHERWISE ? ')                #GB
C1040  FORMAT(' %% WARNING AIGUNW : MESH IS NOT 2D')                    #GB
C1050  FORMAT(' ** ERROR AIGUNW : MESH IS NOT P1 !!!')                  #GB
C1060  FORMAT(' ** ERROR AIGUNW : MESH INCLUDES NO TRIANGULAR ELEMENTS')#GB
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,1000)
10    WRITE (IMPRIM,1010)
      CALL LIBCAR(NOMFIC)
C
      NFNOP1 = 10
      LONREC = 0
      CALL TRUNIT (NFNOP1)
      CALL OUVRIR(NFNOP1,NOMFIC,'OLD,UNFORMATTED',LONREC,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 10
      CALL SDLEC2(M,NFNOP1,':XTB',IATAB2,LONG2,TYPESD,NBTA1,NINOP1)
C
      NDIM =M(IATAB2)
      IF (NDIM.NE.2) THEN
         WRITE(IMPRIM,1040)
         STOP
      ENDIF
      NCOPNP = M(IATAB2+3)
      NEL = M(IATAB2+4)
      NTRI = M(IATAB2+7)
      IF (NCOPNP.NE.1) THEN
         WRITE(IMPRIM,1050)
         STOP
      ENDIF
      IF (NEL.NE.NTRI) THEN
         WRITE(IMPRIM,1060)
         STOP
      ENDIF
C
      CALL TUER(':XTB',M)
C
      WRITE (IMPRIM,1020) NINOP1
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NINOPO)
      NFNOPO = 11
      CALL TRUNIT (NFNOPO)
      CALL OUVRIS(NFNOPO,NOMFIC,'UNFORMATTED',LONREC)
C
      WRITE(IMPRIM,1035)
      CALL LIBENT(NITER)
      WRITE(IMPRIM,1036)
      CALL LIBENT(NOPT)
      WRITE(IMPRIM,1030)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
C---------------------------------------------------------------
C  APPEL DE AIGUNO
C---------------------------------------------------------------
      CALL AIGUNO(M,NOPT,NITER,NFNOP1,NINOP1,NFNOPO,NINOPO)
      CLOSE (NFNOPO)
      CLOSE (NFNOP1)
      END
