      SUBROUTINE COBVVW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE COBVVP
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,OUINON*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*),NN(32),NZNOPO(19)
      DOUBLE PRECISION DM(*)

  100 FORMAT(' -- NOM DU FICHIER DE LA S.D.E VVPR  ? ')                 #F
  110 FORMAT(' -- NOM DU FICHIER DE LA S.D.S B     ? ')                 #F
  120 FORMAT(' -- SAUVER TOUT LES VECTEURS PROPRES (OUI-NON) ? ')       #F
  130 FORMAT(' -- NUMERO DU VECTEUR PROPRE A SAUVER ? ')                #F
  135 FORMAT(' -- NOMBRE DE DEGRES DE LIBERTE (0 SI NON CONSTANT) ?')   #F
  136 FORMAT(' -- VOULEZ VOUS CALCULER LES FREQUENCES (OUI - NON) ?')   #F
  140 FORMAT(' -- PARAMETRE D''IMPRESSION ? ')                          #F
  160 FORMAT(' -- NOM DU FICHIER DE LA S.D.E NOPO  ? ')                 #F
  200 FORMAT(1X,15('*')/' APPEL DE COBVVP : ( VECTEUR PROPRE',          #F
     +     ' DANS S.D. B ) '/1X,15('*')/)                               #F
C 100 FORMAT(' -- NAME OF THE INPUT FILE D.S. VVPR  ? ')                #GB
C 110 FORMAT(' -- NAME OF THE OUPUT FILE D.S. B     ? ')                #GB
C 120 FORMAT(' -- SAVE ALL THE EIGEN VECTORS (YES/NO) ? ')              #GB
C 130 FORMAT(' -- NUMBER OF THE EIGEN VECTOR TO BE SAVED ? ')           #GB
C 135 FORMAT(' -- NUMBER OF D.O.F. PER NODE (0 SI NON CONSTANT) ?')     #GB
C 136 FORMAT(' -- DO YOU WANT TO CALCULATE FREQUENICES (YES/NO) ?')     #GB
C 140 FORMAT(' -- PARAMETRE D''IMPRESSION ? ')                          #GB
C 160 FORMAT(' -- NAME OF THE INPUT FILE D.S. NOPO  ? ')                #GB
C 200 FORMAT(1X,15('*')/' COBVVP CALL : ( EIGENVECTORS IN THE D.S. B '  #GB
C    +     /1X,15('*')/)                                                #GB
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,200)
    2 WRITE (IMPRIM,100)
      CALL LIBCAR(NOMFIC)
      NFVVPR = 30
      CALL TRUNIT (NFVVPR)
      CALL OUVRIR(NFVVPR,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 2
      READ (NFVVPR)
      READ (NFVVPR) LE,(NN(I),I=1,LE)
      NIVVPR = NN(30)
      REWIND NFVVPR
C
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NFBS = 27
      CALL TRUNIT (NFBS)
      CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C
    1 WRITE (IMPRIM,120)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         IVEC = 0
      ELSE
         WRITE (IMPRIM,130)
          CALL LIBENT(IVEC)
      END IF
      WRITE(IMPRIM,135)
      CALL LIBENT(ND)
      IF (ND.EQ.0) THEN
         WRITE(IMPRIM,160)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT(NFNOPO)
         CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
         CALL SDREST(M,'NOPO',NFNOPO,1,NZNOPO,19,NC,ICNOPO)
         NOE = M(M(ICNOPO+8)+14)
         ND = - NOE
         CALL TUERSD(M,'NOPO',1,1)
         CLOSE(NFNOPO)
      END IF
    3 WRITE(IMPRIM,136)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      WRITE (IMPRIM,140)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
C
      CALL NIVLIB(M,'B   ',NIBS,1)
      CALL COBVVP(M,M,M,NFVVPR,NIVVPR,IVEC,NFBS,NIBS,ND,ITEST)
      CLOSE (NFVVPR)
      CLOSE (NFBS)
      END
