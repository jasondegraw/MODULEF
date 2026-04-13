      SUBROUTINE CNVATR(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE L'
C  ---    ASSEMBLAGE ATRI
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1985
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE
     +             ,IMPLEC,INILEC,FILLER
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4
      LOGICAL ITEST,ISORT
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DU MODULE ASSATR
C  ----------------------
      NOMSD = 'ATRI'
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIATRI)
      WRITE (NFDATA,520) NOMFIC,NOMSD,NIATRI
C
   17 WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
      IF ( ITEST ) THEN
         WRITE (IMPRIM,215)
         CALL LIBENT(ND)
                   ELSE
         ND = 0
      END IF
      WRITE (NFDATA,540) ND
      IF ( ND .EQ. 0 ) THEN
         NOMSD = 'NDL1'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINDL1)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NINDL1
      END IF
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NITAE )
      WRITE (NFDATA,520) NOMFIC,NOMSD,NITAE
      WRITE (IMPRIM,150)
      CALL LIBENT(NOT1)
      WRITE (NFDATA,550) NOT1
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL CREATION OF THE DATA OF',       #GB
C    +' THE ASSEMBLY ATRI ',/,79('*'),/)                                #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?')       #GB
C 125 FORMAT(' -- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?')      #GB
C 150 FORMAT(' -- NUMBER OF THE ELEMENT TABLE OF THE MATRIX ? ')        #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO)'   #GB
C    +,' ?')                                                            #GB
C 215 FORMAT(' -- THE NUMBER OF DEGREES OF FREEDOM PER NODE ?')         #GB
C 520 FORMAT(1X,A,T41,'$ NAME OF TH EFILE CONTAINING ',A/I6,T41,        #GB
C    +      '$ AND LEVEL')                                              #GB
C 540 FORMAT(I6,T41,'$ ND')                                             #GB
C 550 FORMAT(I6,T41,'$ NOT ')                                           #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE',    #F
     +' L''ASSEMBLAGE ATRI ',/,79('*'),/)                               #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?')       #F
  125 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?')       #F
  150 FORMAT(' -- NUMERO DU TABLEAU ELEMENTAIRE DE LA MATRICE ? ')      #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST IL CONSTANT (OUI-NON)'  #F
     +,' ?')                                                            #F
  215 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  520 FORMAT(1X,A,T41,'$ NOM DU FICHIER CONTENANT ',A/I6,T41,           #F
     +      '$ ET NIVEAU')                                              #F
  540 FORMAT(I6,T41,'$ ND')                                             #F
  550 FORMAT(I6,T41,'$ NOT ')                                           #F
C
      END
