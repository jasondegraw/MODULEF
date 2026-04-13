      SUBROUTINE BDISEW(M,DM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C APPEL DE BDISEQ
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC
      DIMENSION M(*),NN(32)
      DOUBLE PRECISION DM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
      WRITE (IMPRIM,100)
      WRITE (IMPRIM,500)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
C
      WRITE (IMPRIM,110)
      CALL LIBENT(INOUT)
      IF ( INOUT .EQ. 1 ) THEN
C
C        ACCES DIRECT --> MEMOIRE SECONDAIRE
C        -----------------------------------
C
    2    WRITE (IMPRIM,200)
         CALL LIBCAR(NOMFIC)
         WRITE (IMPRIM,210)
         CALL LIBENT(LPAGE)
         CALL TRUNIT (NFB1)
         CALL OUVRIR(NFB1,NOMFIC,'OLD,DIRECT',LPAGE*IINFO('RECL'),
     &               IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         LE = 32
         READ (NFB1,REC=2) (NN(I),I=1,LE)
         NIB1 = NN(30)
         NFB1 = - NFB1
         WRITE (IMPRIM,300)
         CALL LIBCAR(NOMFIC)
         WRITE (IMPRIM,250) NIB1
         CALL LIBENT(NIB2)
         CALL TRUNIT (NFB2)
         CALL OUVRIS(NFB2,NOMFIC,'UNFORMATTED',0)
C
         CALL INIDIR(1,M)
         CALL BDISEQ(M,INOUT,NFB1,NIB1,NFB2,NIB2)
C
      ELSE
C
C        MEMOIRE SECONDAIRE --> ACCES DIRECT
C        -----------------------------------
    3    WRITE (IMPRIM,300)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFB1)
         CALL OUVRIR(NFB1,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 3
         READ (NFB1)
C         LECTURE DU 1ER ENREGISTREMENT (TABLEAU B0)
         READ (NFB1) LE,(NN(I),I=1,LE)
         NIB1 = NN(30)
         REWIND NFB1
         WRITE (IMPRIM,200)
         CALL LIBCAR(NOMFIC)
         WRITE (IMPRIM,250) NIB1
         CALL LIBENT(NIB2)
         WRITE (IMPRIM,400)
         CALL LECTU2(1,LPAGE,NPAGE)
         CALL TRUNIT (NFB2)
         CALL OUVRIS(NFB2,NOMFIC,'DIRECT',LPAGE*IINFO('RECL'))
C
         CALL INIDIR(1,M)
         CALL DEFDIR(NFB2,NPAGE,LPAGE,M)
         NFB2 = - NFB2
         CALL BDISEQ(M,INOUT,NFB2,NIB2,NFB1,NIB1)
      END IF
C
  100 FORMAT(1X,15('*')/' APPEL DE BDISEQ : ( B DIRECTE <==>',          #F
     +      ' SEQUENTIELLE )'/1X,15('*')/)                              #F
  110 FORMAT(' --  CHOIX DE LA TRANSFORMATION :'/                       #F
     +       '     1 : FICHIER D''ENTREE EN ACCES DIRECT '/             #F
     +       '     0 : FICHIER D''ENTREE SEQUENTIEL')                   #F
  200 FORMAT(' --  NOM DU FICHIER B DIRECT ? ')                         #F
  210 FORMAT(' --  LONGUEUR D''UNE PAGE ? ')                            #F
  300 FORMAT(' --  NOM DU FICHIER B SEQUENTIEL ? ')                     #F
  250 FORMAT(' --  NIVEAU DE LA S.D.S.   DIFFERENT DE : ',I6)           #F
  400 FORMAT(' --  LPAGE ET NPAGE ? '/                                  #F
     +       '     LONGUEUR D''UNE PAGE ET MAJORATION DE LEUR NOMBRE')  #F
  500 FORMAT(' --  PARAMETRE D''IMPRESSION ? ')                         #F
C
C 100 FORMAT(1X,15('*')/' EXECUTING BDISEQ : ( B DIRECT ACCESS <==>',   #GB
C    +      ' SEQUENTIAL )'/1X,15('*')/)                                #GB
C 110 FORMAT(' --  TRANSFORMATION CHOICE :'/                            #GB
C    +       '     1 : DIRECT ACCESS INPUT FILE '/                      #GB
C    +       '     0 : SEQUENTIAL INPUT FILE ')                         #GB
C 200 FORMAT(' --  FILE NAME OF THE DIRECT ACCESS B ? ')                #GB
C 210 FORMAT(' --  LENGTH OF THE PAGE ? ')                              #GB
C 300 FORMAT(' --  FILE NAME OF THE SEQUENTIAL B ? ')                   #GB
C 250 FORMAT(' --  LEVEL OF THE OUTPUT D.S., DIFFERENT FROM : ',I6)     #GB
C 400 FORMAT(' --  LPAGE AND NPAGE ? '/                                 #GB
C    +       '     LENGTH OF THE PAGE AND UPPER BOUND OF THEIR NUMBER') #GB
C 500 FORMAT(' --  PRINT PARAMETER ? ')                                 #GB
C
      END
