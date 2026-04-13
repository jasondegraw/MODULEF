      SUBROUTINE FUNCIN(IMPR,NFDATA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  GENERER SUR NFDATA LES DONNEES RELATIVES AUX FONCTIONS
C   ---    INTERPRETEES
C   IN  :
C   --
C   NFDATA   : NUMERO DU FICHIER D ' ECRITURE
C   IMPR     : IMPRESSION DES QUESTIONS (OUI) SINON (NON)
C  ..................................................................
C   PROGRAMMEUR  :  PL GEORGE
C  ..................................................................
      LOGICAL IMPR,ITEST,ISORT
      CHARACTER*2 INTERN,EQUATI*64,OUINON*4
C
      IMPRIM = IINFO('IMPRIMANTE')
      IF ( IMPR ) WRITE (IMPRIM,120)
      WRITE (IMPRIM,130)
      CALL LECTU2(1,IMPRE,NFONC)
    1 CONTINUE
      WRITE (IMPRIM,125) NFONC,NFONC
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      ISEQ = 0
      IF ( ITEST ) THEN
         ISEQ = 1
      END IF
      WRITE (NFDATA,230) IMPRE
      WRITE(IMPRIM,140)
      DO 2 J=1,NFONC
         IF ( ISEQ .EQ. 1 ) THEN
            NUMERO = J
         ELSE
            WRITE (IMPRIM,135) J
            CALL LIBENT(NUMERO)
         END IF
         WRITE (IMPRIM,145) J,NUMERO
         WRITE(INTERN,'(I2)') NUMERO
         IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
         CALL LIBMAJ(EQUATI)
         WRITE(NFDATA,*) 'COURBE'//INTERN//'(X,Y)='
         WRITE(NFDATA,150) EQUATI
    2 CONTINUE
      WRITE (NFDATA,110)
C
C 110 FORMAT('FIN')                                                     #GB
C 120 FORMAT(' PRINT PARAMETER               (I)  IMPRE',/,             #GB
C    +       ' NUMBER OF CURVES TO DEFINE    (I)  NFONC')               #GB
C 125 FORMAT(' THE ',I6,' CURVES ARE NUMBERED FROM 1 TO ',I6,           #GB
C    +       ' (YES-NO) ?')                                             #GB
C 135 FORMAT(' NUMBER OF CURVE ',I6,' ?')                               #GB
C 130 FORMAT(' -- IMPRE NFONC ?')                                       #GB
C 230 FORMAT(I6,T40,'$ IMPRE')                                          #GB
C 140 FORMAT(' **  ENTER THE EXPRESSION F(X,Y) ( = 0. ) ',              #GB
C    +       'ENDING WITH ;',/,                                         #GB
C    +       ' **  MAXIMUM LENGHT A64 ( 64 SPACES ) '/                  #GB
C    +       ' **  EXAMPLE :'' X**2 + Y**2 - 4;'''/                     #GB
C    +       '          OR :   X*X+Y*Y-4;')                             #GB
C 145 FORMAT(' -- CURVE ',I2,' WITH NUMBER ',I6,' :')                   #GB
C 150 FORMAT(7X,A)                                                      #GB
C                                                                       #GB
C                                                                       #GB
C
  110 FORMAT('FIN')                                                     #F
  120 FORMAT(' PARAMETRE D'' IMPRESSION       (I)  IMPRE',/,            #F
     +       ' NOMBRE DE COURBES A DEFINIR   (I)  NFONC')               #F
  125 FORMAT(' LES ',I6,' COURBES SONT NUMEROTEES DE 1 A ',I6,          #F
     +       ' (OUI-NON) ?')                                            #F
  135 FORMAT(' NUMERO DE LA COURBE ',I6,' ?')                           #F
  130 FORMAT(' -- IMPRE NFONC ?')                                       #F
  230 FORMAT(I6,T40,'$ IMPRE')                                          #F
  140 FORMAT(' **  DONNER L''EXPRESSION F(X,Y) ( = 0. )  EN ',          #F
     +       'FINISSANT PAR ;',/,                                       #F
     +       ' **  LONGUEUR MAXI A64 ( 64 ESPACES ) '/                  #F
     +       ' **  EXEMPLE :'' X**2 + Y**2 - 4;'''/                     #F
     +       '          OU :   X*X+Y*Y-4;')                             #F
  145 FORMAT(' -- COURBE ',I2,' DE NUMERO ',I6,' :')                    #F
  150 FORMAT(7X,A)                                                      #F
C
      END
