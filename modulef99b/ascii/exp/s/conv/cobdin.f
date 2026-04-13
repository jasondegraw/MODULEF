      SUBROUTINE COBDIN(NFDATA,NTYP,NBFR,NOFR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER DANS LE DATA LES LIGNES POUR INTERPRETER VALCLR(D)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER INTERN*2,EQUATI*64,NOMMNE*4,NOMSPR*6,NOMSPD*6,BLANC*1,
     +          CHAR4*4,NOMSPC*6
      DIMENSION NOFR(*)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      DATA NOMSPR/'VALCLR'/
      DATA NOMSPD/'VALCLD'/
      DATA NOMSPC/'VALCLC'/
C
C    CREER LE DATA
C    -------------
C     -- VALCLR OU VALCLD --
      IF ( NTYP .EQ. 2 ) THEN
         BLANC = 'R'
      ELSE IF ( NTYP .EQ. 5 ) THEN
         BLANC = 'D'
      ELSE IF ( NTYP .EQ. 6 ) THEN
         BLANC = 'C'
      END IF
C
      WRITE (NFDATA,500) NBFR
      DO 2 J=1,NBFR
         IREF = NOFR(3*J-2)
         I    = NOFR(3*J-1)
         NOMMNE = CHAR4(NOFR(3*J))
         IF ( J .EQ. 1 ) WRITE (IMPRIM,110) BLANC,IREF,I,NOMMNE
         IF ( J .NE. 1 ) WRITE (IMPRIM,111) BLANC,IREF,I,NOMMNE
         WRITE (INTERN,'(I2)') J
         IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
         CALL LIBMAJ(EQUATI)
         IF ( NTYP .EQ. 2 ) WRITE (NFDATA,*) NOMSPR//INTERN//'(X,Y,Z)='
         IF ( NTYP .EQ. 5 ) WRITE (NFDATA,*) NOMSPD//INTERN//'(X,Y,Z)='
         IF ( NTYP .EQ. 6 ) WRITE (NFDATA,*) NOMSPC//INTERN//'(X,Y,Z)='
         WRITE (NFDATA,150) EQUATI
    2 CONTINUE
      WRITE (NFDATA,160)
C
C 110 FORMAT(4X,'** ENTER THE EXPRESSION VALCL',A1,'(X,Y,Z) ',          #GB
C    +          ' ENDING WITH ;'/                                       #GB
C    +       4X,' FOR BOUNDARY ',I6,' FOR UNKNOWN ',I6,                 #GB
C    +          ' FOR MNEMONIC ',A/                                     #GB
C    +       4X,'** EXAMPLE :'' X**2 + Y -1;'''/                        #GB
C    +          '        OU :   X**2+Y-1;')                             #GB
C 111 FORMAT(4X,'** ENTER THE EXPRESSION VALCL',A1,'(X,Y,Z) ',          #GB
C    +          ' ENDING WITH ;'/                                       #GB
C    +       4X,' FOR BOUNDARY ',I6,' FOR UNKNOWN ',I6,                 #GB
C    +          ' FOR MNEMONIC ',A)                                     #GB
C 150 FORMAT(7X,A)                                                      #GB
C 160 FORMAT('FIN')                                                     #GB
C 500 FORMAT(I6,T40,' $ NUMBER OF FUNCTIONS ')                          #GB
C
  110 FORMAT(4X,'** DONNER L''EXPRESSION VALCL',A1,'(X,Y,Z) ',          #F
     +          ' EN FINISSANT PAR ;'/                                  #F
     +       4X,' POUR LA FRONTIERE ',I6,' POUR SON INCONNUE ',I6,      #F
     +          ' POUR SON MNEMONIQUE ',A/                              #F
     +       4X,'** EXEMPLE :'' X**2 + Y -1;'''/                        #F
     +          '        OU :   X**2+Y-1;')                             #F
  111 FORMAT(4X,'** DONNER L''EXPRESSION VALCL',A1,'(X,Y,Z) ',          #F
     +          ' EN FINISSANT PAR ;'/                                  #F
     +       4X,' POUR LA FRONTIERE ',I6,' POUR SON INCONNUE ',I6,      #F
     +          ' POUR SON MNEMONIQUE ',A)                              #F
  150 FORMAT(7X,A)                                                      #F
  160 FORMAT('FIN')                                                     #F
  500 FORMAT(I6,T20,' $ NOMBRE DE FONCTIONS ')                          #F
C
      END
