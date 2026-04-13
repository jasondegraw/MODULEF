      SUBROUTINE COSDIN(NFDATA,NTYP,NVEC,ND)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER DANS LE DATA LES LIGNES POUR INTERPRETER VALCLR(D)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER INTERN*2,EQUATI*64,NOMMNE*4,NOMSPR*6,NOMSPD*6,BLANC*1,
     +          CHAR4*4
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      DATA NOMSPR/'VALCLR'/
      DATA NOMSPD/'VALCLD'/
C
C    CREER LE DATA
C    -------------
C     -- VALCLR OU VALCLD --
      IF ( NTYP .EQ. 2 ) THEN
         BLANC = 'R'
      ELSE IF ( NTYP .EQ. 5 ) THEN
         BLANC = 'D'
      END IF
C
      WRITE (NFDATA,500) NVEC*ND
      DO 2 I=1,NVEC
         DO 1 J=1,ND
            IF ( J .EQ. 1 .AND. I .EQ. 1 ) THEN
                WRITE (IMPRIM,110) BLANC,I,J
            ELSE
                WRITE (IMPRIM,111) BLANC,I,J
            END IF
            IJ = (I-1)*ND+J
            WRITE (INTERN,'(I2)') IJ
            IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
            CALL LIBMAJ(EQUATI)
         IF ( NTYP .EQ. 2 ) WRITE (NFDATA,*) NOMSPR//INTERN//'(X,Y,Z)='
         IF ( NTYP .EQ. 5 ) WRITE (NFDATA,*) NOMSPD//INTERN//'(X,Y,Z)='
            WRITE (NFDATA,150) EQUATI
    1    CONTINUE
    2 CONTINUE
      WRITE (NFDATA,160)
C
C 110 FORMAT(4X,'** ENTER THE EXPRESSION VALCL',A1,'(X,Y,Z) ',          #GB
C    +          ' ENDING WITH ;'/                                       #GB
C    +       4X,' FOR VECTOR ',I6,' FOR ITS D.O.F.',I6/                 #GB
C    +       4X,'** EXAMPLE :'' X**2 + Y -1;'''/                        #GB
C    +          '        OU :   X**2+Y-1;')                             #GB
C 111 FORMAT(4X,'** ENTER THE EXPRESSION VALCL',A1,'(X,Y,Z) ',          #GB
C    +          ' ENDING WITH ;'/                                       #GB
C    +       4X,' FOR THE VECTOR ',I6,' FOR ITS D.O.F.',I6)             #GB
C 150 FORMAT(7X,A)                                                      #GB
C 160 FORMAT('FIN')                                                     #GB
C 500 FORMAT(I6,T20,' $ NUMBER OF FUNCTIONS ')                          #GB
C
  110 FORMAT(4X,'** DONNER L''EXPRESSION VALCL',A1,'(X,Y,Z) ',          #F
     +          ' EN FINISSANT PAR ;'/                                  #F
     +       4X,' POUR LE VECTEUR ',I6,' POUR SON D.L.',I6/             #F
     +       4X,'** EXEMPLE :'' X**2 + Y -1;'''/                        #F
     +          '        OU :   X**2+Y-1;')                             #F
  111 FORMAT(4X,'** DONNER L''EXPRESSION VALCL',A1,'(X,Y,Z) ',          #F
     +          ' EN FINISSANT PAR ;'/                                  #F
     +       4X,' POUR LE VECTEUR ',I6,' POUR SON D.L.',I6)             #F
  150 FORMAT(7X,A)                                                      #F
  160 FORMAT('FIN')                                                     #F
  500 FORMAT(I6,T20,' $ NOMBRE DE FONCTIONS ')                          #F
C
      END
