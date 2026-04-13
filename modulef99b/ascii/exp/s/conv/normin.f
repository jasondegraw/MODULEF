      SUBROUTINE NORMIN(M,IVIEN)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER UN DATA CONTENANT LES SOLEX OU DSOLEX INTERPRETEES
C  ---   LES LIRE
C        IVIEN = 1  COMPARAISON DE NORME SUR UNE S.D B
C        IVIEN = 2  COMPARAISON DE NORME SUR UNE S.D TAE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER CFON*3,OUINON*4,NOMFIC*72,INTERN*2,EQUATI*64,
     +          NOMSP*6,BLANC*1
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      DATA NOMSP/'DSOLEX'/
C
C    CREER LE DATA
C    -------------
      NFDATA = 37
      WRITE (IMPRIM,100)
      CALL LIBCAR(NOMFIC)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
   11 WRITE (IMPRIM,101)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 11
C     -- NOMBRE DE DL --
      WRITE (IMPRIM,130)
      CALL LIBENT(NDA)
      IF ( ITEST ) GO TO 12
C     -- SOLEX OU DSOLEX --
      IF (IVIEN .EQ. 2) THEN
        K = 2
        BLANC = ' '
      ELSE
    1   WRITE (IMPRIM,120)
        CALL LIBENT(NTYP)
        IF ( NTYP .EQ. 2 ) THEN
           K = 2
           BLANC = ' '
        ELSE IF ( NTYP .EQ. 5 ) THEN
           K = 1
           BLANC = 'D'
        ELSE
           GO TO 1
        END IF
      ENDIF
C
      DO 2 J=1,NDA
         IF ( J .EQ. 1 ) WRITE (IMPRIM,110) BLANC,J
         IF ( J .NE. 1 ) WRITE (IMPRIM,111) BLANC,J
         WRITE (INTERN,'(I2)') J
         IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
         CALL LIBMAJ(EQUATI)
         IF (K .EQ. 2) THEN
          WRITE (NFDATA,*) NOMSP(2:6)//INTERN//'(X,Y,Z)='
         ELSE
          WRITE (NFDATA,*) NOMSP//INTERN//'(X,Y,Z)='
         ENDIF
         WRITE (NFDATA,150) EQUATI
    2 CONTINUE
      WRITE (NFDATA,160)
C
C    L'INTERPRETER
C    -------------
   12 CONTINUE
      REWIND NFDATA
      CALL FONINI(M,500+100*NDA,ICODE)
      IACOU = 0
      LCOU  = NDA
      NCOU  = ICHAR4(':COU')
      CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
      CALL LIBCOM('LECTEUR 37')
      CALL FONDEN(M,M(IACOU),LCOU,ICODE)
      IF ( ICODE .NE. 0 ) STOP
      CALL LIBCOM('RETOUR')
      CLOSE (NFDATA)
C
C 100 FORMAT(' -- DESCRIPTIVE FILE NAME OF THE INTERPRETED ',           #GB
C    +          'FUNCTIONS')                                            #GB
C 101 FORMAT(' -- THIS FILE EXISTS ALREADY (YES-NO) ? ')                #GB
C 110 FORMAT(' ** ENTER THE EXPRESSION ',A1,'SOLEX(X,Y,Z) ',            #GB
C    +          ' ENDING WITH ;'/                                       #GB
C    +       '    FOR DEGREE OF FREEDOM  : ',I6/                        #GB
C    +       ' ** EXAMPLE :'' X**2 + Y -1;'''/                          #GB
C    +       '         OR :   X**2+Y-1;')                               #GB
C 111 FORMAT(' ** ENTER THE EXPRESSION ',A1,'SOLEX(X,Y,Z) ',            #GB
C    +          ' ENDING WITH ;'/                                       #GB
C    +       '    FOR DEGREE OF FREEDOM  : ',I6)                        #GB
C 120 FORMAT(' -- SOLUTION TYPE ( 2 IN SIMPLE PRECISION ,',             #GB
C    +          ' 5 IN DOUBLE ) ?')                                     #GB
C 130 FORMAT(' -- NUMBER OF DEGREES OF FREEDOM TO DESCRIBE ?')          #GB
C 150 FORMAT(7X,A)                                                      #GB
C 160 FORMAT('FIN')                                                     #GB
C
  100 FORMAT(' -- NOM DU FICHIER DESCRIPTIF DES FONCTIONS ',            #F
     +          'INTERPRETEES')                                         #F
  101 FORMAT(' -- CE FICHIER EXISTE DEJA (OUI-NON) ? ')                 #F
  110 FORMAT(' ** DONNER L''EXPRESSION ',A1,'SOLEX(X,Y,Z) ',            #F
     +          ' EN FINISSANT PAR ;'/                                  #F
     +       '    POUR LE DEGRE DE LIBERTE  : ',I6/                     #F
     +       ' ** EXEMPLE :'' X**2 + Y -1;'''/                          #F
     +       '        OU :   X**2+Y-1;')                                #F
  111 FORMAT(' ** DONNER L''EXPRESSION ',A1,'SOLEX(X,Y,Z) ',            #F
     +          ' EN FINISSANT PAR ;'/                                  #F
     +       '    POUR LE DEGRE DE LIBERTE  : ',I6)                     #F
  120 FORMAT(' -- TYPE DE LA SOLUTION ( 2 EN SIMPLE PRECISION ,',       #F
     +          ' 5 EN DOUBLE ) ?')                                     #F
  130 FORMAT(' -- NOMBRE DE DEGRE DE LIBERTE A DECRIRE ?')              #F
  150 FORMAT(7X,A)                                                      #F
  160 FORMAT('FIN')                                                     #F
C
      END
