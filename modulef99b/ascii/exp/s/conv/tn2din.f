      SUBROUTINE TN2DIN(M,NDIMS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER UN DATA CONTENANT LES F2D3D INTERPRETEES
C  ---   LES LIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER XYZ*3,CFON*3,OUINON*4,NOMFIC*72,INTERN*2,EQUATI*64,CAR1
      DIMENSION M(*)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      DATA XYZ/'XYZ'/
C
C    CREER LE DATA
C    -------------
      NFDATA = 37
      WRITE (IMPRIM,100)
      CALL LIBCAR(NOMFIC)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
      DO 1 J=1,NDIMS
         IF ( J .EQ. 1 ) WRITE (IMPRIM,110) J
         IF ( J .NE. 1 ) WRITE (IMPRIM,111) J
         WRITE (INTERN,'(I2)') J
         IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
         CALL LIBMAJ(EQUATI)
         CAR1 = XYZ(J:J)
         WRITE (NFDATA,*) CAR1//INTERN//'(X,Y)='
         WRITE (NFDATA,150) EQUATI
    1 CONTINUE
      WRITE (NFDATA,160)
C
C    L'INTERPRETER
C    -------------
      REWIND NFDATA
      LCOU  = NDIMS
      CALL FONINI(M,500+100*LCOU,ICODE)
      IACOU = 0
      NCOU  = ICHAR4(':COU')
      CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
      CALL LIBCOM('LECTEUR 37')
      CALL FONDEN(M,M(IACOU),LCOU,ICODE)
      IF ( ICODE .NE. 0 ) STOP
      CALL LIBCOM('RETOUR')
      CLOSE (NFDATA)
C
C 100 FORMAT(4X,'-- DESCRIPTIVE FILE NAME FOR THE INTERPRETATION ',     #GB
C    +          'FUNCTIONS')                                            #GB
C 110 FORMAT(4X,'** ENTER THE EXPRESSION F(X,Y) ENDING WITH ;'/         #GB
C    +       4X,' FOR THE COMPONENT  : ',I6/                            #GB
C    +       4X,'** EXAMPLE :'' X**2 + Y -1;'''/                        #GB
C    +          '        OR :   X**2+Y-1;')                             #GB
C 111 FORMAT(4X,'** ENTER THE EXPRESSION F(X,Y) ENDING WITH ;'/         #GB
C    +       4X,' FOR THE COMPONENT  : ',I6)                            #GB
C 150 FORMAT(7X,A)                                                      #GB
C 160 FORMAT('FIN')                                                     #GB
C
  100 FORMAT(4X,'-- NOM DU FICHIER DESCRIPTIF DES FONCTIONS ',          #F
     +          'INTERPRETEES')                                         #F
  110 FORMAT(4X,'** DONNER L''EXPRESSION F(X,Y) EN FINISSANT PAR ;'/    #F
     +       4X,' POUR LA COMPOSANTE  : ',I6/                           #F
     +       4X,'** EXEMPLE :'' X**2 + Y -1;'''/                        #F
     +          '        OU :   X**2+Y-1;')                             #F
  111 FORMAT(4X,'** DONNER L''EXPRESSION F(X,Y) EN FINISSANT PAR ;'/    #F
     +       4X,' POUR LA COMPOSANTE  : ',I6)                           #F
  150 FORMAT(7X,A)                                                      #F
  160 FORMAT('FIN')                                                     #F
C
      END
