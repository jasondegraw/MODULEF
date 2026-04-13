      SUBROUTINE MA2DIN(M,NFDATA,NFONC,NBRE,IOPT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : GERER LES FONCTIONS INTERPRETEES XYZ23 OU XYZ33
C  ---
C  IN :
C  --   IOPT : 0 REMPLIR LE DATA  (NFDATA)
C              1 INITIALISER ET COMMENCER A LIRE LE DATA
C              2 LIRE LE DATA
C       NFONC : 23 SI XYZ23 , 33 SI XYZ33
C       NBRE  : PERMET LE CALCUL DE L'INDICE DE LA FONCTION
C       IBACK : COMPTEUR D'ANNULATION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER XYZ*3,CFON*3,OUINON*4,NOMFIC*72,INTERN*2,EQUATI*64
      CHARACTER*1 CAR1
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      DATA XYZ/'XYZ'/

C
      IF ( IOPT .EQ. 0 ) THEN
C
C       REMPLIR LE DATA
C       ---------------
        IF ( NFONC .EQ. 23 ) THEN
C       ---   3 FONCTIONS POUR X Y ET Z DE XYZ23  ---
            K = NBRE
            DO 1 J=1,3
               IF ( J .EQ. 1 ) WRITE (IMPRIM,110) J
               IF ( J .NE. 1 ) WRITE (IMPRIM,111) J
C               WRITE (INTERN,'(I2)') K+J
               WRITE (INTERN,'(I2)') K
               IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
               EQUATI = ' '
               CALL LIBLIG(EQUATI)
               CALL CORREC(EQUATI)
               CAR1 = XYZ(J:J)
               WRITE (NFDATA,*) CAR1//INTERN//'(N,X,Y)='
               WRITE (NFDATA,150) EQUATI
               IBACK = IBACK + 2
    1       CONTINUE
         ELSE
C       ---   3 FONCTIONS POUR X Y ET Z DE XYZ33  ---
            K = NBRE
            DO 2 J=1,3
               IF ( J .EQ. 1 ) WRITE (IMPRIM,210) J
               IF ( J .NE. 1 ) WRITE (IMPRIM,211) J
C               WRITE (INTERN,'(I2)') K+J
               WRITE (INTERN,'(I2)') K
               IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
               EQUATI = ' '
               CALL LIBLIG(EQUATI)
               CALL CORREC(EQUATI)
               CAR1 = XYZ(J:J)
               WRITE (NFDATA,*) CAR1//INTERN//'(X,Y,Z)='
               WRITE (NFDATA,150) EQUATI
               IBACK = IBACK + 2
    2       CONTINUE
         END IF
         WRITE (NFDATA,160)
         IBACK = IBACK + 1
      END IF
C
C    L'INTERPRETER
C    -------------
      IF ( IOPT .EQ. 1 ) THEN
         NOMBRE = 99
         CALL FONINI(M,500+100*NOMBRE,ICODE)
         IACOU = 0
         LCOU  = 3 * NOMBRE
         NCOU  = ICHAR4(':COU')
         CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
         IOPT = 2
      END IF
      IF ( IOPT .EQ. 2 ) THEN
    5    CONTINUE
         CALL FONDEF(M,CFON,IFON,ICODE)
         IF ( ICODE ) 7,6,5
    6    J = INDEX( 'XYZ',CFON(1:1) )
         IF ( J .EQ. 0 ) GO TO 5
         READ ( CFON(2:3) , '(I2)') K
         M( IACOU + 3 * ( K-1 ) + J-1 ) = IFON
         GO TO 5
    7    CONTINUE
      END IF  
C
C 110 FORMAT(' ** ENTER THE EXPRESSION OF XYZ23 ENDING WITH ;'/         #GB
C    +       '    FOR THE COMPONENT  : ',I6/                            #GB
C    +       '    X , Y : COORDINATES ON THE REFERENCE SECTION,'/       #GB
C    +       '    N     : SECTION NUMBER.'/                             #GB
C    +       ' ** EXAMPLE :'' X**2 + N*Y -1 ;'''/                       #GB
C    +       '         OR :   X**2+N*Y-1;')                             #GB
C 111 FORMAT(' ** ENTER THE EXPRESSION OF XYZ23 ENDING WITH ;'/         #GB
C    +       '    FOR THE COMPONENT  : ',I6)                            #GB
C 210 FORMAT(' ** ENTER THE EXPRESSION OF XYZ33 ENDING WITH ;'/         #GB
C    +       '    FOR THE COMPONENT  : ',I6/                            #GB
C    +       '    X , Y , Z : COORDINATES OF POINT ON THE ',            #GB
C    +       'PREVIOUS LAYER'/                                          #GB
C    +       ' ** EXAMPLE :'' X**2 + Y - Z + 1 ;'''/                    #GB
C    +       '        OR :   X**2+Y-Z+1;')                              #GB
C 211 FORMAT(' ** ENTER THE EXPRESSION OF XYZ33 ENDING WITH ;'/         #GB
C    +       '    FOR THE COMPONENT  : ',I6)                            #GB
C 150 FORMAT(7X,A)                                                      #GB
C 160 FORMAT(' FIN')                                                    #GB
C
  110 FORMAT(' ** DONNER L''EXPRESSION DE XYZ23 EN FINISSANT PAR ;'/    #F
     +       '    POUR LA COMPOSANTE  : ',I6/                           #F
     +       '    X , Y : COORDONNEES SUR LA SECTION DE REFERENCE,'/    #F
     +       '    N     : NUMERO DE LA SECTION.'/                       #F
     +       ' ** EXEMPLE :'' X**2 + N*Y -1 ;'''/                       #F
     +       '        OU :   X**2+N*Y-1;')                              #F
  111 FORMAT(' ** DONNER L''EXPRESSION DE XYZ23 EN FINISSANT PAR ;'/    #F
     +       '    POUR LA COMPOSANTE  : ',I6)                           #F
  210 FORMAT(' ** DONNER L''EXPRESSION DE XYZ33 EN FINISSANT PAR ;'/    #F
     +       '    POUR LA COMPOSANTE  : ',I6/                           #F
     +       '    X , Y , Z : COORDONNEES DU POINT SUR LA COUCHE ',     #F
     +       'PRECEDANTE'/                                              #F
     +       ' ** EXEMPLE :'' X**2 + Y - Z + 1 ;'''/                    #F
     +       '        OU :   X**2+Y-Z+1;')                              #F
  211 FORMAT(' ** DONNER L''EXPRESSION DE XYZ33 EN FINISSANT PAR ;'/    #F
     +       '    POUR LA COMPOSANTE  : ',I6)                           #F
  150 FORMAT(7X,A)                                                      #F
  160 FORMAT(' FIN')                                                    #F
C
      END
