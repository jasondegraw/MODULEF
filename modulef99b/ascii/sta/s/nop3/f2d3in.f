      SUBROUTINE F2D3IN(M,NFDATA,IOPT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : GERER LES FONCTIONS INTERPRETEES F2D3D
C  ---
C  IN :
C  --   IOPT : 0 REMPLIR LE DATA  (NFDATA)
C              1 LIRE LE DATA
C       IBACK : COMPTEUR D'ANNULATION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER XYZ*3,CFON*3,OUINON*4,NOMFIC*72,INTERN*2,EQUATI*64
      CHARACTER*1 CAR1
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      DATA XYZ/'XYZ'/
  110 FORMAT(' ** DONNER L''EXPRESSION DE F2D3D EN FINISSANT PAR ;'/
     +       '    POUR LA COMPOSANTE  : ',I6/
     +       '    X , Y : COORDONNEES DU POINT A PROJETER '/
     +       ' ** EXEMPLE :'' X**2 + N*Y -1 ;'''/
     +       '        OU :   X**2+N*Y-1;')
  111 FORMAT(' ** DONNER L''EXPRESSION DE F2D3D EN FINISSANT PAR ;'/
     +       '    POUR LA COMPOSANTE  : ',I6)
  150 FORMAT(7X,A)
  160 FORMAT(' FIN')
C
      IF ( IOPT .EQ. 0 ) THEN
C
C       REMPLIR LE DATA
C       ---------------
        K = 1
C       ---   3 FONCTIONS POUR X Y ET Z DE F2D3D  ---
            DO 1 J=1,3
               IF ( J .EQ. 1 ) WRITE (IMPRIM,110) J
               IF ( J .NE. 1 ) WRITE (IMPRIM,111) J
               WRITE (INTERN,'(I2)') K
               IF ( INTERN(1:1) .EQ. ' ' ) INTERN(1:1) = '0'
               EQUATI = ' '
               CALL LIBLIG(EQUATI)
               CALL CORREC(EQUATI)
               CAR1 = XYZ(J:J)
               WRITE (NFDATA,*) CAR1//INTERN//'(X,Y)='
               IBACK = IBACK + 2
               WRITE (NFDATA,150) EQUATI
    1       CONTINUE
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
    5    CONTINUE
         CALL FONDEF(M,CFON,IFON,ICODE)
         IF ( ICODE ) 7,6,5
    6    J = INDEX( 'XYZ',CFON(1:1) )
         IF ( J .EQ. 0 ) GO TO 5
         READ ( CFON(2:3) , '(I2)') K
         M( IACOU + 3 * ( K-1 ) + J - 1 ) = IFON
         GO TO 5
    7    CONTINUE
      END IF
      END
