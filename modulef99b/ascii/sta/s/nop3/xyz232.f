      SUBROUTINE XYZ232(M,I,N,X2,Y2,Z2,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UNE FONCTION XYZ23 ( APPELE PAR MA2D3D VIA AAMA2D3D )
C     FOURNIE PAR L'UTILISATEUR DANS LES DONNEES
C     DANS CE S.P., M EST UN PARAMETRE DE DIMENSION INCONNUE
C ** Z2 N'EST PAS UTILISE POUR L'INSTANT
C    IL SERA UTILISE QUAND FON4RR SERA DISPONIBLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG PL. GEORGE INRIA 1984
C ......................................................................
      DIMENSION M(*)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NPAR(3)
C
      IF (I.LE.0 .OR. I.GT.LCOU/3) THEN
         WRITE(IINFO('I'),*) ' XYZ231: NUMERO DE COURBE = ',I,
     +   ' <= 0 OU > ',LCOU
         STOP
      END IF
      ICOU  = IACOU+3*(I-1)
C
      RN = FLOAT(N)
      IFON = M(ICOU )
      ICOMP = 1
      IF (IFON.LT.0) GO TO 1
      CALL FON3RR(M,IFON,RN,X2,Y2,X,ICODE)
      IFON = M(ICOU + 1 )
      ICOMP = 2
      IF (IFON.LT.0) GO TO 1
      CALL FON3RR(M,IFON,RN,X2,Y2,Y,ICODE)
      IFON = M(ICOU + 2 )
      ICOMP = 3
      IF (IFON.LT.0) GO TO 1
      CALL FON3RR(M,IFON,RN,X2,Y2,Z,ICODE)
      IF (ICODE.NE.0) STOP
      RETURN
    1 WRITE(IINFO('I'),*) ' XYZ231: COURBE NUMERO ',ICOMP,' NON DEFINIE'
      STOP
      END
