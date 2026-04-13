      FUNCTION PRESS1(M,I,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UNE FONCTION PRESS
C     FOURNIE PAR L'UTILISATEUR DANS LES DONNEES
C     DANS CE S.P., M EST UN PARAMETRE DE DIMENSION INCONNUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NPAR(3)
      COMMON /DAPRES/ NDSD,NDIM,NNR,NBRE
C
      IF (I.LE.0.OR.I.GT.(LCOU-NDIM*(NNR+NDSD))) THEN
         WRITE(IINFO('I'),*) ' PRESS: NUMERO DE COURBE = ',I,
     +   ' INCORRECT'
         STOP
      END IF
      ICOU  = IACOU+NDIM*(NDSD+NNR)+I-1
C
      IFON = M(ICOU )
      IF (IFON.LT.0) THEN
         WRITE(IINFO('I'),*) ' PRESS: COURBE NUMERO ',I,' NON DEFINIE'
         STOP
      END IF
      CALL FON3RR(M,IFON,X,Y,Z,PP,ICODE)
      PRESS1 = PP
      IF (ICODE.NE.0) STOP
      END
