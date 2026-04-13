      FUNCTION DIREC1(M,I,J,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UNE FONCTION DIRECT
C     FOURNIE PAR L'UTILISATEUR DANS LES DONNEES
C     DANS CE S.P., M EST UN PARAMETRE DE DIMENSION INCONNUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NPAR(3)
      COMMON /DAPRES/ NDSD,NDIM,NNR,NBRE
C
      IF(I.GT.NDIM.OR.J.GT.NDSD.OR.J.EQ.0) THEN
         WRITE(IINFO('I'),*) ' DIRECT: NUMERO DE COURBE = ',I,J,
     +   ' INCORRECT'
         STOP
      END IF
      ICOU=IACOU+NDIM*(NDSD+NNR)+NBRE+(J-1)*NDIM+I-1
C
      IFON = M(ICOU )
      IF (IFON.LT.0) THEN
         WRITE(IINFO('I'),*) ' DIRECT: COURBE NUMERO ',
     +      I,J,' NON DEFINIE'
         STOP
      END IF
      CALL FON3RR(M,IFON,X,Y,Z,PP,ICODE)
      DIREC1 = PP
      IF (ICODE.NE.0) STOP
      END
