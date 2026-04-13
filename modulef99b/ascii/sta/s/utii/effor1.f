      FUNCTION EFFOR1(M,I,J,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UNE FONCTION EFFORT
C     FOURNIE PAR L'UTILISATEUR DANS LES DONNEES
C     DANS CE S.P., M EST UN PARAMETRE DE DIMENSION INCONNUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NPAR(3)
      COMMON /DAPRES/ NDSD,NDIM,NNR,NBRE
C
      JJ = -J
      IF(I.GT.NDIM.OR.J.GT.NNR.OR.J.EQ.0.OR.JJ.GT.NDSD) THEN
         WRITE(IINFO('I'),*) ' EFFORT: NUMERO DE COURBE = ',I,J,
     +   ' INCORRECT'
         STOP
      END IF
      IF(J.LT.0)ICOU=IACOU+NDIM*(-J-1)+I-1
      IF(J.GT.0)ICOU=IACOU+NDIM*(NDSD+J-1)+I-1
C
      IFON = M(ICOU )
      IF (IFON.LT.0) THEN
         WRITE(IINFO('I'),*) ' EFFORT: COURBE NUMERO ',
     +      I,J,' NON DEFINIE'
         STOP
      END IF
      CALL FON3RR(M,IFON,X,Y,Z,PP,ICODE)
      EFFOR1 = PP
      IF (ICODE.NE.0) STOP
      END
