      FUNCTION VALCL1(M,ICOU,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UNE FONCTION VALCL OU VALCLD
C     FOURNIE PAR L'UTILISATEUR DANS LES DONNEES
C     DANS CE S.P., M EST UN PARAMETRE DE DIMENSION INCONNUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 508
C ......................................................................
      DIMENSION M(*)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NPAR(3)
C
C IFON = INDICE DE LA FONCTION DECRIVANT LE BLOCAGE NUMERO ICOU
      IF (ICOU.LE.0 .OR. ICOU.GT.LCOU) THEN
         WRITE(IINFO('I'),*) ' VALCL1: NUMERO DE FONCTION = ',ICOU,
     +   ' <= 0 OU > ',LCOU
         STOP
      END IF
      IFON = M(IACOU-1+ICOU)
      IF (IFON.LT.0) THEN
         WRITE(IINFO('I'),*) ' VALCL1: FONCTION NUMERO ',ICOU,
     +   ' NON DEFINIE'
         STOP
      END IF
C
C CALCUL DE LA FONCTION D'INDICE IFON
      CALL FON3RR(M,IFON,X,Y,Z,R,ICODE)
      VALCL1 = R
      IF (ICODE.NE.0) STOP
      END
