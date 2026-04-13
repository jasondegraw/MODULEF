      SUBROUTINE F2D3D1(M,X2,Y2,X,Y,Z,NTRANS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UNE FONCTION F2D3D ( APPELE PAR TN2D3D VIA AATN2D3D )
C     FOURNIE PAR L'UTILISATEUR DANS LES DONNEES
C     DANS CE S.P., M EST UN PARAMETRE DE DIMENSION INCONNUE
C  NTRANS : TYPE DE LA TRANSFORMATION
C           NTRANS = 3 TRANSFORME UN MAILLAGE 2D EN 3D
C           NTRANS = 2 TRANSFORME UN MAILLAGE 2D EN 2D
C           NTRANS = 1 TRANSFORME UN MAILLAGE 1D(FAUX) EN 2D
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG PL. GEORGE INRIA 1984
C ......................................................................
      DIMENSION M(*)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NPAR(3)
C
      IFON = M(IACOU )
      IF (NTRANS .EQ. 1) Y2 = 0
      CALL FON2RR(M,IFON,X2,Y2,X,ICODE)
      IF (ICODE.NE.0) STOP
      IFON = M(IACOU + 1 )
      CALL FON2RR(M,IFON,X2,Y2,Y,ICODE)
      IF (ICODE.NE.0) STOP
      IF (NTRANS .NE. 3) RETURN
      IFON = M(IACOU + 2 )
      CALL FON2RR(M,IFON,X2,Y2,Z,ICODE)
      IF (ICODE.NE.0) STOP
      END
