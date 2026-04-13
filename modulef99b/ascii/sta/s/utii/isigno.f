      FUNCTION ISIGNO(X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SP ISIGNO
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE SIGNE EN FONCTION DE X , Y , Z
C ---   SIGNE = +1 SI X > 0
C               OU SI X = 0 ET Y > 0
C               OU SI X = Y = 0 ET Z > 0
C               -1 SINON
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C ......................................................................
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' ERREUR ISIGNO : X=Y=Z=0 ')
      IF(X) 4,1,3
    1 IF(Y) 4,2,3
    2 IF(Z) 4,6,3
    3 ISIGNO = + 1
      GO TO 5
    4 ISIGNO = - 1
    5 RETURN
C
    6 WRITE (IMPRIM,100)
      STOP
      END
