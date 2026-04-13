      SUBROUTINE TESTI1(A1,A2,B1,B2,XX,YY,NCTRI,NOP5,COORD,NRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C       XX EST IL INTERIEUR A L INTERVALLE A1,A2
C       YY EST IL INTERIEUR A L INTERVALLE B1,B2
C   LE NOUVEAU SOMMET (XX,YY) EST IL INTERIEUR A L'UN DES TRIANGLES CREE
C   OUT :
C   ---
C   NRET : 0 SI PASSAGE O.K.  1 SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : PL GEORGE  INRIA 1983
C  ...................................................................
      DIMENSION NOP5(14,*),COORD(2,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/' %% ERREUR TESTI1 : ALGORITHME EN PERDITION  ',
     +/,' MODIFIEZ LES  SOMMETS INITIAUX ( VOIR DESSIN )',
     +/,' NOMBRE DE TRIANGLES ACTUELS ',I6/)
      NRET = 0
      IF (XX-A1) 1,2,2
    2 IF (XX-A2) 3,3,1
    3 IF (YY-B1) 1,4,4
    4 IF (YY-B2) 5,5,1
    5 NTRI = NCTRI-1
      IF (NTRI-1) 7,6,6
    6 DO 107 M=1,NTRI
      II=NOP5(5,M)
      X1=COORD(1,II)
      Y1=COORD(2,II)
      II=NOP5(6,M)
      X2=COORD(1,II)
      Y2=COORD(2,II)
      II=NOP5(7,M)
      X3=COORD(1,II)
      Y3=COORD(2,II)
      XB=(X1+X2+X3) / 3.
      YB=(Y1+Y2+Y3) / 3.
      C1=X2-X1
      C2=Y2-Y1
      S=(YB-Y1)*C1+(X1-XB)*C2
      D=(YY-Y1)*C1+(X1-XX)*C2
      IF(D*S)107,12,12
   12 C1=X3-X2
      C2=Y3-Y2
      S=(YB-Y2)*C1+(X2-XB)*C2
      D=(YY-Y2)*C1+(X2-XX)*C2
      IF(D*S)107,32,32
   32 C1=X1-X3
      C2=Y1-Y3
      S=(YB-Y3)*C1+(X3-XB)*C2
      D=(YY-Y3)*C1+(X3-XX)*C2
      IF(D*S) 107,1,1
  107 CONTINUE
      NRET = 0
    7 RETURN
    1 WRITE (IMPRIM,100) NCTRI
      NRET = 1
      END
