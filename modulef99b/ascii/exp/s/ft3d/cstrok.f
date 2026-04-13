      SUBROUTINE CSTROK(MAXI,NBRES,X,Y,DELMIN,DELMAX)
      INTEGER MAXI,NBRES
      REAL X(MAXI),Y(MAXI),DELMIN,DELMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT : ENTREE D'UNE COURBE POINT PAR POINT AVEC UNE CONTRAINTE 
C        DE DISTANCE MIN ET MAX ENTRE 2 POINTS CONSECUTIFS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER IT1(2),IBID(2),IBID1(2),I
      REAL Z(2),A,B,C,D
C
      IF(WITHNI(1)-WITHNI(2).NE.0.)THEN
        A=(ONTOI(1)-ONTOI(2))/(WITHNI(1)-WITHNI(2))
        IF(A.EQ.0.)THEN
          CALL BUG3D(17)
          A=1.
        ENDIF
      ELSE
        CALL BUG3D(17)
        A=1.
      ENDIF
      B=ONTOI(1)-WITHNI(1)*A
      IF(WITHNI(3)-WITHNI(4).NE.0.)THEN
        C=(ONTOI(3)-ONTOI(4))/(WITHNI(3)-WITHNI(4))
        IF(C.EQ.0.)THEN
          CALL BUG3D(17)
          C=1.
        ENDIF
      ELSE
        CALL BUG3D(17)
        C=1.
      ENDIF
      D=ONTOI(3)-WITHNI(3)*C


      IT1(1)=MAXI
      IT1(2)=1
      Z(1)=DELMIN*A
      Z(2)=DELMAX*A
      CALL ITRCTG(4,X,Y,Z,IT1,IBID,IBID1,' ')
      NBRES=IBID(1)
      DO 1 I=1,NBRES
C        X(I)=MIN(MAX(X(I),ONTOI(1)),ONTOI(2))
C        Y(I)=MIN(MAX(Y(I),ONTOI(3)),ONTOI(4))
        X(I)=(X(I)-B)/A
        Y(I)=(Y(I)-D)/C
1     CONTINUE
      END
