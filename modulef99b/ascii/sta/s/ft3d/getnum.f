      SUBROUTINE GETNUM(OUTEXT,X,Y,R,I,BOOL,ITYP,ICONT,MINI,MAXI
     +  ,MINR,MAXR)
      CHARACTER*(*)OUTEXT
      INTEGER ITYP,ICONT,MINI,MAXI
      REAL X,Y,R,MINR,MAXR
      LOGICAL BOOL
c---------------------------------------------------------------
      include 'data_f3d.ins'
      INTEGER IT1(1),IT2(2),IT3(3),NBCOUT,I
      REAL T3(3),XX,YY,A,B,C,D
          
      NBCOUT=MIN(LEN(OUTEXT),255)
      A=(ONTOI(1)-ONTOI(2))/(WITHNI(1)-WITHNI(2))
      B=ONTOI(1)-WITHNI(1)*A
      C=(ONTOI(3)-ONTOI(4))/(WITHNI(3)-WITHNI(4))
      D=ONTOI(3)-WITHNI(3)*C
      XX=A*X+B
      YY=C*Y+D
      IT1(1)=NBCOUT
      IT2(1)=ITYP
      IT2(2)=ICONT
      IF(ICONT.NE.0)THEN
        IF(ITYP.EQ.0)THEN
C         ENTIER
          IT3(1)=MINI
          IT3(2)=MAXI
        ELSEIF(ITYP.EQ.1)THEN
C         REEL
          T3(1)=MINR
          T3(2)=MAXR
        ENDIF
      ENDIF
C     INIT POUR VALEURS PAR DEFAUT
      IF(ITYP.EQ.0)THEN
        IT3(3)=I
      ELSEIF(ITYP.EQ.1)THEN
        T3(3)=R
      ELSEIF(ITYP.EQ.2)THEN
        IF(BOOL)THEN
          IT3(3)=0
        ELSE
          IT3(3)=1
        ENDIF
      ENDIF
      CALL ITRCTG(6,XX,YY,T3,IT1,IT2,IT3,OUTEXT)
      IF(ITYP.EQ.0)THEN
C       ENTIER
        I=IT3(3)
      ELSEIF(ITYP.EQ.1)THEN
        R=T3(3)
C       REEL
      ELSEIF(ITYP.EQ.2)THEN
C       BOOL
        BOOL=IT3(3).EQ.0
      ENDIF
      END
