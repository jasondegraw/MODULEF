      SUBROUTINE  VERTI(IA,XO,YO,ZO,XR,YR,ZR)
      REAL XO,YO,ZO,XR,YR,ZR
      INTEGER IA

      COMMON/F3DUM/DUMMAT(4,4)
      REAL DUMMAT
      EXTERNAL ATANG
      REAL ATANG
      REAL IN,P1(4),P2(4),DUMMY
      REAL PI
      DATA PI/3.141592653/
C
      IN=SQRT((XO-XR)**2+(YO-YR)**2+(ZO-ZR)**2)/10.
      P1(1)=XR
      P1(2)=YR
      P1(3)=ZR
      P1(4)=1.
      GOTO(2,3,4),IA
4     CONTINUE
C       OZ VERTICAL
        P1(3)=P1(3)+IN
        GOTO 1
3     CONTINUE
C       OY VERTICAL
        P1(2)=P1(2)+IN
        GOTO 1
2     CONTINUE
C       OX VERTICAL
        P1(1)=P1(1)+IN
1     CONTINUE
      P2(1)=XR
      P2(2)=YR
      P2(3)=ZR
      P2(4)=1.
      CALL LDMAT(DUMMAT)
      CALL  TRSFO1(P1,DUMMAT)
      CALL  TRSFO1(P2,DUMMAT)
      P1(1)=P1(1)-P2(1)
      P1(2)=P1(2)-P2(2)
      DUMMY=P1(1)
      DUMMY=PI/2.-ATANG(P1(2),DUMMY)
      CALL ROT(3,DUMMY)
      END
