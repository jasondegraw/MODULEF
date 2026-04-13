      SUBROUTINE SYMTRI(I,J)
      INTEGER I,J
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : SYMETRIE PAR RAPPORT A : I = 1 ORIGINE
C  ---                       I = 2 PLAN J ( 1 = XOY 2 = YOZ 3 = ZOX )
C                            I = 3 AXE  J ( 1 = OX  2 = OY  3 = OZ  )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3DUM/DUMMAT(4,4)
      REAL DUMMAT
      include 'data_f3d.ins'
C
      CALL MATUNI(DUMMAT)
      GOTO(1,2,3),I
1     CONTINUE
C     SYM/ORIGINE
      DUMMAT(1,1)=-1.
      DUMMAT(2,2)=-1.
      DUMMAT(3,3)=-1.
      GOTO 100
2     CONTINUE
C     SYM/PLAN
      GOTO(21,22,23),J
21    CONTINUE
C     XOY
      DUMMAT(3,3)=-1.
      GOTO 100
22    CONTINUE
C     YOZ
      DUMMAT(1,1)=-1.
      GOTO 100
23    CONTINUE
C     ZOX
      DUMMAT(2,2)=-1.
      GOTO 100
3     CONTINUE
C     SYM/AXE
      GOTO(31,32,33),J
31    CONTINUE
C     OX
      DUMMAT(2,2)=-1.
      DUMMAT(3,3)=-1.
      GOTO 100
32    CONTINUE
C     OY
      DUMMAT(1,1)=-1.
      DUMMAT(3,3)=-1.
      GOTO 100
33    CONTINUE
C     OZ
      DUMMAT(1,1)=-1.
      DUMMAT(2,2)=-1.
100   CONTINUE
      CALL PRDMAT(DUMMAT,MATSTK(1,1,INDSTK))
      END
