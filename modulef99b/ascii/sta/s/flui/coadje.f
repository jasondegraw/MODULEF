       SUBROUTINE COADJE (M,NADJ,NADJE)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
       INTEGER M(*),NADJ(2,*),NADJE(4,*),NO(9),NP(4),NR(9)
       DOUBLE PRECISION C(2,4)
       COMMON /ALNOPO/NENOPO,NCNOP(3,6)
       NE=M(NCNOP(2,3)+4)
       NE1=NE+1
       I5=NCNOP(2,6)
       DO 10 IE=1,NE
        CALL CLNOPD (M,M,I5,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
        DO 10 J=5,8
         JE=NADJ(1,NO(J))
         IF(JE.EQ.IE) JE=NADJ(2,NO(J))
         IF(JE.EQ.NE1) JE=0
          NADJE(J-4,IE)=JE
   10  CONTINUE
      END
