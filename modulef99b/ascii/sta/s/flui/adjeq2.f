      SUBROUTINE ADJEQ2 (M,NADJ,IPE)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      DIMENSION M(*),NADJ(2,*),NO(9),NP(4),NR(9),IPE(*)
      DOUBLE PRECISION C(8)
      COMMON /ALNOPO/LENOPO,NOPO0,IANOP0,LNOPO0,NOPO1,IANOP1,LNOPO1
     +                     ,NOPO2,IANOP2,LNOPO2,NOPO3,IANOP3,LNOPO3
     +                     ,NOPO4,IANOP4,LNOPO4,NOPO5,IANOP5,LNOPO5
      NE =M(IANOP2+4)
      NOE=M(IANOP2+14)
      DO 1 I=1,NOE
       NADJ(1,I)=NE+1
    1  NADJ(2,I)=NE+1
      IA5=IANOP5
      DO 10 IE=1,NE
       IPE(IE)=IA5
       CALL CLNOPD (M,M,IA5,NCGE,NDSDE,NOO,NO,NPO,NP,C,NR)
       DO 10 J=5,8
        INOE=NO(J)
        IF(NADJ(1,INOE).EQ.NE+1) THEN
          NADJ(1,INOE)=IE
        ELSE
          NADJ(2,INOE)=IE
        END IF
   10  CONTINUE
      END
