          SUBROUTINE COMA0(M,XM,NDSD,ICODEL,ICO1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  COMA0 :   CALCUL DE ICO1      ( COMACO )
C  -----
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),XM(*),ICODEL(*)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      EPS = 1.E-4
      DO 1 NDS=1,NDSD
         I3 = ICHAR4('    ')
         DO 1 I=1,16
            I1 = ICODEL(2*(I-1)+1+32*(NDS-1))
            I2 = ICODEL(2*I+32*(NDS-1))
            IF ( I1 .EQ. I3  .AND.  I2 .EQ. I3 ) GO TO 1
            ID2 = I/2
            IR  = 2*ID2 - I
            IF ( IR .EQ. 0 ) GO TO 3
    1 CONTINUE
    2 ICO1 = 1
      RETURN
C    UN ELEMENT EST COURBE : ICO1 = 2 OU 3
    3 NTYELM = M(IAMAI2+2)
      DO 5 I=1,NTYELM
         NNO =  M(IAMAID+I-1)
         NPO =  M(IAMAIE+I-1)
         NCGE = M(IAMAIC+I-1)
         NSEL = NBSOME(NCGE)
         IF ( NNO .NE. NPO ) GO TO 6
         IF ( NPO .EQ. NSEL ) GO TO 2
C       NNO=NPO TEST DES COORDONNEES
         IAP  = IAMAIJ+M(IAMAIH+I-1)
         IAP  = M(IAP)+IAMAIK
         IAN  = IAMAIJ+M(IAMAIG+I-1)
         IAN  = M(IAN)+IAMAIK
         NDIM = M(IAMAI2)
         LAR  = NPO*NDIM
         DO 4 IN=1,LAR
            IF ( ABS(XM(IAP+IN-1)-XM(IAN+IN-1)) .GT. EPS ) GO TO 6
    4    CONTINUE
    5 CONTINUE
      ICO1 = 3
      RETURN
    6 ICO1 = 2
      END
