      SUBROUTINE CONSMC (M)
C
C***********************************************************************
C     BUT : CONSTRUCTION DES S.D. MAIL ET COOR CORRESPONDANT A LA S.D.
C           NOPO D'ENTREE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL         AXISYM,FONINT,SDEX
      CHARACTER*4     NOMBIB
      INTEGER         M(*),NOLC(1)
      COMMON /ALNOPO/ NENOPO, NNOP0,IANOP0,LNOP0, NNOP1,IANOP1,LNOP1,
     .                        NNOP2,IANOP2,LNOP2, NNOP3,IANOP3,LNOP3,
     .                        NNOP4,IANOP4,LNOP4, NNOP5,IANOP5,LNOP5
      COMMON /CTFLOG/ CTFLO1,AXISYM,CTFLO2(13)
      COMMON /CTFINT/ CTFIN1,NMAT,CTFIN2(9)
      EXTERNAL        FFRONT
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1X,72(''&'')/'' CONSMC : CONSTRUC
     .TION DES S.D. MAIL ET COOR'')')
C
      CALL LIBLOG (AXISYM)
C
      NBLC   = 0
      NOLC(1) = 0
      NOMBIB = 'ELAS'
      NOMEL1 = ICHAR4 ('TRIA')
      NOMEL2 = ICHAR4 ('2P1D')
      IF (AXISYM)  NOMEL2 = ICHAR4 ('AP1D')
*
      CALL READRE (1,'**T0',IAICOD,4*NMAT,M,NSS)
      IDEC = IAICOD-1
*
      NDSD   = M(IANOP2+2)
      L      = 1
      DO 1 I=1,NDSD
      M(IDEC+L  ) = 1
      M(IDEC+L+1) = NOMEL1
      M(IDEC+L+2) = NOMEL2
      L           = L+3
      M(IDEC+L  ) = 0
    1 L           = L+1
*
      NTMAIL = 0
      NTCOOR = 0
      FONINT = .FALSE.
*
      CALL ANEMZO (M,1)
      CALL RETORN (M,1,NFNOPO,NINOPO,SDEX)
      CALL RETORN (M,3,NFMAIL,NIMAIL,SDEX)
      CALL RETORN (M,4,NFCOOR,NICOOR,SDEX)
      NFNOP1 = 0
      NFMAI1 = 0
      NFCOO1 = 0
C
      IMPRE  = IINFO ('BAVARD')
      CALL BAVARD (0)
      CALL COMAC2 (M,NDSD,NBLC,NOLC,NOMBIB,M(IAICOD),NFNOP1,NINOPO,
     .               NFMAI1,NIMAIL,NTMAIL,NFCOO1,NICOOR,NTCOOR,
     .               FONINT,FFRONT)
      CALL BAVARD (IMPRE)
C
      CALL TUER ('**T0',M)
      CALL ACABAM (M,1,0)
      CALL ACABAM (M,3,1)
      CALL ACABAM (M,4,1)
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'('' FIN DU MODULE CONSMC''/1X,
     .72(''&'')/)')
C
      END
