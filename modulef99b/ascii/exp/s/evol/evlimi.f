      SUBROUTINE EVLIMI(M,NFBDCL,NIVO,VTG,MU,NCODST,XMAT,F,NPAS,NDSM,
     +                    NTDL)
C  ..............................................................
C   BUT  : PRISE EN COMPTE DES CONDITIONS LIMITES
C   ---   ->  SUR LE SECOND MEMBRE F (NIVO=1)
C         ->  SUR LA MATRICE XMAT (NIVO=0 OU 4)
C          VTG  SELON NIVO ( 1. OU TRES GRAND)
C  ..............................................................
C    P.L. GEORGE   .   INRIA  .  MAI  1982
C  ..............................................................
      DIMENSION M(*),MU(*),XMAT(*),F(*)
      COMMON/ALBDCL/NEBDCL,NBDC0,IABDC0,LBDC0,NBDC1,IABDC1,LBDC1,
     +                     NBDC2,IABDC2,LBDC2,NBDC3,IABDC3,LBDC3,
     +                     NBDC4,IABDC4,LBDC4,NBDC5,IABDC5,LBDC5,
     +                     NBDC6,IABDC6,LBDC6
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON/EVPBEV/LBDPDL
C
      IMPRE = 0
      NOPFI = M(IABDC2+3)
      NCLRL = M(IABDC2+2)
      IF (NPAS .EQ. 0) GO TO 2
      IF (NOPFI .EQ. 0) GO TO 2
      NCART = M(IABDC2+1)
      DO 1 K=1,NCART
         BACKSPACE NFBDCL
    1 CONTINUE
    2 CONTINUE
      CALL CLBD1R(M,NFBDCL,M(IABDC2),M(IABDC3),M(IABDC4),MU,
     +            XMAT,F,IMPRE,IABDC4,VTG,NDSM,NIVO,NTDL,
     +            LBDPDL,NCODST)
      IF (NCLRL .EQ. 0) GO TO 3
      CALL CLBRLR(M,M(IABDC2),M(IABDC5),M(IABDC6),IABDC6,
     +            NCLRL,NFBDCL,NOPFI,NDSM,NTDL,LBDPDL,IMPRE,
     +            NIVO,NCODST,VTG,MU,XMAT,F,XMAT,XMAT,F,NMA)
    3 CONTINUE
      END
