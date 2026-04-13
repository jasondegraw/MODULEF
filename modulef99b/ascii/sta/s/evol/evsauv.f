      SUBROUTINE EVSAUV(M,XM,NFBS,NIBS,ECB,NCBS,ICBS,NTITA,NPAGE,
     +                  NOMT,LT,IATR,NTDL)
C  ...............................................................
C  SUBROUTINE EVSAUV
C  ...............................................................
C BUT : SAUVEGARDER LES PREMIERS TABLEAUX SUR LE FICHIER NFBS
C       DE NIVEAU NIBS.REMPLIR LE TABLEAU DE NOM NOMT A PARTIR DU
C       TABLEAU DE REFERENCE D ADRESSE IATR DANS M. LA S.D.S B
C       AURA NPAGE PAGES.
C  ...............................................................
C  P.L. GEORGE .  INRIA  OCTOBRE 1980
C  ...............................................................
      CHARACTER*4 CHAR4
      CHARACTER*(*) NTITA
      DIMENSION M(*),XM(*),NZB(16)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,NN1(1020)
      COMMON/TRAVA1/NX(28),IFIL(5)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (NEB,NZB(1))
C
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      NTB0=M(IAB0+31)
      NTBS=NTB0+1
      M(IAB0+31)=NTBS
      IA=IAB1
      L=LB1
      CALL TUER(CHAR4(NB1),M)
      IAB1=0
      LB1 = 22 * NTBS
      CALL READRE(1,CHAR4(NB1),IAB1,LB1,M,NR)
      IF (IAB1.EQ.IA) GO TO 1
      CALL TRTATA(M(IA),M(IAB1),L)
    1 CONTINUE
      IA=IAB1-1+22*NTB0
      IAT=0
      CALL READRE(2,CHAR4(NOMT),IAT,LT,M,NR)
      M(IA+1)=NOMT
      M(IA+2)=IAT
      M(IA+3)=LT
      M(IA+4)=2
      CALL TRCHTA(NTITA, M(IA+5), 18)
      M(IAB2+7)=NPAGE
      DO 3 J=1,LT
      XM(IAT+J-1)=XM(IATR+J-1)
    3 CONTINUE
      LB4=MAX0(LB4,NTDL)
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,NMOB)
      END
