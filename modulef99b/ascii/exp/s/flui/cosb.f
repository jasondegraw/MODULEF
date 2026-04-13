      SUBROUTINE COSB(M,NFB,NIVB,NTAB,NBBLOC,M2,NOE,NTYT,ND,NB31)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C ......................................................................
C ----------------------------------------------------------------------
C  PARAMETRES D ENTREE:
C      M:SUPER TABLEAU
C      NFB:INDICATEUR DE SUPPORT DE LA S.D B
C      NIVB:NUMEERO DE NIVEAU DE LA S.D B
C      NTAB:NOMBRE DE TABLEAUX A RAJOUTER DANS LA S.D.
C      NSTU:NOMBRE DE NOEUD
C ----------------------------------------------------------------------
C
      CHARACTER*4 CHAR4
      DIMENSION  M(*) ,NX(28),NZB(16)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALB/NEB,NB0,IAB0,LB0,   NB1,IAB1,LB1,
     +               NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,   NB4,IAB4,LB4
      EQUIVALENCE (NTITRE(1),NX(1))
     +            ,(NEB,NZB(1))
C   INITIALISER LE COMMON
C
      CALL INICSD(M,'B   ',NIVB,NZB,16,NCB,IACB)
      NMEB=0
C
C  PREMIER  TABLEAU
C
      LB0=32
      CALL  ADRESS(1,CHAR4(NB0),IAB0,LB0,M)
C
      DO 1  I=1,28
      M(IAB0+I-1)=NX(I)
    1 CONTINUE
      M(IAB0+28)=ICHAR4('B   ')
      M(IAB0+29)=NIVB
      M(IAB0+30)=0
      M(IAB0+31)=NTAB
C
C  LES TABLEAUX ASSOCIES
C
      IF(NTAB.NE.0) CALL COTASD(M,NTAB,NTAB,NB1,IAB1
     +                            ,LB1)
C
C  TABLEAU  B
C
      LB2=11
      CALL ADRESS(1,CHAR4(NB2),IAB2,LB2,M)
      M(IAB2)=NTYT
      M(IAB2+1)=2
      M(IAB2+2)=1
      M(IAB2+3)=M2
      M(IAB2+4)=1
      M(IAB2+5)=1
      M(IAB2+6)=NOE
      M(IAB2+7)=NBBLOC
      M(IAB2+8)=ND
      M(IAB2+9)=M2
      M(IAB2+10)=-1
C
      LB3=2
       CALL ADRESS(1,CHAR4(NB3),IAB3,LB3,M)
      M(IAB3)=0
      M(IAB3+1)=NB31
      NT4=NTYT-4
      IF(NT4.LE.0) NEPSIL=1
      IF(NT4.LE.2 .AND. NT4 .GT. 0) NEPSIL=2
      IF(NT4.GE.3) NEPSIL=4
      LB4 =M2*NEPSIL
C
      CALL SDSAUV(M,'B   ',NFB,NIVB,NZB,16,NCB,IACB,
     +                   NMEB)
      END
