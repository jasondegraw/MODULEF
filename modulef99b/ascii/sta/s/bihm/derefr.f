      SUBROUTINE DEREFR(M,XM,NFMPLR,NIVMPL,NFB,NIVB,NFBS,NIVBS,
     +                 NIVO)
C *******************************************************
C  BUT:
C  ---
C   RESOLUSION DE SYSTEMES LINAIRES TRIANGULAIRES
C   LA MATRICE DU SYSTEME EST SYMETRIQUEET PLEINE
C
C
C ...................................................................
C ..................................................................
C    LES PARAMETRES :
C    --------------
C     M,XM   : SUPER TABLEAU
C     NF.... : NUMERO DE SUPPORT DE LA S.D ....
C     NI.... : NUMERO DE NIVEAU DE LA S.D ....
C     NIVO   : 1 DESCENTE SEULEMENT
C              2 REMONTEE SEULEMENT
C              3 DESCENTE ET REMONTEE
C ------------------------------------------------------
C PROGRAMMEUR:MARINA VIDRASCU   *** IRIA ***
C -1978-
C ----------------------------------------------------------------
C    DESCENTE ET REMONTEE D'UN SYSTEME DE MATRICE PLEINE,SYMETRIQUE
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),NZB(16),NZMPLR(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALMPLR/NEMPLR,NMPL1,IAMPL1,LMPL1,
     +                     NMPL0,IAMPL0,LMPL0,
     +                     NMPL2,IAMPL2,LMPL2,
     +                     NMPL3,IAMPL3,LMPL3,
     +                     NMPL4,IAMPL4,LMPL4,
     +                     NMPLR,IAMPLR,LMPLR
      COMMON/ALB/NEB,NB1,IAB1,LB1,
     +                NB0,IAB0,LB0,
     +               NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,
     +               NB,IAB,LB
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,
     +NTYTAB(204),NTAB(204),IATAB(204),LTAB(204),NPERMU(204)
      EQUIVALENCE(NEB,NZB(1)),(NEMPLR,NZMPLR(1))
 1000 FORMAT('1',132('$')/' M O D U L E  D E R E F R :',
     +       20A4/133('$')//)
 1002 FORMAT(' ERREUR:IL N Y A PAS DE MATRICE DANS LA S.D MPLR'/)
 1001 FORMAT(' ERREUR:LE NB DE NOEUDS EST ',I5,'DANS B'
     +      ,I5,'DANS MPLR')
C
      IF(IMPRE.NE.0) WRITE (IMPRIM,1000) (NX(I),I=1,20)
C
C  ADRESSER LA S.D MPLR
C  --------------------
      CALL SDREST(M,'MPLR',NFMPLR,NIVMPL,NZMPLR,19,              NCMPLR,
     +            ICMPLR)
      IF(M(IAMPL2+6).EQ.1) GO TO 100
      WRITE (IMPRIM,1002)
      STOP
  100  CONTINUE
      IF(NFMPLR.GT.0) READ(NFMPLR) LE,(M(IAMPLR+I-1),I=1,LE)
      NOEFF=M(IAMPL2+4)
C
C  ADRESSER LA S.D B
C  ------------------
      CALL SDREST(M,'B   ',NFB,NIVB,NZB,16,NCB,IACB)
      IF(NFB.GT.0) READ(NFB)LE,(M(IAB+I-1),I=1,LE)
      LOB=LB
      NDCC=M(IAB2+2)
      IF(M(IAB2+6).EQ.NOEFF) GO TO 40
      WRITE (IMPRIM,1001) M(IAB2+6),NOEFF
      STOP
   40 CONTINUE
      NTY=M(IAB2)
      IF(NIVB.EQ.NIVBS)GO TO 10
      CALL COPISD(M,'B   ',4,NIVB,NCB,IACB,NIVBS,NCBS,IACBS)
      CALL INICSD(M,'B   ',NIVBS,NZB,16,NCBS,IACBS)
      CALL READRE(NTY,CHAR4(NB),IAB,LOB,M,N)
      GO TO 30
   10 NCBS=NCB
      IACBS=IACB
   30 CALL TYPMOT(NTY,NBREMO)
      GO TO(101,102),NBREMO
  101 CALL DERF1R(M(IAMPLR),M(IAB),NOEFF,NIVO,NDCC)
      GO TO 103
  102 CALL DERF1D(M(IAMPLR),M(IAB),NOEFF,NIVO,NDCC)
  103  CONTINUE
C
C SAUVEGARDER LA S.D B SI NECESSAIRE
C -------------------------------
      CALL SDSAUV(M,'B   ',NFBS,NIVBS,NZB,16,NCBS,IACBS,NMEB)
      IF(NFBS.EQ.0) RETURN
      LE=NOEFF*NBREMO
      WRITE(NFBS) LE,(M(IAB+I-1),I=1,LE)
      NEB=NEB+1
   12 RETURN
      END
