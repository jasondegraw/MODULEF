      SUBROUTINE FASTPG(NG,IG,NUM,LVL,NS,NPE,LMAX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. FASTPG
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECONSTITUTION DE L'EVOLUTION DU FRONT POUR LE CALCUL
C       DES RESULTATS.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LUCIEN MARRO ; SNIAS CANNES (93) 47 96 00 POSTE 1428
C ......................................................................
      DIMENSION NG(*),NS(*),IG(*),NUM(*),LVL(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
       COMMON/UTIL/ N,NIVD,LMAX1,IDELTA,ICONT,INSTAB,MULT,IFORT,
     +              NUMST,NIVO(50)
      COMMON /TRAVA1/ IFILL1(29),IMPRE,IFILL2(3)
   10 FORMAT (/' RMS WAVEFRONT:   ',F10.3
     +        /' MAX WAVEFRONT:   ',I10
     +        /' PROFIL EFFICACE: ',I10)
C
C
      DO 100 I=1,N
      NOD=NUM(I)
      LVL(NOD)=I
  100 CONTINUE
      DO 150 J=1,N
      NS(J)=LVL(J)
      LVL(J)=0
  150 CONTINUE
      NPE=0
      MRSWAF=0
      LNIV=0
      LMAX=0
C
      DO 200 JP=1,N
      NI=NS(JP)
      NNI=IG(NI)
      INI=IG(NI+1)-1
      ICO=0
      DO 90 J=NNI,INI
      NOD=NG(J)
      IF (LVL(NOD).NE.0) GO TO 90
      LVL(NOD)=1
      ICO=ICO+1
   90 CONTINUE
C
      LNIV=LNIV+ICO-1
      IF (LNIV.GT.LMAX) LMAX=LNIV
      MRSWAF=LNIV*LNIV+MRSWAF
      NPE=NPE+LNIV
  200 CONTINUE
      RMSWAF=FLOAT(MRSWAF)
      RMSWAF=RMSWAF/N
      RMSWAF=SQRT(RMSWAF)
      IF (IMPRE.GT.2) WRITE (IMPRIM,10) RMSWAF,LMAX,NPE
      END
