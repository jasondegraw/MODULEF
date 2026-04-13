      SUBROUTINE FANOP3 (M,NG4,LG4,NF,NT,NQ,NFF,K,IERR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P. FANOP3
C                         -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CONSTRUIRE LES FACES D'UNE TRIANGULATION TRIDIM
C -----
C
C PARAMETRES D'ENTREE :
C ---------------------
C COMMON /ALNOPO/
C LG4       : LONGUEUR MAXI DE NG4
C
C PARAMETRES DE SORTIE :
C ----------------------
C NG4       : (IF,NBAF,(ISF(I),I=1,|NBAF|),NR, IF=1,NF)
C IF        : NUMERO DE LA FACE
C ABS(NBAF) : NOMBRE DE'ARETES OU DE SOMMETS DE LA FACE
C                      SI NBAF <0 ALORS LA FACE EST INTERNE
C ISF(I)    : NUMERO DES SOMMETS DE LA FACES
C NR        : NUMERO DE REFERENCE DE LA FACE
C LG4       : LG DE NG4
C NF        : NB DE FACES
C NT        : NB DE FACES TRIANGULAIRE
C NQ        : NB DE FACES QUANDRANGULAIRE
C K         : INDICATEUR DE POINTS (K(I)=0 <=> POINT I INTERNE)
C NFF       : NB DE FACES FRONTIERE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F HECHT     INRIA         16/02/1983
C ....................................................................
      DIMENSION M(*),NG4(*),K(*)
      DIMENSION C(24),NO(100),NP(8),NR(26),KF(4)
      DIMENSION KPF(3),NLF(4,15)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/IYZZY(29),IMPRE,IFFIL(3)
      COMMON /ALNOPO/ NENOPO,NCNOPO(3,6)
      DATA NLF /1,3,2,0, 1,4,3,0, 1,2,4,0, 2,3,4,0,
     +          1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5,
     +          1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,4,8,7/
      DATA KPF/0,4,9/
 1000  FORMAT('NB ELE =',I5,' NCGE =',I2,' NDSDE =',I5)
 1500  FORMAT(5X,I2,' SOMMET DE LA FACE ',I2,' = ',4(I5,1X))
 2700  FORMAT (10X,' FACE INTERNE DEFINIE EN ',I9)
 3000  FORMAT (15X,' POINTEUR 1 ET 2 (IP,IPP)',2(1X,I9),' ISMAX ',I9)
 7000   FORMAT (10X,' CREATION DE LA FACE ',I6,' DEFINIE EN ',I9)
 8000   FORMAT(15X,'INITIALISATION POINTEUR FACE',I6,' ISMAX',I6)
 3300  FORMAT(//
     +' NB FACES               = ',I9,' NB FACES FRONTIERES      = ',I9/
     +' NB FACES TRIANGULAIRES = ',I9,' NB FACES QUADRANGULAIRES = ',I9/
     +  1X,19('++++')/)
 3301  FORMAT(1X,I7,' | ',I8,' | ',I7,' | ',I4,' |',8(1X,I5))
 3302  FORMAT(2(1X,19('++++')//),
     + ' NO FACE | POINTEUR | NB ARET | NREF | SOMMET DE LA FACE'/
     + 1X,19('----'))
 3303  FORMAT(1X,19('++++')//)
10010  FORMAT(/' FANOP3: ERREUR POINTEUR DANS LA RECHERCHE DE FACE'/
     +          ' STOP')
20010  FORMAT(/' FANOP3: ERREUR FACE N''AYANT PAS 3 OU 4 SOMMETS'/
     +          ' STOP')
30010  FORMAT(/' FANOP3:    PLACE MEMOIRE INSUFFISANTE '///)
      IERR=0
      I2 = NCNOPO(2,3)
      NE = M(I2+4)
      NS = M(I2+21)
      I4 = NCNOPO(2,5)
      I5 = NCNOPO(2,6)
      J4=0
      NF=0
      NT=0
      NQ=0
      NFF=0
      DO 10 I=1,NS
      K(I)=0
   10 CONTINUE
      DO 100 IE=1,NE
       CALL CLNOPO (M,M,I2,I4,I5,NCGE,NDSDE,NNO,NO,NPO,NP,C,NR)
       NBFE=NCGE-1
       IF(IMPRE.LE.-4) WRITE (IMPRIM,1000) IE,NCGE,NDSDE
       IF(NBFE.LE.3.OR.NBFE.GE.7) GOTO 100
       IPF=KPF(NCGE-4)
       IPR=10+5*(NCGE-5)
       DO 90 IBFE=1,NBFE
C
C         DEFINITION DES SOMMETS DE LA FACE IBFE DE L'ELEMENT IE
C          PAR KF(LKF)
C
       NRF=NR(IPR+IBFE)
       IPF=IPF+1
       KF(4)=0
       LKF=4
       IF(NLF(4,IPF).EQ.0) LKF=3
       DO 15 IS=1,LKF
        KF(IS)=NP(NLF(IS,IPF))
   15   CONTINUE
        IF(IMPRE.LE.-5) WRITE (IMPRIM,1500) LKF,IBFE,(KF(I),I=1,LKF)
C
C       RECHERCHE DE LA FACE DANS LES FACES DEJA CONSTRUITES
C
C    REMARQUE POUR ACCELERER LA RECHECHE,LES FACES DE MEMES
C    PLUS GRAND NUMEROS (ISMAX) SONT LIEES AVEC IP ET IPP
C
       ISMAX=MAX(KF(1),KF(2),KF(3),KF(4))
       IP=K(ISMAX)
       IPP=IP-1
   20  IF(IP.EQ.0) GOTO 40
       IF(IP.LE.IPP) GOTO 10000
       IF(IP.LT.0.OR.IP.GT.LG4)    GOTO 10000
       LLF=NG4(IP+1)
C
C    COMPARAISON DE 2 FACE 'KF(I) ,I=1,LKF' 'M(IP+1+I) ,I=1,LKF'
C    GOTO 30 => LES FACES SONT DIFFERENTES
C
       IF(LLF.LT.0  )  GOTO 30
       IF(LLF.NE.LKF)  GOTO 30
       IPDEB=IP+2
       IPFIN=IP+1+LKF
       DO 27 IIK=1,LKF
        DO 24 JJL=IPDEB,IPFIN
         IF(NG4(JJL).EQ.KF(IIK)) GOTO 27
   24    CONTINUE
         GOTO 30
   27    CONTINUE
C
C      LES FACES SONT IDENTIQUES DONC ELLE EST INTERNE
C
       NFF=NFF-1
       NG4(IP+1)=-LLF
       IF(IMPRE.LE.-6) WRITE (IMPRIM,2700) IP
       GOTO 90
   30  CONTINUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++
C    RECHERCHE DE LA FACE SUIVANT AYANT COMME
C    PLUS GRANDS NUMEROS ISMAX
C
       IPP=IP
       IP=NG4(IP)
       IF(IMPRE.LE.-10) WRITE (IMPRIM,3000) IP,IPP,ISMAX
       GOTO 20
   40  CONTINUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++
C   LA FACE N'EXITAIT PAS DONC ON LA CREE
C
       NF=NF+1
       NFF=NFF+1
       IF(LKF.EQ.3) GOTO 50
       IF(LKF.NE.4) GOTO 20000
       NQ=NQ+1
       GOTO 60
   50  CONTINUE
       NT=NT+1
   60  CONTINUE
       IF(LG4.LT.J4+3+LKF) GOTO 30000
       J4=J4+1
       IP=J4
       NG4(J4)=0
       J4=J4+1
       NG4(J4)=LKF
       DO 70 ISF=1,LKF
        J4=J4+1
        NG4(J4)=KF(ISF)
   70   CONTINUE
        J4=J4+1
        NG4(J4)=NRF
        IF(IMPRE.LE.-6) WRITE (IMPRIM,7000) NF,IP
        IF(IPP.EQ.-1) GOTO 80
        NG4(IPP)=IP
        GOTO 90
   80   CONTINUE
        K(ISMAX)=IP
        IF(IMPRE.LE.-10) WRITE (IMPRIM,8000) NF,ISMAX
   90   CONTINUE
  100   CONTINUE
       DO 110 IS=1,NS
  110   K(IS)=0
       IP5=0
       DO 200 JF=1,NF
       IP5=IP5+1
       NG4(IP5)=JF
       NBSF=NG4(IP5+1)
       IF(NBSF.LE.0) GOTO 150
       IDE=IP5+2
       IFI=IP5+1+NBSF
       DO 140 ISF=IDE,IFI
        K(NG4(ISF))=1
  140  CONTINUE
  150  CONTINUE
       IP5=IP5+IABS(NG4(IP5+1))+2
  200  CONTINUE
       LG4=J4
       IF(IMPRE.GT.-2) RETURN
       WRITE (IMPRIM,3300) NF,NFF,NT,NQ
       J4=0
       IF (IMPRE .GT. -3) RETURN
       WRITE (IMPRIM,3302)
       DO 400 JF=1,NF
        IP=J4+1
        NOF=NG4(IP)
        J4=J4+2
        NBAF=NG4(J4)
        II1=J4+1
        II2=J4+IABS(NBAF)
        J4= II2+1
        WRITE (IMPRIM,3301) NOF,IP,NBAF,NG4(J4),(NG4(I),I=II1,II2)
  400  CONTINUE
       WRITE (IMPRIM,3303)
       RETURN
10000  CONTINUE
       WRITE (IMPRIM,10010)
       STOP
20000  CONTINUE
       WRITE (IMPRIM,20010)
       STOP
C
30000  CONTINUE
       IERR=1
       END
