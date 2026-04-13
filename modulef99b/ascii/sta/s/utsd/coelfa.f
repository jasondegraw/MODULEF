      SUBROUTINE COELFA (M,IANOP2,IANOP4,IANOP5,NE,NG3,NG4,LG4,
     +                   NF,NT,NQ,K,NS,NFF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DETERMINER LE TABLEAU DES FACES D'UN MAILLAGE NOPO
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M         : SUPER-TABLEAU DE TRAVAIL
C  IANOP5    : ADRESSE DU TABLEAU NOP5 DANS M
C  NE        : NOMBRE D'ELEMENTS
C  NS        : NOMBRE DE SOMMETS ( POINTS )
C  LG4       : LONGUEUR MAXI DE NG4
C  K         : TABLEAU DE POINTEURS DE LONGUEUR NS
C  PARAMETRES DE SORTIE :
C  --------------------
C  NG3       : TABLEAU DE POINTEURS SUR LE TABLEAU DES FACES ( NG4 )
C              (NBFE,(IPF(I),I=1,NBFE),NR   ,IE=1,NE)
C       NBFE         NB DE FACE DE ELEMENT VOLUMIQUE IE
C       ABS(IPF(I))  POINTEUR DONNANT L'ADRESSE DE L'ENREGISTREMENT
C                      DE LA FACE I DE L ELEMENT IE DANS NG4
C                      SI IPF <0 LA NORMALE A LA FACE EST INTERNE
C       NR           NUMERO DE REFERENCE DE L'ELEMENT
C  NG4       : TABLEAU DES FACES
C       (IF,NBAF,(ISF(I),I=1,|NBAF|),NR, IF=1,NF)
C       IF           NUMERO DE LA FACE
C       ABS(NBAF)    NOMBRE D'ARETES OU DE SOMMETS DE LA FACE
C                      SI NBAF <0 ALORS LA FACE EST INTERNE
C       ISF(I)       NUMEROS DES SOMMETS DE LA FACE
C       NR           NUMERO DE REFERENCE DE LA FACE
C  LG4       : LONGUEUR DU TABLEAU NG4
C  NF        : NOMBRE DE FACES
C  NT        : NOMBRE DE FACES TRIANGULAIRES
C  NQ        : NOMBRE DE FACES QUADRANGULAIRES
C  NFF       : NOMBRE DE FACES FRONTIERES   
C  WARNING : LE NOMBRE DE SOMMETS NE DOIT PAS DEPASSE 100000
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - 1983
C ....................................................................
      DIMENSION M(*),NG3(*),NG4(*),K(NS)
      DIMENSION C(24),NO(100),NP(8),NR(26),KF(4),KPF(6),NLF(4,18)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/IYZZY(29),IMPRE,IFFIL(3)
      DATA NLF /1,2,0,0, 1,2,3,0, 1,2,3,4, 1,3,2,0, 1,4,3,0, 1,2,4,0,
     +          2,3,4,0, 1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5,
     +          1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,4,8,7/
      DATA KPF/0,1,2,3,7,12/
 1000 FORMAT(' NOMBRE D''ELEMENT : ',I6,' CODE NCGE : ',I2,
     +       ' NDSDE : ',I6)
 1500 FORMAT(5X,I2,' SOMMET DE LA FACE ',I2,' = ',4(I5,1X))
 2700 FORMAT(10X,' FACE INTERNE DEFINIE EN ',I9)
 3000 FORMAT(15X,' POINTEUR 1 ET 2 (IP,IPP)',2(1X,I9),' ISMAX ',I9)
 7000 FORMAT (10X,' CREATION DE LA FACE ',I6,' DEFINIE EN ',I9)
 8000 FORMAT(15X,'INITIALISATION POINTEUR FACE',I6,' ISMAX',I6)
 3300 FORMAT(//
     +' NB FACES               = ',I9,' NB FACES FRONTIERES      = ',I9/
     +' NB FACES TRIANGULAIRES = ',I9,' NB FACES QUADRANGULAIRES = ',I9/
     +  1X,19('++++')/
     + ' NO ELEM | POINTEUR | NB FACE | NREF | FACE DE L ELEMENT'/
     + 1X,19('----'))
 3301 FORMAT(1X,I7,' | ',I8,' | ',I7,' | ',I4,' |',8(1X,I5))
 3302 FORMAT(2(1X,19('++++')//),
     + ' NO FACE | POINTEUR | NB ARET | NREF | SOMMET DE LA FACE'/
     + 1X,19('----'))
 3303 FORMAT(1X,19('++++')//)
 9001 FORMAT(' %% ERREUR COELFA : POINTEUR DANS LA RECHERCHE DE FACE')
 9002 FORMAT(' %% ERREUR COELFA : FACES N''AYANT PAS 3 OU 4 ARETES')
 9003 FORMAT(' %% ERREUR COELFA : PLACE MEMOIRE INSUFFISANTE') 
C
      I5=IANOP5
      J3=0
      J4=0
      NF=0
      NT=0
      NL=0
      NQ=0
      NFF=0
      DO 10 I=1,NS
         K(I)=0
   10 CONTINUE
      NV = 0
      DO 100 IE=1,NE 
         DO 1 I=1,26 
            NR(I) = 0
    1    CONTINUE
         CALL CLNOPO (M,M,IANOP2,IANOP4,I5,NCGE,NDSDE,NNO,NO,
     +                NPO,NP,C,NR)
         NBFE = NBFACG(NCGE)
         IPR = NBSOME(NCGE) + NBAREG(NCGE)
         IF(IMPRE.LE.-4) WRITE (IMPRIM,1000) IE,NCGE,NDSDE
         NV = NV + 1
         J3=J3+1
         NG3(J3)=NBFE
         IPF=KPF(NCGE-1)
         DO 90 IBFE=1,NBFE
C
C         DEFINITION DES SOMMETS DE LA FACE IBFE DE L'ELEMENT IE
C          PAR KF(LKF)
C
            NRF=NR(IPR+IBFE)
            J3=J3+1
            IPF=IPF+1
            LKF=4
            IF (NLF(4,IPF).EQ.0) THEN
               IF (NLF(3,IPF) .NE. 0) THEN
                  LKF=3
                  KF(4)=0
               ELSE
                  LKF= 2
                  KF(4)=0
                  KF(3) = 0
               ENDIF
            ENDIF
            DO 15 IS=1,LKF
               KF(IS)=NP(NLF(IS,IPF))
   15       CONTINUE
            IF (IMPRE.LE.-5) 
     +        WRITE (IMPRIM,1500) LKF,IBFE,(KF(I),I=1,LKF)
C
C       RECHERCHE DE LA FACE DANS LES FACES DEJA CONSTRUITES
C
C    REMARQUE POUR ACCELERER LA RECHERCHE,LES FACES DE MEMES
C    PLUS GRAND NUMEROS (ISMAX) SONT LIEES AVEC IP ET IPP
C
            ISMAX=MAX(KF(1),KF(2),KF(3),KF(4))
            IP=K(ISMAX)
            IPP=IP-1
   20       IF(IP.EQ.0) GOTO 40
            IF(IP.LE.IPP) GOTO 10000
            IF(IP.LT.0.OR.IP.GT.LG4)    GOTO 10000
            LLF=NG4(IP+1)
C
C    COMPARAISON DE 2 FACES 'KF(I) ,I=1,LKF' 'M(IP+1+I) ,I=1,LKF'
C    GOTO 30 => LES FACES SONT DIFFERENTES
C
            IF(LLF.LT.0  )  GOTO 30
            IF(LLF.NE.LKF)  GOTO 30
            IPDEB=IP+2
            IPFIN=IP+1+LKF
            DO 27 IIK=1,LKF
               DO 24 JJL=IPDEB,IPFIN
                  IF(NG4(JJL).EQ.KF(IIK)) GOTO 27
   24          CONTINUE
               GOTO 30
   27       CONTINUE
C
C      LES FACES SONT IDENTIQUES DONC ELLE EST INTERNE
C
            NFF=NFF-1
            NG3(J3)  =-IP
            NG4(IP+1)=-LLF
            IF(IMPRE.LE.-6) WRITE (IMPRIM,2700) IP
            GOTO 90
   30       CONTINUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++
C    RECHERCHE DE LA FACE SUIVANTE AYANT COMME
C    PLUS GRAND NUMERO ISMAX
C
            IPP=IP
            IP=NG4(IP)
            IF(IMPRE.LE.-10) WRITE (IMPRIM,3000) IP,IPP,ISMAX
            GOTO 20
   40       CONTINUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++
C   LA FACE N'EXISTAIT PAS DONC ON LA CREE
C
            NF=NF+1
            NFF=NFF+1
            IF(LKF.EQ.2) GOTO 51
            IF(LKF.EQ.3) GOTO 50
            IF(LKF.NE.4) GOTO 20000
            NQ=NQ+1
            GOTO 60
   51       CONTINUE
C           NL=NL+1     OPTIM
            GOTO 60
   50       CONTINUE
            NT=NT+1
   60       CONTINUE
            IF(LG4.LT.J4+3+LKF) GOTO 30000
            J4=J4+1
            IP=J4
            NG3(J3)=J4
            NG4(J4)=0
            J4=J4+1
            IF (LKF .NE. 2) THEN
               NG4(J4)=LKF
               DO 70 ISF=1,LKF
                  J4=J4+1
                  NG4(J4)=KF(ISF)
   70          CONTINUE
            ELSE
               NG4(J4)=LKF-1
               DO 71 ISF=1,LKF-1
                  J4=J4+1
                  NG4(J4)=100000*KF(ISF)+KF(ISF+1)
   71          CONTINUE
            ENDIF
            J4=J4+1
            NG4(J4)=NRF
            IF(IMPRE.LE.-6) WRITE (IMPRIM,7000) NF,IP
            IF(IPP.EQ.-1) GOTO 80
            NG4(IPP)=IP
            GOTO 90
   80       CONTINUE
            K(ISMAX)=IP
            IF(IMPRE.LE.-10) WRITE (IMPRIM,8000) NF,ISMAX
   90    CONTINUE
         J3=J3+1
         NG3(J3)=NDSDE
  100 CONTINUE
C
      IP5=0
      DO 200 JF=1,NF
         IP5=IP5+1
         NG4(IP5)=JF
         NBAF = IABS(NG4(IP5+1))
C           MISE A JOUR DU NUMERO DE LA FACE LOCALE
         IP5=IP5+NBAF+2
  200 CONTINUE
      LG4=J4
      IF(IMPRE.GT.-2) RETURN
      J3=0
      WRITE (IMPRIM,3300) NF,NFF,NT,NQ
      DO 330 IE=1,NV
         J3=J3+1
         IP=J3
         NBFE=NG3(J3)
         II1=J3+1
         II2=J3+IABS(NBFE)
         J3=II2+1
         WRITE (IMPRIM,3301) IE,IP,NBFE,NG3(J3),(NG3(I),I=II1,II2)
  330 CONTINUE
      WRITE (IMPRIM,3302)
      J4=0
      DO 400 JF=1,NF
         IP=J4+1
         NOF=NG4(IP)
         J4=J4+2
         NBAF=NG4(J4)
         II1=J4+1
         IF (IABS(NBAF) .EQ. 1 ) THEN
           ISOM1=NG4(II1)/100000
           ISOM2=NG4(II1) -100000*ISOM1
           J4 = II1+1
           WRITE (IMPRIM,3301) NOF,IP,NBAF,NG4(J4),ISOM1,ISOM2
         ELSE
           II2=J4+IABS(NBAF)
           J4= II2+1
           WRITE (IMPRIM,3301) NOF,IP,NBAF,NG4(J4),(NG4(I),I=II1,II2)
         ENDIF
  400 CONTINUE
      WRITE (IMPRIM,3303)
      RETURN            
10000 CONTINUE
C    ERREUR POINTEUR DANS LA RECHERCHE DE FACE
      WRITE (IMPRIM,9001)
      STOP
20000 CONTINUE
C    ERREUR FACE N'AYANT PAS 3 OU 4 ARETES
      WRITE (IMPRIM,9002)
      STOP
C
30000 CONTINUE
C    PLACE MEMOIRE INSUFFISANTE
      WRITE (IMPRIM,9003)
      STOP
      END
