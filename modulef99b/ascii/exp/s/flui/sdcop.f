      SUBROUTINE SDCOP(M,XM,NU,NUP,S,SM,NOF,ITM,ISM,LL,LS,LM,LSS,
     +                 NTRI,NS,NM,NF,NFTRSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMATION D 'UNE SD MEFI
C ---   (SP APPELE PAR TRSD)
C
C PARAMETRES D 'ENTREE :
C ---------------------
C NTRI=NOMBRE DE TRIANGLES
C NS=NOMBRE DE SOMMETS
C NF=NOMBRE DE NUMEROS DE REFERENCE
C NP=NOMBRE DE NOEUDS
C NM=NOMBRE DE NOEUDS-MILIEUX-DE-COTE=NP-NS
C
C M=SUPER-TABLEAU CONTENANT LA SD-MEFI
C NFTRSD=N0. DU FICHIER SUPPORT DES TABLEAUX DE SORTIE
C       0 SI LES TABLEAUX NE DOIVENT PAS ETRE COPIES SUR FICHIERS
C IMPRE=>0 POUR IMPRIMER TOUS LES TABLEAUX DE LA TRIANGULATION      SDCO
C
C PARAMETRES DE SORTIE :
C ---------------------
C NU=TABLEAU DESCRIPTIF DES TRIANGLES :
C    NU(K,JT),K=1,2,3 = NUMEROS DES SOMMETS DU TRIANGLE JT
C    NU(K,JT),K=4,5,6 = NUMEROS DES NOEUDS-MILIEUX DE COTES DU TRIANGLE
C    JT
C S(1,I),S(2,I)=COORDONNEES DU SOMMET I
C NOF(I) = NUMERO DE REFERENCE DU NOEUD I
C LL =TABLEAU DE DIMENSION NP :
C    LL(I) PLUS GRAND QUE 0 SI LE NOEUD I EST UN SOMMET ;
C    LL(I) PLUS PETIT QUE 0 SI LE NOEUD I EST UN MILIEU DE COTE .
C LM = TABLEAU DE DIMENSION NM :
C    SI LL(I)=-J<0 , LM(J)=I
C LS=TABLEAU DE DIMENSION NS :
C    SI LL(I)=J>0 ,LS(J)=I
C ITM,ISM=TABLEAUX DE DIMENSION (2,NM)
C    ITM(1,I),ITM(2,I)=NUMEROS DES TRIANGLES VOISINS DU J-EME MILIEU DE
C    COTE ,I.E. :
C    SI I=LM(J),JT=ITM(L,J), ALORS : NU(K,JT)=I POUR K=4,5,OU 6
C                           ET ISM(L,J)=K
C    POUR UN MILIEU J FRONTALIER ,ITM(2,J)=0
C
C SP UTILISES : DECODA,CORCOP
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FRANCOIS THOMASSET . LABORIA .8/2/79 .
C .....................................................................
      DIMENSION M(*),NU(6,*),S(2,*),SM(2,*),NOF(*),ITM(2,*),ISM(2,*),
     +          LL(*),LS(*),LM(*),LSS(*),NUP(3,*),
     +          NUT(6),NRA(4),NRS(4),II(4),N256(4),IP(3),XM(*)
      DIMENSION NONO(20),NPOI(20),COOR(40),NREF(60)
      COMMON/UNITES/LEC,IMP,NUNI(30)
      COMMON/TRAVA1/NTIT(28),LONREE,IMPRES,NTRA(3)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      DATA IP/2,3,1/
   17 FORMAT(' ',80('&'),/,
     +' NS = NOMBRE DE SOMMETS = ',I6,/,                               '
     + NM = NOMBRE DE COTES   = ',I6,/,                               '
     +NP = NS + NM           = ',I6,/,                               ' N
     +TRI = NOMBRE DE TRIANGLES =' ,I6,/,                           ' NF
     + = NOMBRE DE NUMEROS DE REFERENCE = ',I6,/)
    2 FORMAT(' ',80('&'),/,' TABLEAU DES COORDONNEES DES SOMMETS :',   /
     +,' ',80('&'))
    3 FORMAT(3(' ',I6,2E15.6,' & '))
   39 FORMAT(' ',80('&'),/,' COORDONNEES DES MILIEUX DE COTES    :',   /
     +,' ',80('&'))
    4 FORMAT(' ',80('&'),/,
     +' TABLEAU DESCRIPTIF DES TRIANGLES :',/,' ',80('&'))
    5 FORMAT(2(' ',I6,':',6I6,' && '))
    6 FORMAT(' ',80('&'),/,' TABLEAU LL :',/,' ',80('&'))
    7 FORMAT(6(' ',I6,':',I6,' & '))
    8 FORMAT(' ',80('&'),/,' TABLEAU LS :',/,' ',80('&'))
    9 FORMAT(' ',80('&'),/,' TABLEAU LM :',/,' ',80('&'))
 1000   FORMAT(' ',80('&'),/,' TABLEAU NOF :',/,' ',80('&'))
   11 FORMAT(10(' ',I6,':',I3,'&'))
   12 FORMAT(' ',80('&'),/,' TABLEAU ITM :',/,' ',80('&'))
   13 FORMAT(6(' ',I6,':',2I6,'&'))
   14 FORMAT(' ',80('&'),/,' TABLEAU ISM :',/,' ',80('&'))
   15 FORMAT(6(' ',I6,':',2I2,' & '))
   16   FORMAT(' ',80('&'),/)
C
      IMPRE=IABS(IMPRES)
      NP=NS+NM
C
      IA=IANOP5
       DO 90 I=1,NP
   90  NOF(I)=0
        DO 100 I=1,NTRI
        CALL CLNOPO(M,XM,IANOP2,IANOP4,IA,NCGE,NDS,NNO,NONO,
     +              NPO,NPOI,COOR,NREF)
        DO 10 J=1,NNO
   10   NU(J,I)=NONO(J)
        DO 105 JP=1,NPO
  105    NUP(JP,I)=NPOI(JP)
          DO 50 IR=1,6
         NK=NU(IR,I)
         NOF(NK)=NREF(IR)
   50   CONTINUE
  100    CONTINUE
C  CALCUL DES TABLEAUX ITM,LL,LM,LS
      DO 31 IM = 1 , NM
      LM(IM)=0
      ISM(1,IM)=0
      ISM(2,IM)=0
      ITM(1,IM)=0
   31 ITM(2,IM)=0
      DO 32 IS = 1 , NS
   32 LS(IS)=0
      DO 33 I = 1 , NP
   33 LL(I)=0
      JS=0
      JM=0
      DO 34 JT = 1 , NTRI
      DO 35 K  = 1 , 3
      I = NU(K,JT)
      IF(LL(I).NE.0)GOTO36
      JS=JS+1
      LL(I)=JS
      LS(JS)=I
      LSS(JS)=NUP(K,JT)
   36 I = NU(K+3,JT)
      IF(LL(I).NE.0) GO TO 37
      JM=JM+1
      LL(I)=-JM
      LM(JM)=I
      ITM(1,JM)=JT
      ISM(1,JM)=K
      GO TO 35
   37 IM=-LL(I)
      ITM(2,IM)=JT
      ISM(2,IM)=K
   35 CONTINUE
   34 CONTINUE
C COORDONNEES DEES SOMMETS
       DO 30 IS=1,NS
       I=LSS(IS)
       S(1,IS)=XM(IANOP4+2*(I-1))
       S(2,IS)=XM(IANOP4+2*I-1)
   30  CONTINUE
C
         DO 38 IM=1,NM
        JT=ITM(1,IM)
        KA=ISM(1,IM)
        KB=IP(KA)
        ISA=LL(NU(KA,JT))
        ISB=LL(NU(KB,JT))
        SM(1,IM)=.5*(S(1,ISA)+S(1,ISB))
   38   SM(2,IM)=.5*(S(2,ISA)+S(2,ISB))
        WRITE (IMP,17)NS,NM,NP,NTRI,NF
C IMPRESSION DES TABLEAUX
      IF(IMPRE.LT.1) GO TO 1
      WRITE(IMP, 2)
      WRITE(IMP, 3) (I,S(1,I),S(2,I),I=1,NS)
      WRITE(IMP, 39)
      WRITE(IMP, 3) (I,SM(1,I),SM(2,I),I=1,NM)
      WRITE(IMP, 4)
      WRITE(IMP, 5) (JT,(NU(K,JT),K=1,6),JT=1,NTRI)
    1  CONTINUE
      IF(IMPRE.LT.4) GO TO110
      WRITE(IMP, 6)
      WRITE(IMP, 7)(I,LL(I),I=1,NP)
      WRITE(IMP, 8)
      WRITE(IMP, 7)(I,LS(I),I=1,NS)
      WRITE(IMP, 9)
      WRITE(IMP, 7) (I,LM(I),I=1,NM)
      WRITE(IMP, 1000)
      WRITE(IMP, 11)(I,NOF(I),I=1,NP)
      WRITE(IMP, 12)
      WRITE(IMP, 13) (IM,ITM(1,IM),ITM(2,IM),IM=1,NM)
      WRITE(IMP, 14)
      WRITE(IMP, 15) (IM,ISM(1,IM),ISM(2,IM),IM=1,NM)
      WRITE(IMP, 16)
  110 CONTINUE
C
       IF(NFTRSD.LE.0) RETURN
C
C  ECRITURE SUR FICHIER DE LA SD OBTENUE
      WRITE(NFTRSD)NS,NM,NTRI,NF
      WRITE(NFTRSD) (S(1,I),S(2,I),I=1,NS),
     +              (SM(1,I),SM(2,I) ,I=1,NM),
     +            ((NU(K,JT),K=1,6),JT=1,NTRI),
     +             (LL(I),NOF(I) ,I=1,NP),
     +       (LM(JM),ITM(1,JM),ITM(2,JM),ISM(1,JM),ISM(2,JM) ,JM=1,NM),
     +            (LS(JS),JS=1,NS)
      REWIND NFTRSD
      END
