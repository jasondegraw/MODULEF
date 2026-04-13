      SUBROUTINE  INITM1(M,MEM1,NONOEU,NOEUD,ADDA,KNEC,ND,NP1,NFNDL1,
     +NSMA,KMC,LPAGE,NCODST,NHYP)
C **********************************************************************
C                            INITM1
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C  CE SP CALCULE LES ADRESSES DES PAGES         NECESSAIRES POUR
C  L'ELEMENT DONT LES NOEUDS  SONT DANS NONOEUD ET LES PLACE
C  DANS MEM1
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      INTEGER ADDA(*)
      DIMENSION M(*),NONOEU(*),MEM1(*)
      L=1
      KMC1=2*KMC
      DO  8   I=1,KMC1
    8 MEM1(I)=0
      N=LRNDL1(1,M,ND,NP1,NFNDL1)
      DO 1 J=1,NOEUD
         N1=NONOEU(J)
             N11=NDL(N1) +1
             N12=NDL(N1+1)
               DO 1 J1= N11,N12
            J1A=(J1-1)/NSMA+1
               DO 2  I=1,NOEUD
                 N3=NONOEU(I)
                 N31=NDL(N3)+1
                 N32=NDL(N3+1)
                DO  2  I1=N31,N32
           IF(NCODST) 3,4,4
    4            IF(I1-J1)3,3,2
    3             I1A=(I1-1)/NSMA + 1
                   MO=ADDA(J1A*(J1A- 1)/2 + I1A)
              IF(NCODST.EQ.-1) MO=ADDA((J1A-1)*NHYP + I1A)
      MO=MO/LPAGE +1
                  IF(L.EQ.1)GOTO 7
                 L1=L-1
                   DO 6 K=1,L1
    6            IF(MO .EQ. MEM1(K))   MO=0
      IF(MO) 2,2,7
    7            MEM1(L)=MO
      L=L+1
      IF(L .GT. 2*KMC) GOTO 9
    2 CONTINUE
    1 CONTINUE
    9 KNEC=L-1
      END
