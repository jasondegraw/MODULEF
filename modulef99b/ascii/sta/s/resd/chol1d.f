      SUBROUTINE CHOL1D(ADR,N,NHYP,LPAGE,NOPAGE,IAPAGE,NFA,EPS,NENTRE
     +,NRETOU,M,NSMA)
C **********************************************************************
C                            CHOL1D
C **********************************************************************
C  VERSION DOUBLE PRECISION
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C CE SP EST APPELE PAR CHOLHM     ET EFFECTUE LA DECOMPOSITION
C DE CHOLESKY DE LA MATRICE A
C  PARAMETRE  D  ENTREE
C -----------------------
C  ADDA : MATRICE DES ADRESSES DE A
C  N1   : DIMENSION DE LA MATRICE DES ADRESSES
C NFHYMA : INDICATEUR DE SUPPORT DE LA S.D. HYMA
C EPS PRECISION DU MOT MEMOIRE
C NENTRE = 0 => RETOUR AU PROGRAMME APPELANT SI UN PIVOT < EPS
C          1 => LES CALCUL CONTINUENT MEME SI UN PIVOT < EPS
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      INTEGER ADR(*),NOPAGE(*),IAPAGE(*)
      LOGICAL V
      DIMENSION M(*)
      NN=NHYP*(NHYP+1)/2
      NBPAGE=ADR(NN)/LPAGE+1
      JJJ=0
      DO 1 J=1,NHYP
        V=.TRUE.
        JJ=J-1
         JJJ=JJJ+JJ
        IF (J.EQ.1) GOTO 6
         III=0
         DO 2 I=1,JJ
           II=I-1
           III=III+II
          MIJ=ADR(JJJ+I)
         IF(MIJ.EQ.0) GOTO 2
          IJP=MIJ/LPAGE+1
           CALL NUADRE(NFA,IJP,N,NOPAGE,IAPAGE,LIJ,M,NPMC)
           IF(I .EQ. 1) GOTO 9
           DO 3 L=1,II
              IF(.NOT.V)GOTO 4
              MI1=ADR(JJJ+L)
              MI2=ADR(III+L)
              GOTO 5
    4         MI1=ADR(JJJ+I-L)
              MI2=ADR(III+I-L)
    5       IF(MI1.EQ.0.OR.MI2.EQ.0) GOTO 3
             I1P=MI1/LPAGE+1
             I2P=MI2/LPAGE+1
           CALL NUADRE(NFA,I1P,N,NOPAGE,IAPAGE,LKJ,M,NPMC)
             NOPAGE(NPMC)=I1P + NBPAGE
             NPMC1=NPMC
           CALL NUADRE(NFA,I2P,N,NOPAGE,IAPAGE,LKI,M,NPMC)
         CALL MAXC1D(M(LIJ),M(LKI),M(LKJ),NSMA,NSMA)
         NOPAGE(NPMC1)=I1P
    3 CONTINUE
        V=.NOT.V
    9  ID=ADR(III+I)
       IDP=ID/LPAGE+1
        CALL NUADRE(NFA,IDP,N,NOPAGE,IAPAGE,LD,M,NPMC)
      CALL INV2D(M(LIJ),M(LD),NSMA,NSMA)
      CALL ECRDIR(NFA,IJP,M(LIJ))
    2 CONTINUE
    6 MD=ADR(JJJ+J)
      MDP=MD/LPAGE+1
       CALL NUADRE(NFA,MDP,N,NOPAGE,IAPAGE,LJJ,M,NPMC)
       IF(J.EQ.1) GOTO 8
       DO 7 I=1,JJ
         MII=ADR(JJJ+I)
          IF(.NOT.V)MII=ADR(JJJ+J-I)
           IF(MII.EQ.0) GOTO 7
           MIP=MII/LPAGE+1
          CALL NUADRE(NFA,MIP,N,NOPAGE,IAPAGE,LII,M,NPMC)
         CALL MAXC1D(M(LJJ),M(LII),M(LII),NSMA,NSMA)
    7 CONTINUE
    8 CALL INV1D(M(LJJ),NSMA,MD,EPS,NENTRE,NRETOU)
      IF(NENTRE.EQ.0.AND.NRETOU.EQ.1) RETURN
      CALL ECRDIR(NFA,MDP,M(LJJ))
    1 CONTINUE
      END
