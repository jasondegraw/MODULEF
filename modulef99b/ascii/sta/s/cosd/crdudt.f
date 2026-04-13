      SUBROUTINE CRDUDT(XM,DM,NOEUD,NONEU,NDSM,NTYTAE,NTYB,B,DB,NOAPAG,
     +                  MP,NDLPNE,NFB,NEB0,LPAGE,NBLOC,MB3,
     +                  NOPAGE,N,IAPAGE,DUDT,DDUDT)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C             SOUS-PROGRAMME CRDUDT
C             --------------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ......................................................................
C   BUT :
C   ---    DANS LE CAS D UN TRAITEMENT DE THERMO-ELASTICITE CREE
C          POUR CHAQUE ELEMENT LE TABLEAU DES DEFORMATIONS INITIALES
C  LES PARAMETRES :
C  ---------------
C     NOEUD   : NOMBRE DE NOEUDS DE L'ELEMENT COURANT
C     NONEU   : LISTE DES NOEUDS
C     NDSM    : NOMBRE DE SECONDS MEMBRES (CAS DE CHARGE)
C     NTHELA  : INDICATEUR POUR CALCUL THERMOELASTIQUE
C            0 PAS DE THERMO-ELASTICITE
C            1 THERMO-ELASTICITE LORS D UN TRAITEMENT THERMIQUE
C            2 THERMO-ELASTICITE LORS D UN TRAITEMENT ELASTIQUE
C     NOAPAG  : NUMERO PROBABLE DE LA PAGE CHERCHEE
C     MP      : TABLEAU DES NO LOCAUX DES D.L DANS L ORDRE CROISSANT
C     NDLPNE  : POINTEUR DU NO DU D.L AVANT CHAQUE NOEUD DE L ELEMENT
C     N       : NOMBRE DE PAGES DE B ACTUELLEMENT EN M.C
C     IAPAGE  : ADRESSE DES N PAGES EN M.C
C     LPAGE   : NOMBRE DE MOTS D UNE PAGE
C     NBLOC   : NOMBRE DE PAGES
C     MB3     : POINTEUR SUR LE DERNIER D.L DE CHAQUE PAGE DECALE DE 1
C     NOPAGE  : NO DES PAGES DE LA M.S DE B ACTUELLEMENT EN M.C
C     B,DB    : SECOND MEMBRE EN SIMPLE (DOUBLE) PRECISION
C     NTYB    : TYPE DU TABLEAU B
C   DUDT,DDUDT: TABLEAU DES DEFORMATIONS INITIALES PAR ELEMENT
C  ..................................................................
C     PROGRAMMEUR : MARINA VIDRASCU         ** INRIA ** 1982
C  ..................................................................
      DOUBLE PRECISION DM,DB,DDUDT
      DIMENSION XM(*),DM(*),NONEU(*),B(NDSM,*),DB(NDSM,*),MP(*),
     +          NDLPNE(*),MB3(*),NOPAGE(*),IAPAGE(*),DUDT(NDSM,*),
     +          DDUDT(NDSM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT (' CRDUDT: NTYTAE=',I6,' NTYB=',I6,' CAS NON TRAITE')
      NTHELA = 3
      IF (NTYTAE.EQ.2 .AND. NTYB.EQ.5) NTHELA = 2
      IF (NTYTAE.EQ.5 .AND. NTYB.EQ.2) NTHELA = 1
      IF (NTHELA.NE.3) GOTO 1
      WRITE (IMPRIM,100) NTYTAE,NTYB
      STOP
    1 CONTINUE
C
      IF(NFB) 7,2,2
C
    2 GO TO (3,5),NTHELA
    3 CONTINUE
C
C     SIMPLE PRECISION
C     ----------------
      NN    = 0
      DO 4 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 4 J=I1,I2
            NN = NN+1
            DO 4 NDC=1,NDSM
               DDUDT(NDC,NN) = DBLE(B(NDC,J))
    4 CONTINUE
      RETURN
C
    5 CONTINUE
C
C     DOUBLE PRECISION
C     ----------------
      NN    = 0
      DO 6 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 6 J=I1,I2
            NN = NN+1
            DO 6 NDC=1,NDSM
               DUDT(NDC,NN) = SNGL(DB(NDC,J))
    6 CONTINUE
      RETURN
C
    7 CONTINUE
      GO TO (8,11),NTHELA
C
C  CALCUL DES POINTEURS SUR LE DL QUI PRECEDE CHAQUE NOEUD
C  -------------------------------------------------------
    8 CONTINUE
      IGRAND = 0
      JJ     = 0
      DO 9 J=1,NOEUD
         NDLPNE(J) = JJ
         JNUM      = NONEU(J)
         JJ        = JJ+NDL(JNUM+1)-NDL(JNUM)
    9 CONTINUE
      NDLPNE(NOEUD+1) = JJ
C
C  CALCUL DE MP(I) ADRESSE DS NUMEROTATION LOCALE DU I EME NOEUD
C  PAR ORDRE CROISSANT
C
C   EX: NONEU 15 7 13  MP(1)=2 MP(2)=3 MP(3)=1
      CALL RACRNO(NOEUD,NONEU,MP)
C
C     SIMPLE PRECISION
C     ----------------
      DO 10 I=1,NOEUD
         J1 = MP(I)
         I1 = NDL(NONEU(J1))+1
         I2 = NDL(NONEU(J1)+1)
         NN = NDLPNE(J1)
         DO 10 J=I1,I2
             NN = NN+1
             CALL NUPAGE(XM,NBLOC,MB3,N,NOPAGE,IAPAGE,LPAGE,-NFB,NEB0,
     +                    IGRAND,J,NOAPAG,NPMC,IB,LDECAL)
             IB = IB-1+(LDECAL-1)*NDSM
             DO 10 NDC=1,NDSM
                DDUDT(NDC,NN) = DBLE(XM(IB+NDC))
   10 CONTINUE
      RETURN
C
   11 CONTINUE
C
C     DOUBLE PRECISION
C     ----------------
       IGRAND = 0
C
C  CALCUL DES POINTEURS SUR LE DL QUI PRECEDE CHAQUE NOEUD
C  -------------------------------------------------------
      JJ     = 0
      DO 12 J=1,NOEUD
         NDLPNE(J) = JJ
         JNUM      = NONEU(J)
         JJ        = JJ+NDL(JNUM+1)-NDL(JNUM)
   12 CONTINUE
      NDLPNE(NOEUD+1) = JJ
C
C  CALCUL DE MP(I) ADRESSE DS NUMEROTATION LOCALE DU I EME NOEUD
C  PAR ORDRE CROISSANT
C
C   EX: NONEU 15 7 13  MP(1)=2 MP(2)=3 MP(3)=1
      CALL RACRNO(NOEUD,NONEU,MP)
C
      DO 13 I=1,NOEUD
         J1 = MP(I)
         I1 = NDL(NONEU(J1))+1
         I2 = NDL(NONEU(J1)+1)
         NN = NDLPNE(J1)
         DO 13 J=I1,I2
            NN = NN+1
            CALL NUPAGE(XM,NBLOC,MB3,N,NOPAGE,IAPAGE,LPAGE,-NFB,NEB0,
     +              IGRAND,J,NOAPAG,NPMC,IB,LDECAL)
            IB = (IB-1)/2+(LDECAL-1)*NDSM
            DO 13 NDC=1,NDSM
              DUDT(NDC,NN) = SNGL(DM(IB+NDC))
   13 CONTINUE
      RETURN
C
      END
