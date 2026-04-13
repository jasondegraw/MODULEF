      SUBROUTINE FLUXT2(NOEUD,NONEU,NFAR,NDSM,NTYP,BE,DBE
     +                  ,SIGMAE,DSIGME,SIGMAS,DSIGMS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES DANS LA BOUCLE SUR LES ELEMENTS
C  ---
C  LES PARAMETRES:
C  ---------------
C     NOEUD : NOMBRE DE NOEUDS DE L'ELEMENT COURANT
C     NONEU : LISTE DES NOEUDS
C     NFAR  : NOMBRE DE FACES (ARETES) DE L'ELEMENT
C     NDSM  : NOMBRE DE SECONDS MEMBRES (CAS DE CHARGE)
C     BE,DBE: SECOND MEMBRE EN SIMPLE (DOUBLE) PRECISION ( ELASTIQUE)
C     NTYP  : TYPE DU TABLEAU B
C     SIGMAE,DSIGME : CONTRAINTES ELEMENTAIRES EN ENTREE
C     SIGMAS,DSIGMS : CONTRAINTES PAR ELEMENT EN SORTIE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR :  B. MULLER OCTOBRE 87
C ......................................................................
      DOUBLE PRECISION DBE,DSIGME,DSIGMS
      DIMENSION NONEU(*),BE(NDSM,*),DBE(NDSM,*)
     +          ,SIGMAE(*),DSIGME(*),SIGMAS(NDSM,*),DSIGMS(NDSM,*)
C
      IF (NTYP .EQ. 2) THEN
C     SIMPLE PRECISION
        DO 1 IF=1,NFAR
          DO 4 NDC = 1 , NDSM
    4          SIGMAS(NDC,IF) = 0
          IDECAL =  NOEUD*(IF - 1)
          DO 2 ID=1,NOEUD
            I1 = NDL(NONEU(ID))+1
            DO 3 NDC=1,NDSM
                KNKK = IDECAL + ID
                SIGMAS(NDC,IF)=SIGMAS(NDC,IF)+SIGMAE(KNKK)*BE(NDC,I1)
    3       CONTINUE
    2     CONTINUE
    1   CONTINUE
      ELSE
C     DOUBLE PRECISION
C     ----------------
        DO 5 IF=1,NFAR
          DO 9 NDC = 1 , NDSM
    9          DSIGMS(NDC,IF) = 0
          IDECAL =  NOEUD*(IF - 1)
          DO 6 ID=1,NOEUD
            I1 = NDL(NONEU(ID))+1
            DO 7 NDC=1,NDSM
                KNKK = IDECAL + ID
                DSIGMS(NDC,IF)=DSIGMS(NDC,IF)+DSIGME(KNKK)*DBE(NDC,I1)
    7       CONTINUE
    6     CONTINUE
    5   CONTINUE
      ENDIF
      END
