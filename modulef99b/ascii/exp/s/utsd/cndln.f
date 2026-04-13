      SUBROUTINE CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU NOMBRE DE D.L. PAR NOEUD DE CHAQUE TYPE D'ELEMENT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M      : LE SUPER TABLEAU
C  IANDLN : ADRESSE DU TABLEAU 'NDLN'  ( CF BROCHURE SD )
C  LA SD MAIL ( VIA LE COMMON NZMAIL)
C  OUT :
C  ---
C  LNOET  : SOMME DU NOMBRE DE NOEUDS DE TOUS LES TYPES D ELEMENT
C  NNOMAX : MAJORANT DU NOMBRE MAX DE NOEUD DANS UN ELEMENT
C  NDLMAX : MAJORANT DU NOMBRE MAX DE D.L EN UN NOEUD
C  ND     : NOMBRE CONSTANT DE D.L EN TOUS LES NOEUDS , 0 SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),NZMAIL(3,0:21)
C
C    ADRESSAGE DU TABLEAU NDLN
C    NDLN(I) = M(IANDLN-1+I) = NOMBRE DE DEGRE DE LIBERTE DU IEME NOEUD
C    NOEUD PAR NOEUD, TYPE D'ELEMENT PAR TYPE D'ELEMENT
C    ------------------------------------------------------------------
      NTYELM = M(NZMAIL(2,2)+2)
      CALL SOMMEM(NZMAIL(2,13),NTYELM,M,LNOET)
      CALL READRE(1,'NDLN',IANDLN,LNOET,M,IA)
C
C    CALCUL TYPE D'ELEMENT APRES TYPE D'ELEMENT
C    NOEUD APRES NOEUD  DU NOMBRE DE DEGRE DE LIBERTE
C    LES INFORMATIONS SONT EXTRAITES DE LA S.D. MAIL
C    TABLEAU 'MAIJ' SUR LEQUEL POINTE 'MAIG' POUR LES NOEUDS
C    ------------------------------------------------------
      IA = IANDLN - 1
      NNOMAX = 0
      DO 4 J=1,NTYELM
         NNO    = M(NZMAIL(2,13) - 1 + J )
         NNOMAX = MAX(NNOMAX,NNO)
         IMM    = M(NZMAIL(2,16) - 1 + J ) + NZMAIL(2,19) + 1
         DO 3 K=1,NNO
            NDLNN = 0
C          TYPE DE NOEUD ------
            NTNOE = M(IMM) - 1
            N     = 0
C          DEPLACEMENT DANS LE TABLEAU MAI5 ------
           DO 1 KK=1,NTNOE
                N = N + M(NZMAIL(2,5) - 1 + KK )
    1      CONTINUE
            N1 = N +M(NZMAIL(2,5) + NTNOE )
            N  = N + 1
C          SOMMATION DES NOMBRES DE D.L. ------
            DO 2 KK=N,N1
               NDLNN = NDLNN + M(NZMAIL(2,7) - 1 + KK )
    2       CONTINUE
            M(IA + K ) = NDLNN
            IMM = IMM + 1
    3    CONTINUE
         IA = IA + NNO
    4 CONTINUE
C
C    CALCUL DE ND
C    ------------
      ND     = M(IANDLN)
      NDLMAX = 0
      DO 5 J=2,LNOET
         K      = M(IANDLN - 1 + J )
         NDLMAX = MAX(NDLMAX,K)
C         IF ( K .NE. ND ) THEN
C            ND = 0
C            RETURN
C         END IF
         IF ( K .NE. ND ) ND = 0 
    5 CONTINUE
      END
