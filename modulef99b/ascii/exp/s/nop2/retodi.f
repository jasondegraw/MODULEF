C/MEMBR ADD NAME=RETODI,SSI=0
      SUBROUTINE RETODI(M,XM,NINOPE,NFNOPS,NINOPS,
     +                  NBELSW,ELEM,ELSW,NE,NRET)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : EFFECTUE UN RETOURNEMENT D'ARETES (SWAP) SUR UNE LISTE 
C  ---   D'ELEMENTS IEL1 ET IEL2.
C
C IN :
C --
C     M,XM           : TABLEAU DE TRAVAIL.
C     NINOPE,NINOPS  : NIVEAU 1 ET 2 DE LA S.D.S. NOPO.
C     NBELSW         : NOMBRE DE SWAP A REALISER.
C     ELSW           : LISTE DES ELEMENTS A SWAPPER : ON VEUT EFFECTUER
C                      UN SWAP ENTRE L'ELEMENT ELSW(1,I) ET ELSW(2,I),
C                      POUR I=1,NBELSW.
C     NE             : NOMBRE D'ELEMENTS DU MAILLAGE.
C
C OUT :
C ---
C     NRET           : NOMBRE DE SWAP EFFECTUES.
C     ELEM           : TABLEAU AUXILIAIRE DE DESCRIPTION DE DESCRIPTION 
C                      DES ELEMENTS.
C
C AUTEUR : R. CAMON - SIMULOG - JUILLET 92
C---------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),XM(*)
      INTEGER NE,NBELSW
      INTEGER ELEM(14,NE),ELSW(2,NBELSW)
      INTEGER NONO(20),NOPO(8),NREF(26)
      DIMENSION COORP(24)
      CHARACTER*4 CHAR4
C
      DIMENSION NZNOPO(19)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     &                       NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     &                       NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NENOPO,NZNOPO(1))
C
C  ---  RESTAURATION DE LA S.D. DE NIVEAU NINOPE ---
C
      NFNUL = 0
      CALL SDREST(M,'NOPO',NFNUL,NINOPE,NZNOPO,19,NCNOPO,ICNOPO)
C
C  --- EN VUE DE LA SAUVEGARDE ( NINOPS ) ---
C
      IF (NINOPS.EQ.NINOPE) THEN
         N2  = N1
         IN2 = IN1
      ELSE
         CALL TUERSD(M,'NOPO',NINOPS,1)
         CALL COPISD(M,'NOPO',6,NINOPE,N1,IN1,NINOPS,N2,IN2)
         CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,N2,IN2)
      END IF
C
C  --- ON RECUPERE LA DESCRIPTION DES ELEMENTS DANS ELEM ---
C   ON TROUVE DANS ELEM:
C   - EN 1: LE NUMERO DE SOUS-DOMAINE.
C   - DE 2 A 5: LES NUMEROS DES NOEUDS
C   - DE 6 A 9: LES REFERENCES DES ARETES.
C   - DE 10 A 13: "    "       DES SOMMETS.
C   - EN 14: LE CODE DE GEOMETRIE DE L'ELEMENT.
C
      I5 = IANOP5
      DO 5 I = 1,NE
         CALL CLNOPO(M,M,IANOP2,IANOP4,I5,NCGE,NDSDE,NNO,NONO,
     +               NPO,NOPO,COORP,NREF)
C
         ELEM(1,I) = NDSDE 
         ELEM(2,I) = NONO(1)
         ELEM(3,I) = NONO(2)
         ELEM(4,I) = NONO(3)
         ELEM(5,I) = NONO(4)
         ELEM(14,I) = NCGE
C
         IF (NCGE.EQ.3) THEN                
            ELEM(6,I) = NREF(4)
            ELEM(7,I) = NREF(5)
            ELEM(8,I) = NREF(6)
            ELEM(9,I) = 0
            ELEM(10,I) = NREF(1)
            ELEM(11,I) = NREF(2)
            ELEM(12,I) = NREF(3)
            ELEM(13,I) = 0
         ELSE
            ELEM(6,I) = NREF(5)
            ELEM(7,I) = NREF(6)
            ELEM(8,I) = NREF(7)
            ELEM(9,I) = NREF(8)
            ELEM(10,I) = NREF(1)
            ELEM(11,I) = NREF(2)
            ELEM(12,I) = NREF(3)
            ELEM(13,I) = NREF(4)
         ENDIF
C
    5 CONTINUE   
C
C  --- BOUCLE PRINCIPALE ---
C
      DO 10 I = 1,NBELSW
C
C  ON TESTE LA GEOMETRIE DE L'ELEMENT.
C 
         NCGE1 = ELEM(14,ELSW(1,I))
         NCGE2 = ELEM(14,ELSW(2,I))
         IF (NCGE1 .NE. 3) GOTO 10
C
C  ON TESTE LES NUMEROS DE SOUS DOMAINE.
C 
         NDSDE1 = ELEM(1,ELSW(1,I))
         NDSDE2 = ELEM(1,ELSW(2,I))
         IF ( NDSDE1 .NE. NDSDE2 ) GOTO 10
C 
C  ON LANCE LE SWAP.
C
         NP = M(IANOP2+21)
C         LRET = 0
         LRET = -1
         IF (NCGE2 .EQ. 4) THEN
            CALL RETOD1(M(IANOP4),ELEM,ELSW(1,I),ELSW(2,I),NE,NP,
     +                  LRET)     
         ELSE
            CALL RETOD2(M(IANOP4),ELEM,ELSW(1,I),ELSW(2,I),NE,NP,
     +                  LRET)
         ENDIF
C
         IF (LRET .NE. -1) THEN
            NRET = NRET + 1
         ENDIF
   10 CONTINUE
C
C  --- MISE A JOUR DE LA S.D. NOPO ---
C
C  ON TUE NNOP5...
C
      LNOPT = LNOP5
      CALL TUER (CHAR4(NNOP5),M)
      IANOP5 = 0
      LNOP5 = LNOPT+6*NBELSW
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,IRET)
C
C  ...ET ON EN CONSTRUIT UN NOUVEAU
C
      IA = IANOP5
      DO 50 I=1,NE
        NCGE = ELEM(14,I)   
        M(IA) = NCGE
        NNO = NCGE
        ISOM1 = ELEM(6,I)+ELEM(7,I)+ELEM(8,I)+ELEM(9,I)
        ISOM2 = ELEM(10,I)+ELEM(11,I)+ELEM(12,I)+ELEM(13,I)+ISOM1
        
        IF (ISOM2.EQ.0) THEN
           NMAE = 0
        ELSE
           IF (ISOM1.EQ.0) THEN
              INING = 3
              IF (NCGE .EQ. 3) THEN
                 NMAE = 4
              ELSE
                 NMAE = 5
              ENDIF
           ELSE
              INING = 2
              IF (NCGE .EQ. 3) THEN
                 NMAE = 7
              ELSE
                 NMAE = 9
              ENDIF
           ENDIF
        ENDIF             

        M(IA+1) = NMAE
        M(IA+2) = ELEM(1,I) 
        M(IA+3) = NNO
        M(IA+4) = ELEM(2,I)
        M(IA+5) = ELEM(3,I)
        M(IA+6) = ELEM(4,I)
        IF (NCGE .EQ. 3) THEN
           IA = IA + 7
        ELSE
           M(IA+7) = ELEM(5,I)
           IA = IA + 8
        ENDIF

        IF (NMAE.NE.0) THEN
           IF (INING.EQ.3) THEN
             M(IA)   = INING
             M(IA+1) = ELEM(10,I)
             M(IA+2) = ELEM(11,I)
             M(IA+3) = ELEM(12,I)
             IF (NCGE .EQ. 3) THEN
                IA = IA + 4
             ELSE
                M(IA+4) = ELEM(13,I)
                IA = IA + 5
             ENDIF
           ELSE
             M(IA)   = INING
             IF (NCGE .EQ. 3) THEN
                M(IA+1) = ELEM(6,I)
                M(IA+2) = ELEM(7,I)
                M(IA+3) = ELEM(8,I)              
                M(IA+4) = ELEM(10,I)
                M(IA+5) = ELEM(11,I)
                M(IA+6) = ELEM(12,I)
                IA = IA + 7
             ELSE
                M(IA+1) = ELEM(6,I)
                M(IA+2) = ELEM(7,I)
                M(IA+3) = ELEM(8,I)              
                M(IA+4) = ELEM(9,I)
                M(IA+5) = ELEM(10,I)
                M(IA+6) = ELEM(11,I)
                M(IA+7) = ELEM(12,I)
                M(IA+8) = ELEM(13,I)
                IA = IA + 9
             ENDIF
           ENDIF
        ENDIF
C
   50 CONTINUE
C
C  --- ON OPTIMISE LA PLACE MEMOIRE ---   
C
      LNOP5 = IA - IANOP5
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,IRET)
C
      M(IANOP2 + 25) = LNOP5
C
C  --- ON SAUVEGARDE LA S.D. NOPO ---
C
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,N2,IN2,NMOSD)
C    
      END

