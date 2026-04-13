      SUBROUTINE PIGRA(M,NFNOPE,NINOPE,NFNOPS,NINOPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  MODIFIER UNE S.D.E. NOPO POUR CREER UNE TRIANGULATION
C  ---    DU TYPE AIGU.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M      : LE SUPER TABLEAU
C  NF(NI)NOPE : FICHIER ET NIVEAU DE LA S.D.E. NOPO
C  NF(NI)NOPS : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS :   L.D.MARINI - P.PIETRA IAN-CNR, PAVIA DECEMBRE 1983
C                   POUR UNE DESCRIPTION DETAILLEE CF :
C             ' L.D.MARINI-P.PIETRA: PIGRA, A PROGRAM FOR GENERATING A
C               MESH OF THE ACUTE TYPE. (IAN-CNR, PAVIA)'
C  ...................................................................
      CHARACTER*4 CHAR4,NOM
      CHARACTER ICOMM*72,KINFO*80,TITRE*80
      DIMENSION NZNOPO(19),M(*)
      DATA ICOMM/'1ERECOMP.=NBRE MAX DE VOISINS.I-EME COMP.=NO. DE REFER
     +ENCE DU SOMMET I-1'/
C
  100 FORMAT(1X,78('&')/' MODULE PIGRA : ',A/1X,78('&'))
  101 FORMAT(1X,78('&')/' FIN DU MODULE PIGRA '/1X,78('&'))
  103 FORMAT(' %% ERREUR PIGRA : IL NE DOIT PAS Y AVOIR DE QUADRANGLE'/)
  102 FORMAT(/' RESULTATS SUR LE FICHIER ',I6/)  
  104 FORMAT(//' ERREUR : MODULE OBSOLETE : UTILISER AIGUNO '//)
C
      IMPRE = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
      IF ( IMPRE .NE. 0 ) THEN
         TITRE = KINFO('TITRE')
         WRITE(IMPRIM,100) TITRE
      END IF 
C     !!!!!!!!!!!!!!!!!
      WRITE(IMPRIM,104) 
      CALL TILT
C
C     RESTAURER EN MC LE SD NOPO
C     --------------------------
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPE,ICNOPE)
C
C     POUR LA SAUVEGARDE
C     ------------------
      IF (NINOPE .NE. NINOPS) THEN
         CALL COPISD(M,'NOPO',6,NINOPE,NCNOPE,ICNOPE,NINOPS,NCNOPS,
     +               ICNOPS)
         CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNOPS,ICNOPS)
      ELSE
         NCNOPS = NCNOPE
         ICNOPS = ICNOPE
      END IF
C
      IANOP2 = NZNOPO(9)
      NE     = M(IANOP2+4)
      NQUA   = M(IANOP2+8)
      IF ( NQUA .NE. 0 ) THEN
         WRITE (IMPRIM,103)
         STOP
      END IF
      NP     = M(IANOP2+21)
      NCOPNP = M(IANOP2+3)
C
      LNF    = NP + 1
      NTYP   = 1
      NOM    = 'IFRO'
      CALL READRE(NTYP,'IFRO',IANF,LNF,M,NN)
C
C     ASSOCIER A NOPO UN TABLEAUX SI NOEUDS ET POINTS COINCIDENT
C     ----------------------------------------------------------
      IF ( NCOPNP .EQ. 1 ) THEN
         IANOP0 = NZNOPO(3)
         IANOP1 = NZNOPO(6) 
         LENOP1 = NZNOPO(7)
         IANOP4 = NZNOPO(15)
         IANOP5 = NZNOPO(18)
         NT     = M(IANOP0+31)
         NTAC   = NT+1
         LE     = LENOP1
         LENOP1 = LENOP1+22
         NTY    = 1
         IAA    = IANOP1
         CALL READRE(NTY,CHAR4(NOP1),IANOP1,LENOP1,M,NN)
         CALL TRTATA(M(IAA),M(IANOP1),LE)
         L1      = IANOP1+22*NT-1
         M(L1+1) = ICHAR4(NOM)
         M(L1+2) = IANF
         M(L1+3) = LNF
         M(L1+4) = NTYP
         CALL TRCHTA(ICOMM,M(L1+5),18)
         M(IANOP0+30) = M(IANOP0+30)+1
         M(IANOP0+31) = NTAC
      END IF
C
      IANEVE = 0
      LNEVE  = NP+1
      CALL READRE(NTY,':NEV',IANEVE,LNEVE,M,NN)
C
C  CONSTRUCTION DU TABLEAU NEVE DE NP+1 VALEURS
C  NEVE(1) = 0 , NEVE(I+1)-NEVE(I) = NOMBRE D ELEMENTS CONTENANT LE
C  SOMMET I -------------------------------------------------------
      CALL TAV1(NE,NP,NCOPNP,M(IANOP5),LNEC,M(IANEVE))
      IANEC  = 0
      CALL READRE(NTY,':NEC',IANEC,LNEC,M,NN)
      LNVOI  = LNEC+NP
      IAVOI  = 0
      CALL READRE(NTY,':NVO',IAVOI,LNVOI,M,NN)
C
C  CONSTRUCTION DU TABLEAU NVOI CONTENANT LES SOMMETS VOISINS D-UN
C  SOMMET
C  MODIFICATION DE NEVE DEVIENT NEVE(1) = 0  NEVE(I+1)-NEVE(I)
C  NOMBRE DE SOMMETS VOISINS DU SOMMET I
C  ---------------------------------------------------------------
      CALL TAV2(NE,NP,NCOPNP,LNEC,M(IANOP5),M(IANEVE),M(IANEC),M(IAVOI))
      CALL TUER(':NEC',M)
C
C  CONSTRUCTION DU TABLEAU IFRO DE NP+1 VARIABLES
C  IFRO(1) = LARGUEUR DE BANDE IFRO(I+1) = NO DE REFERENCE DU POINT I
C  ------------------------------------------------------------------
      CALL APFRO(NP,NE,M(IANOP5),NCOPNP,M(IANF),NP1,M(IANEVE),LDEP)
      CALL READRE(NTY,':IND',IAIND,NP1,M,NN)
      CALL READRE(NTY,':DEP',IADEP,LDEP,M,NN)
C
C  CONSTRUCTION DES TABLEAUX IND ET NDEP. IND EST L'EQUIVALENT DE NVOI
C  POUR LES POINTS INTERNES; IND EST SON POINTEUR
C  -------------------------------------------------------------------
      CALL COMPAT(NP,NP1,LDEP,M(IANEVE),M(IAIND),M(IADEP),M(IAVOI),
     +            M(IANF+1))
      CALL TUER(':NVO',M)
C      ---------------------------------------------
C      ------      APPEL DE L'ALGORITHME      ------
C      ---------------------------------------------
      CALL PIGRA1(M(IANOP4),M(IAIND),M(IANEVE),M(IADEP),NP1,NE,
     +            M(IANOP5),NP,NCOPNP)
C
C     SAUVEGARDE
C     ----------
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNOPS,
     +            ICNOPS,            NMOT)
      CALL TUER(':IND',M)
      CALL TUER(':DEP',M)
      CALL TUER(':NEV',M)
      IF(NCOPNP .NE. 1) CALL TUER(NOM,M)
      IF ( IMPRE .GT. 2 ) WRITE(IMPRIM,102) NFNOPS
      IF ( IMPRE .NE. 0 ) WRITE(IMPRIM,101)
      END
