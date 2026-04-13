      SUBROUTINE SACOBS(M,NZ,NF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: SAUVEGARDER UNE S.D. COOR(BSPLIN).
C ---
C
C PARAMETRES D'ENTREE:
C -------------------
C  M  = SUPER-TABLEAU
C  NF = NUMERO DU FICHIER (OU 0 SI M.C.)
C  NZ = TABLEAU NZ(16) DE SAUVEGARDE DU COMMON
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, FEVRIER-88.
C ....................................................................
      CHARACTER NOM*4,NUMALP*1
      DIMENSION M(*),NZ(16)
C RECUPERATION DU NIVEAU
      NI          = M(NZ(3)+29)
C MODIFICATION DU NOM DES TABLEAUX ASSOCIEES
      IF (NF.GT.0) THEN
       M(NZ(3)+29) = 0
       NTCOOR      = M(NZ(3)+31)
       DO 1 I=5,NTCOOR+4
        NOM               = 'COO'//NUMALP(I)
        M(NZ(6)+22*(I-5)) = ICHAR4(NOM)
        CALL RENOMM('CO'//NUMALP(NI)//NUMALP(I),NOM,IA,L,M)
    1  CONTINUE
      ENDIF
C SAUVEGARDE DE LA S.D.
      CALL SDSAUV(M,'COOR',NF,NI,NZ,16,NC,IAC,NMOSDS)
C SAUVEGARDE DU DERNIER TABLEAU
      IF (NF.GT.0) THEN
       WRITE(NF) NZ(16),(M(NZ(15)+I-1),I=1,NZ(16))
C MODIFICATION DU NOM DES TABLEAUX ASSOCIEES
       M(NZ(3)+29) = NI
       DO 2 I=5,NTCOOR+4
        NOM               = 'CO'//NUMALP(NI)//NUMALP(I)
        M(NZ(6)+22*(I-5)) = ICHAR4(NOM)
        CALL RENOMM('COO'//NUMALP(I),NOM,IA,L,M)
    2  CONTINUE
      ENDIF
      END
