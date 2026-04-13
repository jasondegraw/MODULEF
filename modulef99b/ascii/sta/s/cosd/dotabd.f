      SUBROUTINE DOTABD(M,NOMBIB,ICODEL,NDSD,NDIM,NIMAIL,NIMAUX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  DOTABD :  CONSTRUCTION DES TABLEAUX , PAR APPEL A LA BIBLIOTHEQUE
C  ------    DES TYPES D ELEMENT , MAI2 4 5 6 7 8 9 A ... K
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  NOMBIB : NOM DE LA BIBLIOTHEQUE
C  ICODEL : TABLEAU DES NOMS DES TYPES D ELEMENT PAR SOUS DOMAINE
C  NDSD   : NOMBRE DE SOUS DOMAINES
C  NIMAIL : NIVEAU DE LA SD MAIL
C  NIMAUX : NIVEAU D'UNE SD MAIL AUXILIAIRE ET PLUS 'PETITE'
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D LEROY  PL GEORGE
C  ...................................................................
      CHARACTER*4 CHAR4,NA(6)
      DIMENSION M(*),ICODEL(*)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON/TRAVA1/NTITR(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/MCMAIL(67)
      DATA NA /'PERS','THER','ELAS','FLUI','ELNL','MAXW'/
C
C    RECHERCHE DES CODES DES TYPES D ELEMENTS
C    ----------------------------------------
      NDSS   = MAX(NDSD,1)
      LACT   = 0
C    NCOD1 : LISTE DES CODES DES TYPES D ELEMENT  POUR LE MAILLAGE
      IACOD1  = 0
      LCOD1   = NDSS*16
      CALL READRE(1,'COD1',IACOD1,LCOD1,M,NRET)
      M(IACOD1) = 0
      J2   = 0
      NTYP = 0
      NDSD2 = NDSD*2
      DO 2 NDS=1,NDSD2
         J2 = J2 + NTYP + 1
         NTYP = 2 * ICODEL(J2)
         IF ( NTYP .EQ. 0 ) GO TO 2
         NTY  = NTYP + J2 - 1
         DO 1 IV=J2,NTY,2
            I1 = ICODEL(IV+1)
            I2 = ICODEL(IV+2)
            NRECH = 1
            CALL DOBIEL(M,NOMBIB,I1,I2,NCOD,NRECH)
C          TEST SI LE CODE EST DEJA DANS LA LISTE
            CALL DOTCOD(NCOD,M(IACOD1),LACT)
    1    CONTINUE
    2 CONTINUE
C    ----------------------------------------------
C    CONSTRUCTION DES TABLEAUX POUR LE PREMIER TYPE
C    -------------------------------------------------
      NCOD  = M(IACOD1)
      NRECH = 2
      ICOD  = NCOD / 100000
      NCO   = NCOD - ICOD * 100000
      NOMBIB= ICHAR4(NA(ICOD+1))
C
C    DOBIEL APPEL DOMAIL ( LECTURE DU SP DE DEFINITION )
C    ---------------------------------------------------
      ICHA = 1
      CALL CHARCO(M,ICHA,NIMAIL)
C    CREATION DES TABLEAUX CORRESPONDANTS DE LA SD
      CALL DOBIEL(M,NOMBIB,I1,I2,NCO,NRECH)
      IAMAIY = 0
      CALL SAUCSD(M,'MAIL',NIMAIL,MCMAIL,67,NMAIY,IAMAIY)
      IF ( LACT .EQ. 1 ) GO TO 4
C
      DO 3 I=2,LACT
C       --------------------------------------------
C       CONSTRUCTION DES TABLEAUX POUR LE I-EME TYPE
C       --------------------------------------------
         NCOD = M(IACOD1+I-1)
         NRECH = 2
         ICOD  = NCOD / 100000
         NCO   = NCOD - ICOD * 100000
         NOMBIB= ICHAR4(NA(ICOD+1))
         IF ( I .EQ. 2 ) THEN
            ICHA = 0
            CALL CHARCO(M,ICHA,NIMAUX)
            IAMAIX = 0
                         ELSE
            CALL INICSD(M,'MAIL',NIMAUX,MCMAIL,67,NMAIX,IAMAIX)
         END IF
C    CREATION DES TABLEAUX CORRESPONDANTS DE LA SD
         CALL DOBIEL(M,NOMBIB,I1,I2,NCO,NRECH)
         CALL SAUCSD(M,'MAIL',NIMAUX,MCMAIL,67,NMAIX,IAMAIX)
C       --------------------------------------------------------
C       REFONTE DES TABLEAUX DU I-EME TYPE AVEC CEUX CREES AVANT
C       --------------------------------------------------------
         CALL REFONT(M,M,NDSD,NDIM,NIMAIL,NIMAUX)
         CALL SAUCSD(M,'MAIL',NIMAIL,MCMAIL,67,NMAIY,IAMAIY)
    3 CONTINUE
      CALL TUERSD(M,'MAIL',NIMAUX,0)
    4 CALL TUER('COD1',M)
      END
