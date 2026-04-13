      SUBROUTINE WRNOPW(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ECRITURE D'UNE SD NOPO A PARTIR DE :
C  ---     UN FICHIER DE COORDONNEES ET UN  FICHIER  DE VOLUMES 
C     OU   UN FICHIER DE POINTS ET UN  FICHIER  DE FACES
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  *********
C  ATTENTION : LES SUFFIXES SONT EN MAJUSCULES ET EN MINUSCULES
C  *********  
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. GOLGOLAB  (REVU P.L. G.  1992)  INRIA
C  .....................................................................
      PARAMETER(LRECL=2**22)
      INTEGER M(*),NZNOPO(19)
      CHARACTER*80 NOMFIC,REP,NSUF*7,NUMALP*1,CHAR4*4,MINUSC*1
      EXTERNAL MINUSC,NUMALP
C
      COMMON/ALNOPO/NNOPO,NNOP0,IANOP0,LNOP0,
     +                    NNOP1,IANOP1,LNOP1,
     +                    NNOP2,IANOP2,LNOP2,
     +                    NNOP3,IANOP3,LNOP3,
     +                    NNOP4,IANOP4,LNOP4,
     +                    NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NNOPO,NZNOPO(1))
C
   10 FORMAT(' DONNEZ LE PREFIXE DES FICHIERS (OU HELP): ')
   20 FORMAT(' >> CREATION DU FICHIER : ',A)
C
      IMP = IINFO('I')
C
      PRINT*,'========================================================='
      PRINT*,'===== MODULE WRNOXX: ECRITURE D''UNE SD NOPO ',
     +       '============='
      PRINT*,'========================================================='
      PRINT*   
      MINUS = 0
    1 WRITE(IMP,10)
      NOMFIC = ' '
      RE   P = ' '
      CALL LIBCAR(REP)
      NOMFIC = REP
      CALL CORREC(REP)
      IF ( REP .EQ. 'HELP' ) CALL HELP('?','WRNOXX','WRNOXX',*1)
      L = LENSTR(NOMFIC)
C ==== RECHERCHE DES FICHIERS ===
      CALL TRUNIT(NFP)
      CALL OUVRIR(NFP,NOMFIC(1:L)//'.COOR','OLD,FORMATTED',0,IOSTAT)
      IF ( IOSTAT .EQ. 0 ) THEN
         PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.COOR' 
         MINUS = MINUS + 1 
C        -----------------------------------------------------
C        ---  .COOR EST TROUVE , ON CHERCHE ALORS .VOL OU .vol 
C        -----------------------------------------------------
      ELSE
         CALL OUVRIR(NFP,NOMFIC(1:L)//'.coor','OLD,FORMATTED',0,IOSTAT)
         IF ( IOSTAT .EQ. 0 ) THEN
            PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.coor' 
C        -----------------------------------------------------
C        ---  .coor EST TROUVE , ON CHERCHE ALORS .VOL OU .vol
C        -----------------------------------------------------
         ELSE 
C        -------------------------------------------------------
C        ---  .COOR OU .coor N'EST PAS TROUVE , ON CHERCHE ALORS 
C             .POINTS OU .points 
C        -------------------------------------------------------
            CALL OUVRIR(NFP,NOMFIC(1:L)//'.POINTS','OLD,FORMATTED',0,
     +                  IOSTAT)
            IF ( IOSTAT .EQ. 0 ) THEN
               PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.POINTS' 
               MINUS = MINUS + 1 
C        -----------------------------------------------------------
C        ---  .POINTS EST TROUVE , ON CHERCHE ALORS .FACES OU .faces
C        -----------------------------------------------------------
            ELSE
               CALL OUVRIR(NFP,NOMFIC(1:L)//'.points','OLD,FORMATTED',
     +                     0,IOSTAT) 
               IF ( IOSTAT .EQ. 0 ) THEN
                  PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.points'
C        -----------------------------------------------------------
C        ---  .points EST TROUVE , ON CHERCHE ALORS .FACES OU .faces
C        -----------------------------------------------------------
               ELSE
                  CALL BIP(1)
                  PRINT*,'>> ON N''A PAS TROUVE UN FICHIER "POINTS"',
     +             ' AVEC LE PREFIXE ',NOMFIC(1:L)
                  CLOSE(NFP)
                  GOTO 1
C        -------------------------------------------------------
C        ---  .POINTS OU .points N'EST PAS TROUVE , RETOUR
C        -------------------------------------------------------
               END IF 
            END IF
            CALL TRUNIT(NFF)
            CALL OUVRIR(NFF,NOMFIC(1:L)//'.FACES','OLD,FORMATTED',0,
     +                  IOSTAT) 
            IF ( IOSTAT .EQ. 0 ) THEN
               PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.FACES' 
               MINUS = MINUS + 1 
C        -----------------------------------------------------
C        ---  .FACES EST TROUVE , ON CONTINUE EN 50
C        -----------------------------------------------------
               GO TO 50
            ELSE
               CALL OUVRIR(NFF,NOMFIC(1:L)//'.faces',
     +                     'OLD,FORMATTED',0,IOSTAT) 
               IF ( IOSTAT .EQ. 0 ) THEN
                  PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.faces'
C        -----------------------------------------------------
C        ---  .faces EST TROUVE , ON CONTINUE EN 50
C        -----------------------------------------------------
                   GOTO 50
               ELSE
                   CALL BIP(1)
                   PRINT*,'>> ON N''A PAS TROUVE UN FICHIER "FACES"',
     +             ' AVEC LE PREFIXE ',NOMFIC(1:L)
                   CLOSE(NFF)
                   GOTO 1
C        -------------------------------------------------------
C        ---  .FACES OU .faces N'EST PAS TROUVE , RETOUR
C        ------------------------------------------------------- 
               END IF  
            ENDIF
         ENDIF
      ENDIF
      CALL TRUNIT(NFF)
      CALL OUVRIR(NFF,NOMFIC(1:L)//'.VOL','OLD,FORMATTED',0,IOSTAT)
      IF ( IOSTAT .EQ. 0 ) THEN
         PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.VOL'
         MINUS = MINUS + 1 
C        -----------------------------------------------------
C        ---  .VOL EST TROUVE , ON CONTINUE
C        -----------------------------------------------------
      ELSE
         CALL OUVRIR(NFF,NOMFIC(1:L)//'.vol','OLD,FORMATTED',0,IOSTAT) 
         IF ( IOSTAT .EQ. 0 ) THEN
            PRINT*,'> ON A TROUVE: ',NOMFIC(1:L)//'.vol'
C        -----------------------------------------------------
C        ---  .vol EST TROUVE , ON CONTINUE
C        -----------------------------------------------------
         ELSE  
            CALL BIP(1)
            PRINT*,'>> ON N''A PAS TROUVE UN FICHIER',
     +             ' AVEC LE PREFIXE ',NOMFIC(1:L)
            CLOSE(NFP)
            GOTO 1  
         END IF
      ENDIF
C
  50  CONTINUE
      NSUF = ' '
      I = -1
   2  IF ( I .EQ. -1 ) THEN   
         IF ( MINUS .GE. 1 ) THEN
            NSUF = '.NOPO'
         ELSE
            NSUF = '.nopo'
         END IF
      ELSE
         IF ( MINUS .GE. 1 ) THEN
            NSUF = '.NOPO.'//MINUSC(NUMALP(I))
         ELSE
            NSUF = '.nopo.'//MINUSC(NUMALP(I))
         END IF
      ENDIF
      CALL TRUNIT(NFNOPO)
      CALL OUVRIR(NFNOPO,NOMFIC(1:L)//NSUF,'NEW,UNFORMATTED',0,IOSTAT)
      IF(IOSTAT.NE.0)GOTO 100
      WRITE(IMP,20) NOMFIC(1:L) // NSUF
C
      CALL INICSD(M,'NOPO',1,NZNOPO,19,NCNOPO,IACOM)
      LNOP0 = 32
      CALL READRE(1,CHAR4(NNOP0),IANOP0,LNOP0,M,NRET)
      CALL INTAB0('NOPO',1,0,M(IANOP0))
      LNOP2 = 27
      CALL READRE(1,CHAR4(NNOP2),IANOP2,LNOP2,M,NRET)
C
      READ(NFP,*) NPO
C
      LNOP4 = 3 * NPO
      CALL READRE(2,CHAR4(NNOP4),IANOP4,LNOP4,M,NRET)
      CALL READRE(1,'REFP',IAREFP,NPO,M,NRET)
      CALL MAXTAM(M,IAMAX,LMAX)
      LMAX = LMAX - 1000
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LMAX,M,NRET)
C
      CALL WRNOPO(NFP,NFF,M(IANOP2),M(IANOP4),M(IANOP5),M(IAREFP))
C
      LNOP5 = M(IANOP2+25)
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,NRET)
      CALL SDSAUV(M,'NOPO',NFNOPO,1,NZNOPO,19,NCNOPO,IACOM,NMOSDS)
C
      RETURN
  100 I = I + 1
      GOTO 2
      END
