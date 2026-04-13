      SUBROUTINE AIGUNO(M,NOPT,NITER,NFNOPE,NINOPE,NFNOPS,NINOPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  ESSAYER DE RENDRE AIGU TOUS LES TRIANGLES D'UN MAILLAGE 2D
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M          : LE SUPER TABLEAU
C  NOPT       : INUTILE
C  NITER      : NOMBRE D'ITERATIONS (2 EST CONSEILLE)
C  NOPT       : 0 = MARQUAGE DES ELEMENTS OBTUS : SD A - 10 (GRAPHIQUE)
C               SINON CALCUL
C  NF(NI)NOPE : LA S.D. E. NOPO
C  NF(NI)NOPS : LA S.D. S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : J.M. NIZARD P.L. GEORGE
C  ...................................................................
      INTEGER M(*),NZNOPO(19)
      CHARACTER*4 NOMT,CHAR4,ICOMM*72
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFILL(3)
      LOGICAL IN
      EQUIVALENCE (NZNOPO(1),NENOPO)
      DATA ICOMM/'1ERECOMP.=NBRE MAX DE VOISINS.I-EME COMP.=NO. DE REFER
     +ENCE DU SOMMET I-1'/
 1000  FORMAT(1X,78('&')/' MODULE AIGUNO : ',20A4/1X,78('&'))           #F
 1100  FORMAT(/' ***   ITERATION NUMERO ',I6/)                          #F
 1010  FORMAT(1X,78('&')/' FIN DU MODULE AIGUNO '/1X,78('&'))           #F
  100 FORMAT(/' ** ERREUR AIGUNO : NTRI ET NE DIFFERENTS ')             #F
  200 FORMAT(/' ** ERREUR AIGUNO : NCOPNP NUL ')                        #F
C1000 FORMAT(1X,78('&')/' MODULE AIGUNO : ',20A4/1X,78('&'))            #GB
C1100 FORMAT(/' ***   ITERATION NUMBER ',I6/)                           #GB
C1010 FORMAT(1X,78('&')/' END OF MODULE AIGUNO '/1X,78('&'))            #GB
C 100 FORMAT(/' ** ERROR AIGUNO : NTRI AND NE DIFFERENT ')              #GB
C 200 FORMAT(/' ** ERROR AIGUNO : NCOPNP IS ZEROL ')                    #GB
C
      IMPRIM = IINFO('IMPRIMANTE')
      IF (IMPRE.GT.0) WRITE (IMPRIM,1000) NTITRE
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPE,ICNOPE)
C
C   ------   PREPARATION EN VUE DE LA SAUVEGARDE   ------
C
      IF ( NINOPS .NE. NINOPE ) THEN
         CALL TUERSD( M,'NOPO',NINOPS,0)
         CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNOPS,ICNOPS)
         CALL SAUCSD(M,'NOPO',NINOPS,NZNOPO,19,NCNOPS,ICNOPS)
      ELSE
         NCNOPS = NCNOPE
         ICNOPS = ICNOPE
      END IF
C
      IAE  = ICNOPE
      IA0E = M( IAE + 2 )
      IA1E = M( IAE + 5 )
      IA2E = M( IAE + 8 )
C      IA3E = M( IAE + 11 )
      IA4E = M( IAE + 14 )
      IA5E = M( IAE + 17 )
C
C
C      NDIM   = M( IA2E )
      NCOPNP = M( IA2E + 3 )
      NE     = M( IA2E + 4 )
      NTRI   = M( IA2E + 7 )
      NP     = M( IA2E + 21 )
      LNOP5  = M( IA2E + 25 )
C
      IF ( NTRI .NE. NE ) THEN
         WRITE (IMPRIM,100) NTRI,NE
         RETURN
      END IF
      IF ( NCOPNP .EQ. 0 ) THEN
         WRITE (IMPRIM,200) NCOPNP
         RETURN
      END IF
C     ---------------------------------
C     ------   LA S.D.S. NOPO    ------
C     ---------------------------------
      IAS  = ICNOPS
C     ---   TABLEAU 0 :
      NTABIN = M( IA0E + 31 )
      NTABSD = NTABIN + 1
      NOMT = CHAR4( M(IAS + 1 ) )
      LONG = 32
      CALL READRE (1,NOMT,IA0S,LONG,M,NRET)
      CALL INTAB0('NOPO',NINOPS,NTABSD,M(IA0S))
      M( IAS + 2)   = IA0S
      M( IAS + 3)   = LONG
C     ---   TABLEAU 1  (DEBUT = RECOPIE, FIN PLUS TARD) :
      NOMT = CHAR4( M(IAS + 4 ) )
      LONG = 22 * NTABSD
      CALL READRE (1,NOMT,IA1S,LONG,M,NRET)
      IF ( NTABIN .NE. 0 ) THEN
         CALL TRTATA(M(IA1E),M(IA1S),22*NTABIN)
      END IF
      M( IAS + 5)   = IA1S
      M( IAS + 6)   = LONG
C     ---   TABLEAU 2 :
      NOMT = CHAR4( M(IAS + 7 ) )
      LONG = 27
      CALL READRE (1,NOMT,IA2S,LONG,M,NRET)
      CALL TRTATA(M(IA2E),M(IA2S),LONG)
      M( IAS + 8)   = IA2S
      M( IAS + 9)   = LONG
C     ---   TABLEAU 3 :
      IA3S = 0
      M( IAS + 11)  = IA3S
      M( IAS + 12)  = IA3S
C     ---   TABLEAU 4 (TAMPON) :
      NOMT ='AIG4'
      NPMAX = 2 * NP
      CALL READRE (2,NOMT,IA4T,2*NPMAX,M,NRET)
C     ---   TABLEAU 5 :
      NOMT = CHAR4( M(IAS + 16 ) )
      LONG = 2 * LNOP5
      CALL READRE (1,NOMT,IA5S,LONG,M,NRET)
      M( IAS + 17 ) = IA5S
      M( IAS + 18 ) = LONG
C     --------------------------------------------------
C     CONVERSION DE LA S.D. NOPO
C     --------------------------------------------------
      NEMAX = 2 * NE
      CALL READRE (1,'SIMP',IASIMP,3*NEMAX,M,NRET)
      CALL READRE (1,'VOIS',IAVOIS,3*NEMAX,M,NRET)
      CALL READRE (1,'ELEM',IAELEM,7*NEMAX,M,NRET)
      CALL READRE (1,'POAR',IAPOAR,6*NE,M,NRET)
      CALL READRE (1,'TRAR',IATRIA,3*NE,M,NRET)
      CALL AIGUN0(M,IA2E,IA4E,IA5E,NE,NP,M(IASIMP),M(IAELEM),
     +            M(IAVOIS),M(IAPOAR),M(IATRIA))
      CALL TUER('POAR',M)
      CALL TUER('TRAR',M)
C     --------------------------------------------------
C     EVALUATION ET CALCUL DES ANGLES
C     --------------------------------------------------
      CALL READRE (2,'ANGL',IAANGL,3*NEMAX,M,NRET)
      IN = .TRUE.
      CALL CALANG(NE,NP,M(IA4E),M(IASIMP),M(IAANGL),IN,NBOBTU)
C     --------------------------------------------------
C     ALGORITHME
C     --------------------------------------------------
      LONG = NPMAX + 1
      NOMT = 'IFRO'
      CALL READRE(1,NOMT,IAFRO,LONG,M,NRET)
      LONG = NPMAX
      NOMT = 'AIGI'
      CALL READRE(3,NOMT,IAINT,LONG,M,NRET)
C
      CALL TRTATA(M(IA4E),M(IA4T),2*NP)
      NENEW = NE
      NPNEW = NP
      NTNEW = NTRI
      CALL AIGINT(NP,NPMAX,NE,M(IAFRO),M(IASIMP),M(IAELEM),
     +            M(IAVOIS),M(IAINT))
      IF ( NOPT .EQ. 0 ) GO TO 10
C
      ITOUR = 0
      NBINIT = NBOBTU
C
    1 CONTINUE
      IN = .FALSE.
      ITOUR = ITOUR + 1
      IF ( IMPRE .GE. 5 ) THEN
         WRITE (IMPRIM,1100) ITOUR
      END IF
      CALL AIGU11(NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +            M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      CALL AIGU12(NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +     M(IAINT),M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      IOPT = 0
      CALL AIGU13(IOPT,NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +     M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      IOPT = 1
      CALL AIGU13(IOPT,NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +     M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      IOPT = 2
      CALL AIGU13(IOPT,NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +      M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      CALL AIGU14(NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +     M(IAINT),M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      CALL CALANG(NENEW,NPNEW,M(IA4T),M(IASIMP),M(IAANGL),IN,NBOBTU)
      IF ( NBOBTU .EQ. NBINIT ) GO TO 2
      NBINIT = NBOBTU
      IF ( ITOUR .LT. NITER .AND. NBOBTU .GT. 0 ) GO TO 1
    2 CONTINUE
      CALL AIGU11(NENEW,NEMAX,NPNEW,NPMAX,NTNEW,NBOBTU,M(IA4T),
     +            M(IASIMP),M(IAELEM),M(IAVOIS),M(IAANGL),M(IAFRO))
      CALL CALANG(NENEW,NPNEW,M(IA4T),M(IASIMP),M(IAANGL),IN,NBOBTU)
      GO TO 11
   10 CONTINUE
      CALL MARQUE(NENEW,NPNEW,M(IASIMP),M(IAELEM),M(IA4T),M(IAANGL))
   11 CONTINUE
      CALL TUER('ANGL',M)
C     --------------------------------------------------
C     SAUVEGARDE : PASSAGE A LA S.D. NOPO
C     --------------------------------------------------
      NEF = 0
      DO 4 I=1,NENEW
         IF ( M( IASIMP + 3*(I-1) ) .GT. 0 ) THEN
            DO 3 J=1,3
               IV = M( IAVOIS + 3*(I-1) + J - 1 )
               IF ( IV .EQ. 0 ) THEN
C                 ---   UNE ARETE FRONTIERE  ---
                  NEF = NEF + 1
                  GO TO 4
               END IF
    3       CONTINUE
         END IF
    4 CONTINUE
C
      LONG = NPMAX
      NOMT = 'AIGP'
      CALL READRE(1,NOMT,INDIC,LONG,M,NRET)
C     ---   NOP2 NOP5 ET IFRO   ---
      NPMAX = NPNEW
      CALL AIGUN2(NENEW,NPNEW,NTNEW,NEF,M(IASIMP),M(IAVOIS),M(IAELEM),
     +            M(IA2S),M(IA5S),M(IAINT),M(IAFRO),M(INDIC))
      CALL TUER('VOIS',M)
      CALL TUER('AIGI',M)
      CALL TUER('SIMP',M)
      CALL TUER('ELEM',M)
C     ---   NOP4 ---
      NOMT = CHAR4( M(IAS + 13 ) )
      LONG = 2 * NPNEW
      CALL READRE (2,NOMT,IA4S,LONG,M,NRET)
      M( IAS + 14 ) = IA4S
      M( IAS + 15 ) = LONG
      CALL AIGUN3(NPMAX,M(IA4T),M(IA4S),M(INDIC))
      CALL TUER('AIGP',M)
C     ---   LE TABLEAU ASSOCIE NOUVEAU :
      LONG = NPNEW + 1
      NOMT = 'IFRO'
      CALL READRE(1,NOMT,IAFRO,LONG,M,NRET)
      IA = IA1S + 22*NTABSD - 22
      M( IA )     = ICHAR4(NOMT)
      M( IA + 1 ) = IAFRO
      M( IA + 2 ) = LONG
      M( IA + 3 ) = 1
      CALL TRCHTA(ICOMM,M(IA+4),18)
C     ---   MISE A JOUR DESCRIPTIF DES TABLEAUX DE SORTIE :
      NOMT = CHAR4( M(IAS + 16 ) )
      LONG = M( IA2S + 25 )
      CALL READRE (1,NOMT,IA5S,LONG,M,NRET)
      M( IAS + 17 ) = IA5S
      M( IAS + 18 ) = LONG
C
      CALL TRTATA(M(IAS),NZNOPO,19)
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNOPS,ICNOPS,NMOB)
C
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1010)
      END
