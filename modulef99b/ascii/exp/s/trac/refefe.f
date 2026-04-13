      SUBROUTINE REFEFE
C ======================================================================
C BUT : CALCULER LES FENETRES POUR L'INTERACTIF REFEXX
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA 1988
C ======================================================================
C
      REAL LARG,LARG1,HAUT1
C
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C
 1000 FORMAT(' REFEFE >> FENETRE TROP ETROITE')
 1002 FORMAT(' REFEFE >> FENETRE PAS SUFFISAMMENT HAUTE')
C
      IMP = IINFO('I')
C
C == INTERROGER LE TERMINAL SUR LA TAILLE DE L'ECRAN (EN CENTIMETRES)==
      CALL SZSCRN(XMIE,XMAE,YMIE,YMAE)
C
      LARG = XMAE - XMIE
C          = LARGEUR
      HAUT = YMAE - YMIE
C          = HAUTEUR
C
      IF ( LARG .LT. 15 ) THEN
         WRITE(IMP,1000)
CCC         CALL TILT
      ENDIF
C
      IF ( HAUT .LT. 15 ) THEN
         WRITE(IMP,1002)
CCC         CALL TILT
      ENDIF
C
C == DESSIN DE L'ECRAN :
C
C ORIGINE
C ICI:
C --->[---------------------------------------------][----------] ^
C     [                                             ][ FENETRE  ] ! 3 CM
C     [                                             ][  NO 2    ] !
C     [                                             ][==========] ^
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][ FENETRE  ]
C     [               ( DESSIN )                    ][  NO 3    ]
C     [                                             ][          ]
C     [           FENETRE NUMERO 1                  ][ ( MENU ) ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [                                             ][          ]
C     [---------------------------------------------][          ]
C     [      FENETRE NO 4 : ENTREE CLAVIER          ][          ]
C     [---------------------------------------------][----------]
C
C     < ----------- LARG - 5 CM -------------------> <-- 5 CM -->
C
C      LARG1 = 5.
C      HAUT1 = 3.
C      F4    = .8
       LARG1 = MIN(5., LARG / 6.)
       HAUT1 = HAUT / 7.
       F4 = HAUT / 29.
       HAUTM = HAUT - HAUT1
C
C == FENETRE 1
      XMIF(1) = XMIE
      XMAF(1) = XMAE - LARG1
      YMIF(1) = YMIE + F4
      YMAF(1) = YMAE
C == FENETRE 2
      XMIF(2) = XMAE - LARG1
      XMAF(2) = XMAE
      YMIF(2) = YMAE - HAUT1
      YMAF(2) = YMAE
C == FENETRE 3
      XMIF(3) = XMAE - LARG1
      XMAF(3) = XMAE
      YMIF(3) = YMIE
      YMAF(3) = YMAE - HAUT1
C === FENETRE 4
      XMIF(4) = XMIE
      XMAF(4) = XMAE - LARG1
      YMIF(4) = YMIE
      YMAF(4) = YMIE + F4
C === FENETRE 5 : LOUPE , VALEUR PAR DEFAUT
      XMIF(5) = XMIE + .2
      XMAF(5) = XMIE + MAX(LARG /7.,1.)
      YMIF(5) = YMAE - MAX(HAUT/6.,1.)
      YMAF(5) = YMAE - .2
C
C == LES AUTRES VARIABLES DU COMMON SONT INUTILISEES ICI ==
C === TAILLE DES CARACTERES EN FONCTION DE LA TALLLE DES FENETRES
      CALL FENTXG(2,MIN(F4*0.55,0.35))
      CALL FENTXT(1,MIN(0.23,HAUTM/50.))
      CALL FENTXT(2,MIN(0.23,HAUTM/50.))
C
      END
