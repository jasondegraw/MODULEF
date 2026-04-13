      subroutine zglist(nbname,name,refnam,siznam,typnam,adrgen,extern
     +    ,valid,descri,mem,rmem,dmem,sizmem,ivalnam,rvalnam,dvalnam
     +    ,gener,sizgen,fncara)
      integer sizmem
      include 'zgparam.ins'
c*****************************************************************
c     nbname :nombre d'identificateurs memorises
c     name :tableau des identificateurs
      character name(mxcara)*1
c     DESCRIPTION D'UN IDENTIFICATEUR.........................
c     refnam :pointe sur name (debut de l'identificateur)
c     siznam :nombre de caracteres de l'identificateur )
c     typnam :type de l'identificateur(label/typ/proc...) si <0 param formel
c                                                            ==================
c     adrgen = adresse d'implantation de l'identificateur en code genere
c     valid = si typnam=label  adresse du label
c             si typnam=reel   adresse du descripteur dans descri
c             si typnam=double adresse du descripteur dans descri
c             si typnam=entier adresse du descripteur dans descri
c             si typnam=chaine adresse du descripteur dans descri
c             si typnam=proc   adresse du descripteur dans descri
c             si typnam=fentier,...   adresse du descripteur dans descri
      integer refnam(mxname),siznam(mxname),nbname
      integer typnam(mxname),adrgen(mxname)
      integer valid(mxname)
      integer extern(mxname)
      integer fncara(mxname)
c     descripteur de tableau : nb-indices *(borne inf,borne sup)
c     descripteur de proc    : nb param
      integer descri(mxname*5)
      integer mem(sizmem)
      real rmem(sizmem)
      double precision dmem(sizmem/2)
c     tableaux des valeurs si l'identificateur est un parameter
      integer          ivalnam(mxname)
      real             rvalnam(mxname)
      double precision dvalnam(mxname)
c     si chaine ivalnam= nombre de caracteres      
c     si function ivalnam=adresse de la valeur de la fonction
c                  fncara= nombre de caracteres de la fonction
      integer sizgen
      integer gener(sizgen)
c******************************************************************
      external zgtype
      character*8 zgtype

      integer i,j,k,n,l
      character*8 ff(-1:1)
      data ff/'FORMEL','INCONNU','VARIABLE'/
             
      print*,'............... LISTE DES IDENTIFICATEURS ...............'
      do i=1,nbname
        print*,i,': nom="',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
     +          ,' type= ',zgtype(1000*typnam(i)),' '
     +          ,ff(sign(1,typnam(i)))
     +          ,' adrgen=',adrgen(i)
     +          ,' valid=',valid(i)
        if(typnam(i).lt.0)then
c         variable formelle
          if(typnam(i).eq.chaine)then
            print*,'        nombre de caracteres:',ivalnam(i)
          endif
          if(typnam(i).eq.proc)then
            print*,'       SUBROUTINE FORMELLE CAS NON TRAITE'
          elseif(typnam(i).eq.fentier)then
            print*,'       INTEGER FUNCTION FORMELLE CAS NON TRAITE'
          elseif(typnam(i).eq.freel)then
            print*,'       REAL FUNCTION FORMELLE CAS NON TRAITE'
          elseif(typnam(i).eq.fdouble)then
            print*,'       DOUBLE PRECISION FUNCTION FORMELLE'
     +            ,' CAS NON TRAITE'
          elseif(typnam(i).eq.fbool)then
            print*,'       LOGICAL FUNCTION FORMELLE CAS NON TRAITE'
          elseif(typnam(i).eq.fchaine)then
            print*,'       CHARACTER FUNCTION FORMELLE CAS NON TRAITE'
          elseif(typnam(i).eq.label)then
            print*,'       adresse=',adrgen(i)
          else
            n=descri(valid(i))
            if(n.eq.0)then
              print*,'       SCALAIR en',adrgen(i)
            else
              print*,'       TABLEAU de',n/2,' indice(s) en'
     +              ,adrgen(i)
            endif
            do j=1,n,2
              print*,'      ',j,' adresse borne inf=',descri(valid(i)+j)
     +                     ,' : adresse borne sup=',descri(valid(i)+j+1)
            enddo
          endif
        else
c         variable normale
          if(typnam(i).eq.chaine)then
            print*,'   chaine: nombre de caracteres:',ivalnam(i)
            print*,'        dans la memoire:',mem(adrgen(i))
          endif
          if(    typnam(i).eq.proc
     +       .or.typnam(i).eq.fentier
     +       .or.typnam(i).eq.freel
     +       .or.typnam(i).eq.fbool
     +       .or.typnam(i).eq.fdouble
     +       .or.typnam(i).eq.fchaine
     +    )then
            if(typnam(i).eq.fchaine)then
              print*,'   fchaine: nombre de caracteres:',fncara(i)
              print*,'            dans la memoire:',mem(ivalnam(i))
            endif
            n=descri(valid(i))
            l=descri(valid(i)+1)
            print*,'        nombre de parametres=',n
            if(adrgen(i).le.vide)then
              print*,'        subroutine / function EXTERNAL'
              print*,'            apellee en:'
              j=adrgen(i)
100           continue
              if(j.lt.vide)then
                print*,'              zglist:    j=',j
                j=gener(abs(j))
                goto 100
              endif  
            endif
            if(l.gt.0)then
              do j=1,n
                print*,'       adresse parametre',n-j+1,' =',descri(l)
                l=descri(l+1)
              enddo
            else
              print*,'       procedure deja definie '
            endif
            if(typnam(i).ne.proc)then
              print*,'        adresse de la valeur de la function:'
     +              ,ivalnam(i)
            endif
          elseif(typnam(i).eq.label)then
            print*,'       adresse de l''adresse=',adrgen(i)
          elseif(typnam(i).eq.pentier)then
            print*,'       valeur=',ivalnam(i)
          elseif(typnam(i).eq.preel)then
            print*,'       valeur=',rvalnam(i)
          elseif(typnam(i).eq.pdouble)then
            print*,'       valeur=',dvalnam(i)
          elseif(typnam(i).eq.pbool)then
            print*,'       valeur=',ivalnam(i)
          else
            if(extern(i).ne.0)then
              print*,'            EXTERNAL  ( appartient a un common)'
            endif
            n=descri(valid(i))
            if(n.eq.0)then
              print*,'       SCALAIR en',adrgen(i)
            else
              print*,'       TABLEAU de',n/2,' indice(s) en'
     +              ,adrgen(i)
            endif
            do j=1,n,2
              print*,'      ',j,' borne inf=',descri(valid(i)+j)
     +                         ,' : borne sup=',descri(valid(i)+j+1)
            enddo
          endif
        endif
      enddo
      print*,'............FIN LISTE DES IDENTIFICATEURS ...............'
      end
