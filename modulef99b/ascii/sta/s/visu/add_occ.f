      subroutine add_occ(ptf,chaine1,chaine2,n)
      integer ptf,n
      character*(*) chaine1,chaine2
c     ajout une occurence
      include 'td2d.ins'
      external find_obj,accept_occ,getnul,longg
      integer find_obj,getnul,longg
      logical accept_occ
c ======================================================================
      integer  i,k,nbso,pto,ptoc,nu,nuligg,l1,l2,dim,typag
      character*256  buf1

      l1=longg(chaine1)
      l2=longg(chaine2)
      if(l1.le.0.or.l2.le.0)return
c      print*,'ADD_OCC: l1=',l1,' l2=',l2
c      print*,'ADD_OCC:chaine1="',chaine1(1:l1),'"'
c      print*,'ADD_OCC:chaine2="',chaine2(1:l2),'"'
c      print*,'ADD_OCC:n="',n
      read(chaine1(1:1),'(i1)',err=1111)dim
      if(chaine1(3:6).eq.'topo')then
        typag=topologie
      elseif(chaine1(3:6).eq.'ssom')then
        typag=solu_som
      elseif(chaine1(3:6).eq.'selm')then
        typag=solu_elm
      endif
      pto=find_obj(chaine1(13:l1),chaine1(8:11),typag,dim)   ! nom a inserer 
      if(pto.le.0)then
        buf1=chaine1(1:l1)
        call instxt(outfil,
     +        'ERREUR:ADD_OCC:Mauvais nom: pas retrouve !"'             #FR
c    +        'ERREUR:ADD_OCC:Wrong name: we can not find it !"'        #GB
     +        //buf1//'"')
        call afftxt(outfil)
        call dring
        return
      endif
c          endroit ou l'on insert
      if(infile.eq.oui)then
        nuligg=n 
      else
        nuligg=getnul()   ! numero de la ligne cliquee
      endif
c      print*,'add_occ:nuligg=',nuligg
      if(typag.eq.topologie.and.chaine2(9:12).eq.'topo')then
        ptoc=0
      else
        ptoc=ptocc(ptf)
        i=1  ! pour la ligne separatrice 
        k=1
111     continue
        if(ptoc.gt.0)then
          if(ptobj(ptoc).gt.0.and.infile.eq.non)i=i+1
          if(i.eq.nuligg.and.infile.eq.non)then
            goto 11
          elseif(i.eq.nuligg.and.infile.eq.oui.and.typag.ne.topologie
     +    )then
            goto 11
          endif
          do nbso=1,3
            if(ptsolu(nbso,ptoc).gt.0.and.infile.eq.non)i=i+1
            if(i.eq.nuligg)goto 11
          enddo
          i=i+1 ! pour la ligne separatrice 
          k=k+1
          ptoc=nxtocc(ptoc)
          goto 111
        endif
      endif
11    continue
      if(n .eq.0 ) n=k  ! on renvoie le numero de l'objet

      if(.not.accept_occ(chaine1(13:l1),chaine1(8:11),pto,ptoc))then
        print*,'PROBLEME: ADD_OCC: nuligg=',nuligg,' i=',i          
        return
      endif
      nu=ptoc
      call creer_occ(pto,ptoc)
c      print*,'ADD_OCC: nu=',nu,' infile=',infile,' typag=',typag
c     +  ,'nuligg=',nuligg,' oui=',oui
      if(typag.eq.topologie .and.
     +    ( nu.eq.0.and.nuligg.le.1 .or. infile.eq.oui) )then
        call auto_fmark(0) ! parametres automatiques de visu pour fenetre marquee 
      else
        call auto_fmark(2) ! parametres restreints pour fenetre marquee 
      endif
      call savfen(0)   ! sauve la fenetre et initialise toute la pile 
      return
1111  continue
      buf1=chaine1(1:l1)
      call instxt(outfil,
     +        'ERREUR:ADD_OCC:Mauvais nom: Pas de dimension '           #FR
c    +        'ERREUR:ADD_OCC:Wrong name: No dimension '                #GB
     +       //'"'//buf1//'"')
      call afftxt(outfil)
      call dring
      end
