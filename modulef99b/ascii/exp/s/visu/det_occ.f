      subroutine det_occ(ptf,chaine1,chaine2,n)
      integer ptf,n
      character*(*) chaine1,chaine2
c     suprime une occurence
      include 'td2d.ins'
      include 'bds.ins'
      external getnul,longg,retirer_obj
      integer getnul,longg
      logical retirer_obj
c ======================================================================
      integer  i,k,nbso,ptoc,nuligg,l1,l2,pto1,ptoc1,pto,typag
      character*256 buf1
      logical boole

      l1=longg(chaine1)
      l2=longg(chaine2)
      if(l1.le.0.or.l2.le.0)return
c      print*,'DET_OCC: l1=',l1,' l2=',l2
c      print*,'DET_OCC:chaine1="',chaine1(1:l1),'"'
c      print*,'DET_OCC:chaine2="',chaine2(1:l2),'"'
      if(chaine1.eq.'all')then
        do pto=1,nbobj
          pto1=pto
          do i=1,level
            ptf=stkfen(i)
            ptoc=ptocc(ptf)   ! destruction des occurences de l'objet dans chaque fenetre 
            if(ptoc.ne.0)then  ! pour chaque occurence on essaie de detruire
              ptoc1=nxtocc(ptoc)
              boole=retirer_obj(chaine1,ptf,ptoc,.false.)
            endif
          enddo
        enddo
cx        call aldyimc(m)
        return
      endif
      if(chaine1(3:6).eq.'topo')then
        typag=topologie
      elseif(chaine1(3:6).eq.'ssom')then
        typag=solu_som
      elseif(chaine1(3:6).eq.'selm')then
        typag=solu_elm
      endif
c     endroit ou l'on detruit
      if(infile.eq.oui)then
        nuligg=n 
      else
        nuligg=getnul()   ! numero de la ligne cliquee
      endif
c      print*,'gst_occ retirer:nuligg=',nuligg
      ptoc=ptocc(ptf)
      i=1   ! pour la ligne separatrice 
      k=1
      boole=.false.
222   continue
      if(ptoc.gt.0)then
        if(ptobj(ptoc).gt.0.and.infile.eq.non)i=i+1
        if(i.eq.nuligg.and.infile.eq.non)then
          goto 22
        elseif(i.eq.nuligg.and.infile.eq.oui.and.typag.ne.topologie
     +  )then
          goto 22
        endif
        do nbso=1,3
          if(ptoc.gt.0)then
            if(ptsolu(nbso,ptoc).gt.0.and.infile.eq.non)i=i+1
            if(i.eq.nuligg.and.infile.eq.non)then
              goto 22
            elseif(i.eq.nuligg.and.infile.eq.oui)then
              boole=boole.or.retirer_obj(chaine1,ptf,ptoc,.false.)
            endif
          endif
        enddo
        i=i+1 ! pour la ligne separatrice 
        k=k+1
        ptoc=nxtocc(ptoc)
        goto 222
      endif
      if(.not.boole)then
c        print*,'nombre de ligne:',i
        buf1=chaine1
        call instxt(outfil,'ERREUR:DET_OCC:Mauvais nom: pas retrouve! "'#FR
c       call instxt(outfil,'ERREUR:DET_OCC:Wrong name can not find it!"'#GB
     +       //buf1(1:l1)//'"')
        call afftxt(outfil)
        call dring
        return            
      endif

22    continue
      if(n .eq.0 ) n=k  ! on renvoie le numero de l'objet
      if(.not.boole)then  ! pour avoir un message d'erreur
        boole=retirer_obj(chaine1,ptf,ptoc,.true.)
      endif
      if(ptoc.gt.0)then
        if(ptobj(ptoc).eq.0.)then
c         print*,'DET_OCC:  infile=',infile,' typag=',typag
c     +  ,'nuligg=',nuligg,' oui=',oui
          if(typag.eq.topologie .and.
     +      ( nuligg.le.1 .or. infile.eq.oui) )then
            call auto_fmark(0) ! parametres automatiques de visu pour fenetre marquee 
          else
            call auto_fmark(2) ! parametres restreints pour fenetre marquee 
          endif
        endif
      endif
      call savfen(0)   ! sauve la fenetre et initialise toute la pile 
      call xtriso      ! recalcul vmiso et vmaso
      end
