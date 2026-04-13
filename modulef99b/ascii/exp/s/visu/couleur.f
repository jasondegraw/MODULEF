      subroutine couleur(rrr,vvv,bbb,outfilt,namfn)  
      integer outfilt  
      real rrr,vvv,bbb
      character*(*) namfn
c     dialogue pour choisir couleur par son rvb
c   en in:
c      outfilt = pointeur sur pad en outxt ou 0
c     namfn  = nom de la fenetre dans laquelle on affichera le menu
c   en out:
c      rrr,vvv,bbb = r,v,b de la couleur choisi
c ======================================================================
      external rxvoid,prpmn
      integer rxvoid,prpmn
      external ptccod,longg
      integer  ptccod,longg
      include 'td2d.ins'
      include 'couleur.ftn_ins'
c ======================================================================
      integer i,ptold,ptnew,pts,pth,ptl,ptr,ptv,ptb
      real xycold(4),xycnew(4)
      integer token,ptbut
      integer nfic,mode
      integer typbt,icod,lcod,litm,rflex
      character*132 cod,itm
      logical onof,desbt,afic
      real valgr
      real redd,greenn,bluee,hh,ss,ll
      real rr(4096),vv(4096),bb(4096)
      integer nbcol,modif,iold,inew
      character*256 buf
      character*256 namefil

      i=prpmn('couleur',namfn)
      if(i.eq.1)then ! on n'a pas trouve le menu
        namefil=prefix(1:lprefix)//'couleur'
        mode=0
        call getunf(nfic,namefil,' ')
        close(nfic,status='delete')
        call lirmn(nfic,prefix(1:lprefix)//'couleur')
        i=prpmn('couleur',namfn)
      elseif(i.eq.2)then ! on n'a pas trouve la fenetre namfn
        write(buf,'(a,a,a)')
     +        'COULEUR:la fenetre "',namfn,'" n''existe pas ???'        #FR
c    +        'COULEUR:the window "',namfn,'" does not existe ???'      #GB
        call instxt(outfilt,buf)
        call afftxt(outfilt)
       return
      endif
      call pushmn('couleur')
                                    
      ptold=ptccod('old_couleur')
      ptnew=ptccod('new_couleur')
      ptr=ptccod('rouge')
      ptv=ptccod('vert')
      ptb=ptccod('bleu')
      pts=ptccod('saturation')
      pth=ptccod('teinte')
      ptl=ptccod('intensite')
      call inqxbt(ptold,xycold)    ! old ecran de control en cm. 
      call inqxbt(ptnew,xycnew)    ! new ecran de control en cm. 

      call inbcol(nbcol) ! nombre de couleurs du device 
      call inqtbc(rr(1),vv(1),bb(1),nbcol-1,nbcol-1) ! on sauve 2 couleurs )
      call inqtbc(rr(2),vv(2),bb(2),nbcol-2,nbcol-2) 
      call settbc(rr(1),vv(1),bb(1),nbcol-1,nbcol-1,modif) ! teste si table modifiable
c     mise a jour de l'ecran de control old
      if(nbcol.gt.8)then
        if(modif.eq.0)then
          call settbc(rrr,vvv,bbb,nbcol-2,nbcol-2,modif)
          iold=nbcol-2
        else
          call setcol(rrr,vvv,bbb)
          call inqnco(iold)
        endif
      else
        iold=1
      endif
      call ligh3(-1,-1,iold)
      call debfac(0)
        call rect(xycold(1),xycold(3),xycold(2),xycold(4))
      call finfac

c     mise a jour de l'ecran de control new
      redd=rrr
      greenn=vvv
      bluee=bbb
2     continue     ! affiche ecran control new 
      if(nbcol.gt.8)then
        if(modif.eq.0)then
          call settbc(redd,greenn,bluee,nbcol-1,nbcol-1,modif)
          inew=nbcol-1
        else
          call setcol(redd,greenn,bluee)
          call inqnco(inew)
        endif
      else
        inew=1
      endif
      call ligh3(-1,-1,inew)
      call debfac(0)
       call rect(xycnew(1),xycnew(3),xycnew(2),xycnew(4))
      call finfac

c     mise a jour des curseurs
      call rgbhsv(redd,greenn,bluee,hh,ss,ll)
      call setcol(1.,0.,0.)
      call valcur(ptr,redd)
      call setcol(0.,1.,0.)
      call valcur(ptv,greenn)
      call setcol(0.,0.,1.)
      call valcur(ptb,bluee)
      call setcol(0.5,0.5,0.5)
      call valcur(pts,ss)
      call valcur(pth,hh)
      call valcur(ptl,ll)
      
1     continue
      call scnbut(token,ptbut,rxvoid,outfilt)
      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflex)
      call bonoff(ptbut,.not.onof)
      call bonoff(ptbut,onof)
      if(token.eq.rouge)then   ! clique sur case ROUGE 
        redd=valgr
        goto 2
      elseif(token.eq.vert)then   ! clique sur case VERT
        greenn=valgr
        goto 2
      elseif(token.eq.bleu)then   ! clique sur case BLEU 
        bluee=valgr
        goto 2
      elseif(token.eq.intensite)then   ! clique sur case INTENSITE 
        call rgbhsv(redd,greenn,bluee,hh,ss,ll)
        ll=valgr
        call hsvrgb(hh,ss,ll,redd,greenn,bluee)
        goto 2
      elseif(token.eq.teinte)then   ! clique sur case TEINTE 
        call rgbhsv(redd,greenn,bluee,hh,ss,ll)
        hh=valgr
        call hsvrgb(hh,ss,ll,redd,greenn,bluee)
        goto 2
      elseif(token.eq.saturation)then   ! clique sur case SATURATION
        call rgbhsv(redd,greenn,bluee,hh,ss,ll)
        ss=valgr
        call hsvrgb(hh,ss,ll,redd,greenn,bluee)
        goto 2
      elseif(token.eq.ok_choix_couleur
     +   .or.token.eq.no_choix_couleur)then   ! clique sur case OK ou NO 
        if(token.eq.ok_choix_couleur)then !OK 
          rrr=redd
          vvv=greenn
          bbb=bluee
        endif
        call popfn(namfn,1)
        if(nbcol.gt.8)then
          if(modif.eq.0)then
            call settbc(rr(1),vv(1),bb(1),nbcol-1,nbcol-1,modif) ! on restaure 2 couleurs )
            call settbc(rr(2),vv(2),bb(2),nbcol-2,nbcol-2,modif)
          endif
        endif
      else
        goto 1
      endif
      end

