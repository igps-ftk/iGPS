clear
clc

PROG='sar_los_profile_fits';
ver='20240103';
% user=getenv('User');
[s,user]=unix('whoami');
[s,run_at]=system('hostname');
run_on=datestr(now);
disp(['[',PROG,'(',ver,')]INFO: run by ',user]);

%x data range used (km)
dmin=-200;  %200 km south/west of the fault
dmax=200;   %200 km north/east of the fault

%locking depth range (km)
ld_init=1;
ld_min=0;
ld_max=20;

% default fault trace shift range
fts_min=-15;    %15 km south/west of the fault
fts_max=15;     %15 km north/east of the fault

% middle part to exclude
d_exclude=[9999,9999]; %no exclusion
%d_exclude=[-6,9]; %exclude data between 6 km south/west of the fault and 9 km north/east of the fault

% addition comment added to the output path
cmt='';

% whether how figure plots
is_show_fig='off';
% is_show_fig='on';

% Which columns in profile files should be used?
%distance index
di=13; %for new format
%*   01site   02pLon  03pLat 04pDist   05VNor 06VeNor   07VPar 08VePar    09VUp  10VeUp    11lon   12lat  13distFa   14VLOS 15VeLOS     16VE     17VN   18VEe   19VNe   20CEN   21CEU  22CNU
%di=11;  %for old velocity format
%*            site     p_long    p_lati     p_dist    v_along  ve_along     v_tang   ve_tang       long      lati dist_to_fault       v_los     ve_los

%velocity index
% vi=5; % * 05VNor           : velocity along the profile (normal to the fault trace); positive-north (mm/yr)
vi=7;  % * 07VPar           : velocity tangent to the profile (parallel to the fault trace); positive-90deg-clockwise from v_along direction (mm/yr)
% vi=9; % * 09VUp            : vertical velocity; positive-up (mm/yr)
% vi=14;% * 14VLOS           : InSAR LOS velocity (mm/yr)
% vi=16;% * 16VE             : east velocity of location; positive-east (mm/yr)
% vi=17;% * 17VN             : north velocity of location; positive-north (mm/yr)

%method to estimate profile tilt
tilt_correction=1; %rotation of coordinate system
tilt_correction=2; %linear trend (Segall, 2010)

%MCMC constraints
nsimu=5000; %number of simulations
% npar=5 ;


% paths={'C:\tmp\gic3dv\kunlun\asc_des\sbas.4.0.0367.9999.20150808.20210520.147.1355.01.___\p.fa_kunlun_Fault_gic3dv_out_horizontal_twofaults'};
% ptn='016*'
% dmin=-400;
% dmax=200;
% ptn='103*'
% dmin=-600;
% dmax=-200;

% paths={'/g17b/gsar/D/gsar/interseismic/070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3/f123/sbas.4.0.0001.9999.20141022.20230225.056.0770.01.___/p.fa_Kunlun_Fault_dec3d_byN_all_2km'};
% paths={'D:\gsar\interseismic\070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3\f123\sbas.4.0.0001.9999.20141022.20230225.056.0770.01.___\p.fa_Kunlun_Fault_dec3d_byN_all_2km_toGYXSH'};
%
% ptn='031*'
% dmin=-300;
% dmax=200;
% dmax=150;
% cmt='farLock'
%
% paths={'D:\gsar\interseismic\070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3\f123\sbas.4.0.0001.9999.20141022.20230225.056.0770.01.___\p.fa_Kunlun_Fault_dec3d_byN_all_2km'};
% ptn='039*';
% dmin=-300;
% dmax=300;
% 
% paths={'D:\gsar\interseismic\077-d-m3-0468_0473_0478-eastkunlun6M3\f123\sbas.4.0.0367.9999.20141103.20210506.149.1127.01.___\p.fa_Kunlun_Fault'};
% 
% paths={'D:\gsar\interseismic\070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3\f123\asc_des\sbas.4.0.0367.9999.20150808.20210520.147.1355.01.___\p.fa_kunlun_Fault_gic3dv_out_horizontal'};
% % paths={'D:\gsar\interseismic\070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3\f123\asc_des\sbas.4.0.0367.9999.20150808.20210520.147.1355.01.___\p.fa_ganzi_yushu_xianshuihe_gic3dv_out_horizontal_a1'};
% % % paths={'D:\Papers\kunlun\figure\gps.profile\pg.klf.zhang.pz03'};
% % paths={'D:\gsar\interseismic\070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3\f123\sbas.4.0.0001.9999.20141022.20230225.056.0770.01.___\p.fa_ganzi_xianshuihe_dec3d_byN_all_2km'};
% paths={'D:\gsar\interseismic\070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3\f123\sbas.4.0.0001.9999.20141022.20230225.056.0770.01.___\p.fa_wudaoliang_changshagongma_dec3d_byN_all_1km'};
% ptn='029*';
% % di=11;
% % vi=12;
% % ptn='*';
% dmin=-90;
% dmax=90;
% tilt_correction=2;

% paths={'\\10.4.134.30\root\g6h\gsar\gic3dv\iys\asc_des\sbas.4.0.0001.9999.20150506.20231108.217.0639.01.___\p.fa_iys_insar3d'};
% paths={'D:\gsar\interseismic\121-d-m4-0486_0492_0497_0502-dingjie_gyaringco2\f123\sbas.4.0.0001.9999.20150506.20231108.217.0639.01.___\p.fa_iys'};
% ptn='167*';
% vi=14;
% % di=11;
% % vi=12;
% % ptn='*';
% dmin=-50;
% dmax=60;
% tilt_correction=2;
% 
% %menyuan
% paths={'D:\gsar\interseismic\033-d-m4-0458_0463_0468_0473-qinghai_lake_haiyuan\f123\sbas.4.0.0367.9999.20141031.20210421.147.1280.01.___\p.fa_haiyuan'};
% % paths={'D:\gsar\interseismic\128-a-m3-0115_0120_0125-haiyuan\f123\sbas.4.9.0367.9999.20141014.20201006.136.1451.01.___\p.fa_haiyuan'};
% paths={'/g17b/gsar/D/gsar/interseismic/033-d-m4-0458_0463_0468_0473-qinghai_lake_haiyuan/f123/sbas.4.0.0367.9999.20141031.20210421.147.1280.01.___/p.fa_haiyuan'; ...
%     '/g17b/gsar/D/gsar/interseismic/128-a-m3-0115_0120_0125-haiyuan/f123/sbas.4.9.0367.9999.20141014.20201006.136.1451.01.___/p.fa_haiyuan'; ...
%     '/g17b/gsar/D/gsar/interseismic/026-a-m4-0117_0122_0127_0132-qilian/f123/sbas.4.0.0367.9999.20141019.20210208.140.1329.01.___/p.fa_haiyuan'};
% paths={'C:\tmp\gic3dv\hyf\asc_des\p.fa_haiyuan_insar3d2'};
% paths={'D:\gsar\interseismic\062-d-m6-0447_0452_0457_0462_0467_0472-haiyuan4M3\f123\sbas.4.0.0001.9999.20150206.20210517.053.0561.01.___\p.fa_haiyuan_insar3d_1920'};
% % paths={'D:\gsar\interseismic\055-a-m3-0112_0117_0122-haiyuan1M3\f123\sbas.4.0.0367.9999.20141021.20210423.122.1215.01.___\p.fa_haiyuan'};
% % 
% paths={'Z:\g11j\D\gsar\gic3dv\hyf\asc_des\p.fa_haiyuan_insar3d2'};
% paths={'Z:\g11j\D\gsar\gic3dv\hyf\asc_des\p.fa_haiyuan_menyuan22_pre'};
% paths={'Z:\g8f\gsar\033-d-m2-0463_0468-menyuan\f123\sbas.4.0.0001.9999.20141031.20211229.173.1686.01.___\p.fa_haiyuan'};
% % paths={'Z:\g16d\gsar\135-d-m4-0461_0467_0472_0477-haiyuan_gulang\f123\sbas.4.0.0001.9999.20141026.20240729.177.0193.01.___\p.fa_haiyuan'};
% vi=7; %fault-parallel
% ptn='028'
% % ptn='061*';
% vi=14;
% % di=11;
% % vi=12;
% % ptn='*';
% dmin=-1000;
% dmax=80;
% nsimu=10000;
% % dmin=-100;
% % dmax=200;
% cmt='shallow'
% 
% d_exclude=[-120,20];
% tilt_correction=2;

%
% paths={'D:\gsar\interseismic\048-d-m5-0478_0483_0488_0493_0498-sewa3_wulan1_gyaringco3_ranwu2_iys\f123\sbas.4.0.0001.9999.20150113.20230131.065.0698.01.___\p.fa_bengco'};
% paths={'D:\gsar\interseismic\048-d-m5-0478_0483_0488_0493_0498-sewa3_wulan1_gyaringco3_ranwu2_iys\f123\sbas.4.0.0001.9999.20150113.20230131.065.0698.01.___\p.fa_gyaringco'};
% % paths={'D:\gsar\interseismic\121-d-m6-0462_0467_0472_0477_0482_0487-atf_kunlun\f123\sbas.4.0.0001.9999.20141026.20230325.048.0732.01.___\p.fa_gcf'};
% ptn='011*'
% dmin=-1200;
% dmax=80;

% % ptn='102*'
% dmin=-200;
% dmin=-30;
% dmax=200;
%
% ptn='029*'
% % ptn='102*'
% dmin=-300;
% % dmin=-30;
% dmax=300;

% d_exclude=[-1,400];

% 
% paths={'/g17c/gsar/gic3dv/tianshan/asc_des/figure/p.fa_maidan_shayilamu_3d'};
% ptn='018';
% dmin=-200;
% dmax=200;
% 
% paths={'D:\gsar\interseismic\026-a-m5-0112_0117_0122_0127_0132-qilian\f123\sbas.4.0.0001.9999.20141019.20231219.072.0605.01.___\p.fa_haiyuan'};
% ptn='014';
% dmin=-200;
% dmax=200;
% vi=14;
% 
% paths={'D:\gsar\interseismic\077-d-m7-0475_0480_0485_0490_0495_0500_0505-jiali\f123\asc_des\p.fa_jiali_i3d'};
% paths={'D:\gsar\interseismic\077-d-m7-0475_0480_0485_0490_0495_0500_0505-jiali\f123\asc_des\p.fa_bengco_jiali_ext2_i3d'};
% % paths={'D:\gsar\interseismic\077-d-m7-0475_0480_0485_0490_0495_0500_0505-jiali\f123\asc_des\p.fa_yadong_gulu_appro_i3d'};
% % paths={'D:\gsar\interseismic\077-d-m7-0475_0480_0485_0490_0495_0500_0505-jiali\f123\asc_des\p.fa_sangri_cuona_east_ext_i3d'};
% ptn='1*';
% dmin=-200;
% dmax=200;
% vi=7;

% paths={'D:\gsar\gic3dv\g219\asc_des\profiles\p.fa_gozhaco'};
% % paths={'D:\gsar\gic3dv\g219\asc_des\profiles\p.fa_tianshen_daban\'};
% % paths={'D:\gsar\gic3dv\g219\asc_des\profiles\p.fa_longmuco_dulishihu'};
% % paths={'D:\gsar\gic3dv\pishan\asc_des\profiles\p.fa_gozhaco'};
% paths={'/g17b/gsar/D/gsar/gic3dv/g219/asc_des/profiles/p.fa_xiaoerkule1'};
% paths={'/g17b/gsar/D/gsar/gic3dv/g219/asc_des/profiles/p.fa_jieze_caka'};
% paths={'/g17b/gsar/D/gsar/gic3dv/g219/asc_des/profiles/p.fa_longmuco_to_atf'};
% paths={'/g17b/gsar/D/gsar/gic3dv/g219/asc_des/profiles/p.fa_karakax_new2'};
% % paths={'/g17b/gsar/D/gsar/gic3dv/g219/asc_des/profiles/p.fa_test'};
% %paths={'D:\gsar\gic3dv\mht\asc_des\profiles\p.fa_mbt'};
% %paths={'D:\gsar\interseismic\041-a-m4-0109_0114_0119_0124-altyntagh_M3\f123\sbas.4.0.0367.9999.20141020.20210901.166.1299.01.___\p.fa_atf'};
% % paths={'Z:\g11j\D\gsar\gic3dv\g219\asc_des\profiles\p.fa_F12'};
% % paths={'Z:\g11j\D\gsar\gic3dv\g219\asc_des\profiles\p.fa_F5_animaqin'};
% paths={'Z:\g11j\D\gsar\gic3dv\yzs\asc_des\profiles_y15-19\p.fa_yzs'};
% paths={'Z:\g11j\D\gsar\gic3dv\yzs\asc_des\profiles_y15-19.gacos\p.fa_yzs'};
% %paths={'/g17b/gsar/D/gsar/interseismic/070-a-m6-0100_0105_0110_0115_0120_0125-eastkunlun5M3/f123/sbas.4.0.0001.9999.20141022.20230225.056.0770.01.___/p.fa_tazang1_ext_dec3d_byN_all_2km'};
paths={'D:\gsar\gic3dv\xsh\profiles\p.fa_xsh_b_chuandian'};
paths={'Z:\g11j\D\gsar\gic3dv\xsh\profiles\p.fa_xsh_b_aba'};
paths={'Z:\g11j\D\gsar\gic3dv\xsh\profiles\p.fa_xsh_b'};
paths={'Z:\g11j\D\gsar\gic3dv\xsh\profiles\p.fa_xsh_b_20251128_crp_aba'};
paths={'D:\gsar\gic3dv\xsh\asc_des.diao_wang_crp\gic3dv.sichuan.test\out.01\p.fa_xsh_b_perp_toLitang'};
ptn='007';
% dmin=-200;
% dmax=200;
dmin=-300;
dmax=-20;
vi=7;
%vi=14;
nsimu=50000;
ld_init=10;
ld_max=60;
% cmt='parallel_farLock';
cmt='parallel_farLock_ld50_xr50';
% 
% paths={'Z:\g11j\D\gsar\gic3dv\atf.d019\asc_des\profiles\p.fa_kunlun_jss_revised2'};
% ptn='001';
% dmin=-500;
% dmax=100;
% d_exclude=[-90,-10];
% vi=7;
% %vi=14;
% nsimu=30000;
% cmt='atf_shifted';
% 
% fts_min=-150;
% fts_max=-80;

% % paths={'Z:\g11j\D\gsar\gic3dv\atf.d019\asc_des\profiles\p.fa_atf_ext'};
% paths={'D:\gsar\gic3dv\hami\asc_des\profiles\p.fa_atf_ext_20241005'};
% paths={'D:\gsar\gic3dv\hami\asc_des\profiles\p.fa_atf_hyf_20241006_qaidam'};
% ptn='155';
% dmin=-350;
% dmax=350;
% nsimu=30000;
% cmt='parallel_farLock';
% % % d_exclude=[-90,-10];
% vi=7;
% % %vi=14;
% nsimu=30000;
% cmt='far_noRot_oneFault_100km';
% 
% % paths={'Z:\g11j\D\Papers\jiali\figure\profiles.gps.comb_ref_kunlun\pg.fa_jiali'};
% % paths={'D:\Papers\jiali\figure\profiles.gps.comb_ref_kunlun\pg.fa_jiali_200km'};
% % paths={'D:\Papers\jiali\figure\profiles.gps.comb20240906\pg.fa_jiali_200km'};
% % paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_jiali_20240919_no_U_linzhi'};
% % % paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_jiali_20240912b_linzhi'};
% paths={'D:\Papers\jiali\figure\profiles.gps.comb20241005\pg.fa_jiali_250km'};
% paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_bengco_jiali_ext2_20241105_no_U_m5'};
% % paths={'Z:\g11j\D\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_bengco_jiali_ext2_20240919_no_U_linzhi'};
% paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_bengco_jiali_ext2_20241105_no_U_d150_a041_a077_a143_a070'};
% % paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_bengco_jiali_ext2_20241105_no_U_d077\d048_a114'};
% paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_d150_d077_overlap_east_edge_20241105_gulu_no_U'};
% paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_jiali_cses_beng_co_ext_north'};
% % paths={'D:\gsar\gic3dv\jiali\asc_des.linzhi_voronoi\profiles\p.fa_beng_co_ext_north'};
% ptn='085';
% % % paths={'D:\Papers\jiali\figure\profiles.gps.comb_ref_kunlun\pg.fa_bengco'};
% % % paths={'D:\gsar\gic3dv\hyf\asc_des\p.fa_haiyuan_lajishan_t33F1'};
% % % ptn='040';
% % % d_exclude=[-90,-10];
% 
% paths={'D:\gsar\gic3dv\atf.d019\asc_des\profiles\p.fa_kunlun_jss_revised3\not.used'};
% ptn='001'
% d_exclude=[-90,-10];
% ld_max=60;
% 
% vi=7;
% nsimu=50000;
% % dmin=-250;
% dmax=2000;
% dmin=-1500;
% % dmax=100;
% % fts_min=-25;
% % % % % % fts_max=-5;
% cmt='parallel_farLock';

% dmin=-200;
% dmax=200;
% % % d_exclude=[-190,10];
% % % d_exclude=[-150,100]; %p053
% d_exclude=[-100,100]; %p040
% cmt='parallel_farCreep';

% dmin=-100;
% dmax=100;
% % % d_exclude=[-190,10];
% % % d_exclude=[-150,100]; %p053
% % d_exclude=[-100,100]; %p040
% cmt='parallel_nearCreep';

% % dmin=-50;
% % dmax=50;
% dmin=-100; %p040
% dmax=100;
% cmt='parallel_nearCreep';

% d_exclude=[-90,40];
% cmt='parallel_twoEndCreep';

% dmin=-50;
% dmax=100;
% dmax=50; %p053
% cmt='parallel_nearCreep';

% fts_min=-29.2;
% fts_max=-29.0;
% cmt='parallel_farCreep';
% cmt='parallel_farLock_shift';
% vi=5;
% dmin=-350;
% dmax=10;
% % d_exclude=[-300,-10]; %p066
% % % % % d_exclude=[-150,100]; %p053
% % % d_exclude=[-100,100]; %p040
% cmt='normal_far';
% % % 
% dmin=-100;
% dmax=150;
% dmin=-50; %
% dmax=50;
% cmt='normal_near';


% cmt='parallel_farLock';
% cmt='parallel_nearLock';
% cmt='up';
% cmt='normal';


% cmt='farCreep'
% cmt='klfCreep'
% cmt='farLock'

npath=size(paths,1);

% dmin=-120;
% dmax=160;
%
% fts_min=10;
% fts_max=100;
% fts_max=150;

% fts_min=-200;
% fts_max=300;
% fts_min=180;
% fts_max=220;
fts_min=-180;
% fts_min=-100;
% fts_max=100;
fts_max=-100;
% fts_max=-10;
% fts_min=-55;
% fts_max=55;
% fts_min=-35;
% fts_max=35;
% fts_min=-15;
% fts_max=15;
% fts_min=-10;
% % fts_max=10;
% fts_min=-3;
% fts_max=3;
is_show_fig='on';
%is_show_fig='off';


dmin_fts=dmin;  %+fts_min;
dmax_fts=dmax;  %+fts_max;

switch tilt_correction
    case 1
        func_name='fun_2d_screw_dislocation';
    case 2
        func_name='fun_2d_screw_dislocation_trend';
    otherwise
        disp('[]ERROR: invalid option',tile_correction,'!');
end

for ii=1:npath
    path=paths{ii};
    if isempty(path)
        continue
    end
    disp(path);
%     continue
    
    files=dir([path,filesep,'profile_',ptn,'*_vel.psxy']);
    
    if ( strcmp(cmt , '') == 1 )
        opath=path;
    else
        opath=[path,filesep,cmt]
        if (isdir(opath) == 0)
            mkdir (opath);
        end
    end    
    
    nf=size(files,1);
    
    for fi=1:nf        
        
        file=[path,filesep,files(fi).name];
        [pathstr, name, ext] = fileparts(file);
        
        str=sprintf('[%s]INFO: %d/%d processing %s ...',PROG,fi,nf,name);
        disp(str);
        
        ofile=[opath,filesep,name,'_mdl.txt'];
        ofile_rot=[opath,filesep,name,'_rot.txt'] ;
        ofile_chain=[opath,filesep,name,'_chain.txt'] ;
        jfile=[opath,filesep,name,'_mdl.jpg'];
        jfile_sampling=[opath,filesep,name,'_mdl_sampling.jpg'];
        jfile_denspanel=[opath,filesep,name,'_mdl_denspanel.jpg'];
        disp(['output to:',ofile]);
        % return
        
        fid = fopen(file);
        tline = fgetl(fid);
        nl=0;
        while ischar(tline)
            if strcmp(tline(1),' ') ~= 0
                %disp(tline);
                nl=nl+1;
                dlines(:,nl)=sscanf(tline,'%*s %f %f %f %f %f       %f %f %f %f %f       %f %f %f %f %f       %f %f %f %f %f       %f %f %f %f %f ');
                %break
            end
            tline = fgetl(fid);
            %pause
        end
        fclose(fid);
        
        x1=dlines(di-1,1:nl);  %di 13-distance to fault column
        y1=dlines(vi-1,1:nl);  %vi 7-fault-parallel (default)
        %     y1=dlines(14-1,1:nl);
        
        min(y1);
        max(y1);
        
        if d_exclude(1) ~= 9999
            ind3=find(x1<d_exclude(1) | x1>d_exclude(2));
            if isempty(ind3)
                disp('[]WARNING: no data nearby fault.');
                continue
            end
            
            x3=x1(ind3);
            y3=y1(ind3);
        else
            x3=x1;
            y3=y1;
        end
        
        ind1=find(x3>=dmin_fts & x3<=dmax_fts);
        if isempty(ind1)
            disp('[]WARNING: no data nearby fault.');
            continue
        end
        x2=x3(ind1);
        y2=y3(ind1);
        
        ind2=find(x2<fts_min);
        if isempty(ind2)
            disp('[]WARNING: no data in the left side of fault.');
            continue
        end
        ind4=find(x2>fts_max);
        if isempty(ind4)
            disp('[]WARNING: no data in the right side of fault.');
            continue
        end
        
        v_diff=mean(y2(ind4))-mean(y2(ind2))
        
        
        
        % ir=random('Normal',0,1,1,390);
        % ind2=fix((ir/max(abs(ir))+1)*(size(x2,2)-2)/2)+1;
        % x=x2(ind2);
        % y=y2(ind2);
        x=x2;
        y=y2;
        % x=x+10;
        %y=y+2.6;
        %plot(x,y,'s');
        ymin=min(y);
        ymax=max(y);
        
        
        params = {

            {'\itS', -10, -20, 20}
                  {'\itD', ld_init, ld_min, ld_max}
%             {'\itD', 5, .1, 10}
            %       {'\itD', 10, .1, 25}
%                   {'\itD', 1, 0, 120}
%                   {'\itld', 1, 0, 90}
%                   {'\itD', 1, 0, 60}
%                   {'\itD', 1, 0, 50}
%                   {'\itD', 1, 0, 30}
%                   {'\itD', 1, 0, 20}
%                   {'\itD', 10, .1, 15}
%                   {'\itD', 10, .1, 10}
%                   {'\itD', .1, .01, .2}
            %       {'\itD', 9, 8.9, 9.1}
            %     {'\it\gamma', 0, -30, 30}
            %           {'\it\gamma', 0, -1, 1}
            {'\it\gamma', (fts_min+fts_max)/2, fts_min, fts_max}
            {'\it\mu', (ymin+ymax)/2, ymin,ymax}
            
            {'rot', 0.001, -pi/3, pi/3}
%                   {'rot', 0.000011, 0.000010, 0.000012}
            };
        npar=size(params,1);
        
        clear data model options
        data.xdata=x;
        data.ydata=y;
        h1=figure(1);
        set(h1,'Visible',is_show_fig);
        clf
        set(gcf, 'Position', [100 100 1200 800]);
        subplot(2,1,1);
        plot(x1,y1,'r.');
        hold on;
        plot(data.xdata,data.ydata,'.');
        xlim([-600 600]);ylim([-20 20]);  xlabel('x [km]'); ylabel('y [mm/yr]');
        
        switch tilt_correction
            case 1
                ssfun    = @(param,data) sum((data.ydata-fun_2d_screw_dislocation(data.xdata,param)).^2);
            case 2
                ssfun    = @(param,data) sum((data.ydata-fun_2d_screw_dislocation_trend(data.xdata,param)).^2);
        end
        
        [tmin,ssmin]=fminsearch(ssfun,[-9;10;0;(ymin+ymax)/2;.001],[],data);
        n = length(data.xdata);
        p =  size(params,1);
        mse = ssmin/(n-p); % estimate for the error variance         
        model.ssfun  = ssfun;
        model.sigma2 = mse; % (initial) error variance from residuals of the lsq fit        
        model.N = length(data.ydata);  % total number of observations
        model.S20 = model.sigma2;      % prior mean for sigma2
        model.N0  = 4;                 % prior a        
        options.nsimu = nsimu;
        options.updatesigma = 1;
        options.method  = 'dram';
% options.nsimu   = 10000;
options.qcov    = eye(npar)*1.5; % [initial] proposal covariaance

%         options.qcov     = eye(npar)/npar*2.4^2.;
% options.qcov     = eye(npar)*.001;
%         options.qcov     = eye(npar)/npar*2.4^2.;

        options.adaptint = 200;
        options.burnin_scale = 30;
        
        options.verbosity = 1;
        options.waitbar = 1;
        %   options.MaxFunEvals = 10000;
        options.nsimu   = options.burnin_scale*.01*nsimu;
%         options.nsimu   = nsimu;
        [res,chain,s2chain] = mcmcrun(model,data,params,options);
        options.nsimu   = nsimu;
        [res,chain,s2chain] = mcmcrun(model,data,params,options, res);
        
        h2=figure(2); clf
        mcmcplot(chain,[],res,'chainpanel');
        
        h3=figure(3); clf
        mcmcplot(chain,[],res,'pairs');
        
        h4=figure(4); clf
        mcmcplot(sqrt(s2chain),[],[],'hist')
        title('Error std posterior')        
        % add prior distribution to the plot, if it was informative
        if res.N0>0
            xl = xlim; xx = linspace(xl(1),xl(2));
            hold on
            plot(xx,invchi1pf(xx,res.N0,sqrt(res.S20)));
            hold off;
            legend('posterior','prior');
        end
        %
            chain_old=chain;
    burnIn = res.nsimu*options.burnin_scale*1d-2; % Remove the first 30% samples
    chain = chain(burnIn+1:end, :);
    
    
    out_params=mean(chain);
    
    %-% Estimate uncertainty (1). standard deviation
    out_stat=chainstats(chain,res)
    %Function chainstats calculates mean ans std from the chain and estimates
    % the Monte Carlo error of the estimates. Number tau is the integrated
    % autocorrelation time and geweke is a simple test for a null hypothesis
    % that the chain has converged.
    out_stds=out_stat(:,2);
    
     
    %-% Estimate uncertainty (3). Quantile Method (Recommended; does not require a normal distribution)
    % This is the most robust method because it does not assume that your parameter distribution is symmetrical.
    % The 1-sigma error corresponds to the central 68.3% area, which represents the range from
    % the 15.85th to the 84.15th percentiles.
    %   Calculate Median and 1-sigma Quantiles (15.85% and 84.15%)
    % '1' specifies we want to calculate down the columns
    medians = median(chain, 1);
    bounds = quantile(chain, [0.1585, 0.8415], 1); %1-sigma
    %     bounds = quantile(chain, [0.0228, 0.9772], 1);        %2-sigma
    %  Display Results in a Table
    paramNames = {'Param 1', 'Param 2', 'Param 3', 'Param 4'};
    fprintf('\n--- MCMC 1-Sigma Parameter Estimates ---\n');
    for i = 1:4
      lower_err = medians(i) - bounds(1,i);
      upper_err = bounds(2,i) - medians(i);
      fprintf('%s: %.4f (+%.4f / -%.4f)\n', ...
        paramNames{i}, medians(i), upper_err, lower_err);
    end
    %
    % Or,
    % For 1-sigma (68.3% confidence)
    alpha_1sig = 0.3173;
    lower_bounds = quantile(chain, alpha_1sig/2);     % 0.15865
    upper_bounds = quantile(chain, 1 - alpha_1sig/2); % 0.84135
    % For 2-sigma (95% confidence)
    alpha_95 = 0.05;
    lower_95 = quantile(chain, alpha_95/2);           % 0.025
    upper_95 = quantile(chain, 1 - alpha_95/2);       % 0.975
    %
    out_sigs = (upper_bounds - lower_bounds) / 2; % assume the error is symmetric.
    %   note: in MCMC, the upper error is often different from the lower error.
    %
    neg_err = out_params - lower_bounds;
    pos_err = upper_bounds - out_params;
    
    
    
        
          xo = linspace(-300,300)';
%         xo=x1';
        switch tilt_correction
            case 1
                yo=fun_2d_screw_dislocation(xo,mean(chain));
                out = mcmcpred(res,chain,[],xo,'fun_2d_screw_dislocation');
                
                np = size(out.predlims{1}{1},1);
                nn = (np+1)/2; % median
                np = nn-1;
                nbatch = length(out.predlims);
                plimi = out.predlims{1};
%                 yo_lowers=plimi{1}(1,:)';
%                 yo_uppers=plimi{1}(2*nn-1,:)';
                yo_lowers=plimi{1}(2,:)';
                yo_uppers=plimi{1}(2*nn-2,:)';
                yo_means=plimi{1}(nn,:)';                
                
                %rotate -theta (theta clockwisely)
                xor=xo*cos(-1*out_params(5))-yo*sin(-1*out_params(5));
                yor=xo*sin(-1*out_params(5))+yo*cos(-1*out_params(5));
                x1r=x1*cos(-1*out_params(5))-y1*sin(-1*out_params(5));
                y1r=x1*sin(-1*out_params(5))+y1*cos(-1*out_params(5));
                yor_lowers=xo*sin(-1*out_params(5))+yo_lowers*cos(-1*out_params(5));
                yor_uppers=xo*sin(-1*out_params(5))+yo_uppers*cos(-1*out_params(5));
                yor_means=xo*sin(-1*out_params(5))+yo_means*cos(-1*out_params(5));
                
                title_str=sprintf('%5s %20s %20s %20s %20s %20s\n','fault', 'slip rate(mm/yr)','locking depth(km)','trace shift(km)','velocity shift','rotation angle(deg)');
                result_str=sprintf('%5d          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f\n',1, out_params(1), out_sigs(1), out_params(2), out_sigs(2), out_params(3), out_sigs(3), out_params(4), out_sigs(4), rad2deg(out_params(5)), rad2deg(out_sigs(5)));
                
                out_tilt_str=sprintf('* angle of axis rotation (deg): %f +/- %f', rad2deg(out_params(5)), rad2deg(out_sigs(5)) );
            case 2
                yo=fun_2d_screw_dislocation_trend(xo,mean(chain));
                out = mcmcpred(res,chain,[],xo,'fun_2d_screw_dislocation_trend');
                
                np = size(out.predlims{1}{1},1);
                nn = (np+1)/2; % median
                np = nn-1;
                nbatch = length(out.predlims);
                plimi = out.predlims{1};
%                 yo_lowers=plimi{1}(1,:)';
%                 yo_uppers=plimi{1}(2*nn-1,:)';
                yo_lowers=plimi{1}(2,:)';
                yo_uppers=plimi{1}(2*nn-2,:)';
                yo_means=plimi{1}(nn,:)';
                
                %remove linear trend (B*x)
                xor=xo;
                y_tilt=out_params(5)*(xo-out_params(3));
                yor=yo-y_tilt;
                x1r=x1;
                y1r=y1-out_params(5)*(x1-out_params(3));
                yor_lowers=yo_lowers-y_tilt;
                yor_uppers=yo_uppers-y_tilt;
                yor_means=yo_uppers-y_tilt;
                
                title_str=sprintf('%5s %20s %20s %20s %20s %20s\n','fault', 'slip rate(mm/yr)','locking depth(km)','trace shift(km)','velocity shift','linear trend(deg)');
                result_str=sprintf('%5d          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f\n',1, out_params(1), out_sigs(1), out_params(2), out_sigs(2), out_params(3), out_sigs(3), out_params(4), out_sigs(4),  rad2deg(atan(out_params(5))), rad2deg(atan(out_sigs(5))));
                    
                out_tilt_str=sprintf('* angle of profile trend (deg): %f +/- %f', rad2deg(atan(out_params(5))), rad2deg(atan(out_sigs(5))) );
            
        end
        %figure(1)
        set(0,'CurrentFigure',h1);
        subplot(2,1,1);
        hold on        
        plot(xo,yo,'-k')
        disp(['model result: ',num2str(mean(chain))]);
        hold off
        legend({'raw','used','model'},'Location','southeast');
        
        h5=figure(5);
        set(h5,'Visible',is_show_fig);
        clf
        %   out = mcmcpred(res,chain,s2chain,xo,'fun_2d_screw_dislocation');
        mcmcpredplot(out);
        hold on
        plot(data.xdata,data.ydata,'.'); % add data points to the plot
        xlabel('x [km]'); ylabel('y [mm/yr]');
        hold off
        title('Predictive envelopes of the model')        

        %
        h6=figure(6);
        set(h6,'Visible',is_show_fig);
        clf
        dimc = [0.8,0.8,0.8];
        fillyy(xo,yo_lowers,yo_uppers,dimc);
        hold on;
        plot(xo,yo_lowers,'r');
        plot(xo,yo_uppers,'r');
        plot(xo,plimi{1}(nn,:),'-k');
        hold off;
        
        h7=figure(7);
        set(h7,'Visible',is_show_fig);
        clf
        dimc = [0.8,0.8,0.8];
        fillyy(xor,yor_lowers,yor_uppers,dimc);
        hold on;
        plot(xor,yor_lowers,'r');
        plot(xor,yor_uppers,'r');
        plot(xor,yor_means,'-k');
        hold off;        
        
        %figure(1);
        set(0,'CurrentFigure',h1);
        subplot(2,1,2);
        plot(x1r,y1r,'.');
        hold on;
        plot(xor,yor,'-k');
        legend({'data','model'},'Location','southeast')
        xlim([-600 600]); ylim([-20 20]); xlabel('x [km]'); ylabel('y [mm/yr]');   
        fillyy(xor,yor_lowers,yor_uppers,dimc);
        plot(xor,yor_lowers,'r');
        plot(xor,yor_uppers,'r');
        plot([out_params(3),out_params(3)],[-100,100],'--');
        plot([-100,100],[out_params(4),out_params(4)],'--');
        hold off;       
        %2nd subplot
        subplot(2,1,1);
        hold on;
%         title_str=sprintf('%5s %20s %20s %20s %20s %20s\n','fault', 'slip rate(mm/yr)','locking depth(km)','trace shift(km)','velocity shift','rotation angle(rad)');
        text(-580,17,title_str);
%         result_str=sprintf('%5d          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f          %5.1f\\pm%-5.1f\n',1, out_params(1), out_sigs(1), out_params(2), out_sigs(2), out_params(3), out_sigs(3), out_params(4), out_sigs(4), rad2deg(out_params(5)), rad2deg(out_sigs(5)));
        text(-580,14,result_str);
        plot([out_params(3),out_params(3)],[-100,100],'--');
        plot([-100,100],[out_params(4),out_params(4)],'--');
        
        %write output file (modeled)
        fido=fopen(ofile,'w');
        fprintf(fido,'* SRC: %s\n', file);
        fprintf(fido,'*PROG: %s\n', PROG);
        fprintf(fido,'* ver: %s\n', ver);
        fprintf(fido,'*user: %s', user);
        fprintf(fido,'*run@: %s', run_at);
        fprintf(fido,'*  on: %s\n', run_on);
        fprintf(fido,'*model paramters:\n');
        fprintf(fido,'* far-field strike-slip rates: %f +/- %f\n', out_params(1), out_sigs(1));
        fprintf(fido,'* locking depth: %f +/- %f\n', out_params(2), out_sigs(2));
        fprintf(fido,'* fault trace shift (km): %f +/- %f\n', out_params(3), out_sigs(3));
        fprintf(fido,'* velocity offset: %f +/- %f\n', out_params(4), out_sigs(4));
%         fprintf(fido,'* angle of axis rotation (rad): %f +/- %f\n', out_params(5), out_sigs(5));
        fprintf(fido,'%s', out_tilt_str);
        fprintf(fido,'*\n');
        fprintf(fido,'* velocity difference: %f \n', v_diff);
        fprintf(fido,'*%15s %15s %15s %15s %15s %15s %15s\n',  'dist_to_fault',      'prediction',      'horiz_pred','pred_lower','pred_upper','residual','raw');
        for i=1:size(xo,1)
%             fprintf(fido,' %15.6f %15.6f %15.6f %15.6f %15.6f %15.6f %15.6f\n',xo(i),yo(i),0,yo_lowers(i),yo_uppers(i),yo(i)-y1(i),y1(i));
            fprintf(fido,' %15.6f %15.6f %15.6f %15.6f %15.6f \n',xo(i),yo(i),0,yo_lowers(i),yo_uppers(i));
        end
        fclose(fido);
        
        
        %write output file (modeled: tilt-corrected)
        fido=fopen(ofile_rot,'w');
        fprintf(fido,'* SRC: %s\n', file);
        fprintf(fido,'*PROG: %s\n', PROG);
        fprintf(fido,'* ver: %s\n', ver);
        fprintf(fido,'*user: %s\n', user);
        fprintf(fido,'*run@: %s\n', run_at);
        fprintf(fido,'*  on: %s\n', run_on);
        fprintf(fido,'*model paramters:\n');
        fprintf(fido,'* far-field strike-slip rates: %f +/- %f\n', out_params(1), out_sigs(1));
        fprintf(fido,'* locking depth: %f +/- %f\n', out_params(2), out_sigs(2));
        fprintf(fido,'* fault trace shift (km): %f +/- %f\n', out_params(3), out_sigs(3));
        fprintf(fido,'* velocity offset: %f +/- %f\n', out_params(4), out_sigs(4));
%         fprintf(fido,'* angle of axis rotation (rad): %f +/- %f\n', out_params(5), out_sigs(5));
        fprintf(fido,'%s', out_tilt_str);
        fprintf(fido,'*\n');
        fprintf(fido,'* velocity difference: %f \n', v_diff);
        fprintf(fido,'*%15s %15s %15s %15s %15s\n',  'dist_to_fault',      'vLos_rotated',      'vLos_modeled','pred_lower','pred_upper');
%         for i=1:size(xor,1)
%             fprintf(fido,' %15.6f %15.6f %15.6f %15.6f %15.6f\n',xor(i),y1r(i),yor(i),yor_lowers(i),yor_uppers(i));
%         end
        fclose(fido);
        
        
        %figure(1);
        %   set(0,'CurrentFigure',h1);
        %   frame=getframe(gcf);
        %   im=frame2im(frame);
        %   imwrite(im,jfile,'jpg');
        saveas(h1,jfile);
        saveas(h3,jfile_sampling);
        saveas(h7,jfile_denspanel);
        
        % return
        
    end
end

disp(['[',PROG,']INFO: Normal end.']);