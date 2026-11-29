import {readFixtureCatalog} from '../acpi-fixture-catalog.mjs';
import fs from 'node:fs';import path from 'node:path';import crypto from 'node:crypto';import{spawnSync}from'node:child_process';
const suite=import.meta.dirname,root=path.resolve(suite,'../..'),sha=p=>crypto.createHash('sha256').update(fs.readFileSync(p)).digest('hex');
const args=process.argv.slice(2),validate=args.length===1&&args[0]==='--validate-only';let profile='release',selectionName=null;
if(!validate&&args.length){
 if(![2,4].includes(args.length)||args[0]!=='--mode'||!['checked','release','native-object'].includes(args[1]))throw Error('Usage: run.sh [--validate-only | --mode checked|release|native-object [--selection NAME]]');
 profile=args[1];
 if(args.length===4){if(args[2]!=='--selection'||profile==='native-object')throw Error('Named selections are semantic-only');selectionName=args[3];}
}
const catalog=readFixtureCatalog(suite+'/sources.json'),pins={[suite+'/sources.json']:sha(suite+'/sources.json')};if(catalog.version!==1)throw Error('catalog');
function input(rel){if(path.isAbsolute(rel)||rel.split('/').includes('..'))throw Error('relative input');const p=root+'/'+rel;for(let q=p;q!==root;q=path.dirname(q))if(fs.lstatSync(q).isSymbolicLink())throw Error('linked source');if(!fs.statSync(p).isFile())throw Error('regular source required');return p;}
for(const row of catalog.inputs){const p=input(row.path);if(sha(p)!==row.sha256)throw Error('source mismatch '+row.path);pins[p]=row.sha256;}
const inventory=new Set(catalog.inputs.map(r=>r.path));for(const dir of catalog.ada_directories)for(const n of fs.readdirSync(root+'/'+dir).filter(n=>/\.ad[bs]$/.test(n)))if(!inventory.has(dir+'/'+n))throw Error('unlisted Ada source '+dir+'/'+n);
const component=fs.readFileSync(root+'/'+catalog.component,'utf8'),match=/sources\s*=>\s*\[([^\]]+)\]/s.exec(component),actual=['userspace/services/acpi/native',...[...match[1].matchAll(/"([^"]+)"/g)].map(m=>m[1])];
if(JSON.stringify(actual)!==JSON.stringify(catalog.component_directories))throw Error('component directories changed');
const allSelections=fs.readFileSync(suite+'/selections.txt','utf8').trim().split('\n');if(new Set(allSelections).size!==allSelections.length||allSelections.length!==catalog.selection_count)throw Error('selection inventory');
const selections=selectionName===null?allSelections:catalog.named_selections?.[selectionName];
if(!Array.isArray(selections)||!selections.length||new Set(selections).size!==selections.length||selections.some(n=>!allSelections.includes(n)))throw Error('unknown or invalid named selection');
const runtimeSelections=catalog.runtime_selections??[];if(!Array.isArray(runtimeSelections)||new Set(runtimeSelections).size!==runtimeSelections.length||runtimeSelections.some(n=>typeof n!=='string'||!/^cubit-[a-z0-9_]+\.ad[bs]$/.test(n)||!allSelections.includes(n)||!inventory.has('userspace/runtime/gnat/'+n)))throw Error('runtime selection inventory');
function tool(name,env){const t=catalog.tools[name],p=env&&process.env[env]?process.env[env]:(t.repository_path?root+'/'+t.repository_path:t.path);if(sha(p)!==t.sha256)throw Error('tool mismatch '+name);pins[p]=t.sha256;return p;}
const compiler=tool('compiler'),manifest=tool('manifest','CCL_MANIFEST_TOOL'),build=tool('build','CCL_BUILD_TOOL');
function verify(){for(const[p,h]of Object.entries(pins))if(sha(p)!==h)throw Error('input drift '+p);}
if(validate){verify();console.log(JSON.stringify({validated:true,inputs:catalog.inputs.length,selections:selections.length,executed:false}));process.exit(0);}
if(process.env.TMPDIR!=='/home/doc/cubit-build-tmp')throw Error('Export TMPDIR before Nix');
const out=fs.mkdtempSync(process.env.TMPDIR+'/acpi-native-entry-'),source=out+'/source',generated=out+'/generated',objects=out+'/objects',runs=[];fs.mkdirSync(generated);fs.mkdirSync(objects);
for(const row of catalog.inputs){const p=source+'/'+row.path;fs.mkdirSync(path.dirname(p),{recursive:true});fs.copyFileSync(root+'/'+row.path,p);pins[p]=sha(p);}
fs.mkdirSync(source+'/userspace/runtime/adalib',{recursive:true});
function save(completed){fs.writeFileSync(out+'/RESULT.json',JSON.stringify({completed,profile,out,pins,runs,selections:profile==='native-object'?['acpi_native_instance.adb']:selections,newProof:false,nativeExecuted:false,hardwareValidated:false,scope:profile==='native-object'?'Actual ccl-build native instance object command in private snapshot; no link/full/kernel/image/boot.':'Actual component directories and runtime SDK, regenerated manifest Startup, selected checked/release semantics only. No objects/link/build/boot.'},null,2)+'\n');}
function run(label,argv,seconds,cwd=out){verify();const r=spawnSync('nice',['-n','19','timeout','--kill-after=2s',String(seconds),'prlimit','--as=25769803776',...argv],{cwd,encoding:'utf8',timeout:(seconds+3)*1000,maxBuffer:1048576}),output=(r.stdout??'')+(r.stderr??'');fs.writeFileSync(out+'/'+label+'.log',output);runs.push({label,status:r.status,error:r.error?.message??null,signal:r.signal,output});save(false);if(r.status!==0||r.error||r.signal)throw Error(label+'; '+out);verify();}
run('component',[build,'check','--source-root',source,source+'/'+catalog.component],30);
run('manifest',[manifest,source+'/userspace/ccl/catalogs/native-runtime-services.ccl',source+'/userspace/services/acpi/native/manifest.ccl','--output',out+'/manifest.S','--startup-output',generated+'/startup.ads','--schema',source+'/userspace/ccl/interfaces/executable-manifest.ccl'],30);
for(const n of ['startup.ads','startup.adb'])pins[generated+'/'+n]=sha(generated+'/'+n);
for(const name of (profile==='native-object'?['acpi_native_instance.adb']:selections)){let p=generated+'/'+name;if(!fs.existsSync(p)){p=catalog.component_directories.map(dir=>source+'/'+dir+'/'+name).find(fs.existsSync);if(!p&&(catalog.runtime_selections??[]).includes(name))p=source+'/userspace/runtime/gnat/'+name;if(!p||!fs.existsSync(p))throw Error('selected source missing '+name);}
 const nativeFlags=profile==='native-object'?['-c','-x','ada','-gnatA','-B'+catalog.binutils,'--RTS='+source+'/userspace/runtime','-gno-record-gcc-switches','-ffile-prefix-map='+out+'=.','-ffile-prefix-map='+source+'=.','-g','-gnatwa','-gnatw.X','-O2','-gnat2022','-fstack-usage','-fomit-frame-pointer','-mno-red-zone','-fno-pic',...catalog.component_directories.slice(1).map(dir=>'-I'+source+'/'+dir),'-I'+generated,p]:null;
 if(nativeFlags){fs.writeFileSync(out+'/NATIVE-COMMAND.json',JSON.stringify({origin:'Exact native instance compiler intent emitted by ccl-build in image15g/acpi.log; private source/output/Startup paths substituted. No semantic-only flag, check suppression or added warning-as-error flags.',compiler,flags:nativeFlags},null,2)+'\n');run('native-object-'+name,[compiler,...nativeFlags],180,objects);continue;}
 const flags=['-c','-x','ada','-gnatA','-B'+catalog.binutils,'--RTS='+source+'/userspace/runtime','-O0','-gnat2022','-gnatwa','-gnatwe','-gnatw.X','-gnatc',...(profile==='checked'?['-gnata','-gnato']:['-gnatp']),...(name==='startup.adb'?['-gnatwR']:[]),...((catalog.runtime_selections??[]).includes(name)?['-gnatg','-gnatyM120']:[]),'-I'+generated,...catalog.component_directories.map(dir=>'-I'+source+'/'+dir),p];run('compile-'+name,[compiler,...flags],180,objects);
}
if(profile==='native-object'){
 const obj=objects+'/acpi_native_instance.o',ali=objects+'/acpi_native_instance.ali';
 if(!fs.existsSync(obj)||!fs.existsSync(ali)||fs.statSync(obj).size===0)throw Error('Native object missing');
 const lines=fs.readFileSync(ali,'utf8').split('\n');for(const f of ['-O2','-mno-red-zone','-fno-pic'])if(!lines.includes('A '+f))throw Error('Native profile mismatch');if(lines.includes('A -gnatc')||lines.includes('A -gnatp'))throw Error('Unexpected semantic/suppressed native profile');
 pins[obj]=sha(obj);pins[ali]=sha(ali);verify();save(true);console.log(JSON.stringify({completed:true,profile,out,objects:1,alis:1,nativeExecuted:false,newProof:false}));process.exit(0);
}
const alis=fs.readdirSync(objects).filter(n=>n.endsWith('.ali')).sort(),expected=[...new Set(selections.map(n=>n.replace(/\.ad[bs]$/,'.ali')))].sort();if(JSON.stringify(alis)!==JSON.stringify(expected)||fs.readdirSync(objects).some(n=>n.endsWith('.o')))throw Error('artifact inventory');
const artifacts={};for(const n of alis){const p=objects+'/'+n,lines=fs.readFileSync(p,'utf8').split('\n');for(const f of ['-gnatc','-gnatwe',profile==='checked'?'-gnata':'-gnatp'])if(!lines.includes('A '+f))throw Error('profile '+n);artifacts[p]=sha(p);}fs.writeFileSync(out+'/ARTIFACTS.json',JSON.stringify(artifacts,null,2)+'\n');verify();save(true);console.log(JSON.stringify({completed:true,profile,out,selections:selections.length,alis:alis.length,objects:0,nativeExecuted:false,newProof:false}));
