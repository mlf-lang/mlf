#!/usr/bin/env python3
"""Linux process-tree watchdog promoted from the reviewed cloud qualification runner.

Tracks descendant identities via /proc starttime as well as the unreaped leader
process group. Observes leader exit without reaping so its PID/PGID stays
reserved through final sampling and cleanup, uses flag-only signal handling,
degrades gracefully on persistent non-ECHILD probe errors without skipping
SIGKILL/wait, and performs at most one terminal proc.wait() with zero post-wait
or post-ECHILD signaling. Resource failure is never a successful negative control."""
import argparse,errno,json,os,select as select_mod,shutil,signal,stat,subprocess,time
from pathlib import Path


def output_bytes(root):
 # Atomic cache publication may remove a descendant between walk steps.
 # Only that missing-child race is tolerated; the monitored root and all
 # other traversal failures remain fatal, including a root lost mid-scan.
 def validate_root():
  if not stat.S_ISDIR(root.stat().st_mode):raise NotADirectoryError(str(root))
 validate_root()
 root_absolute=Path(os.path.abspath(root))
 enumerated_children=set()
 def traversal_error(error):
  if isinstance(error,FileNotFoundError) and error.errno==errno.ENOENT and error.filename is not None:
   missing=Path(os.path.abspath(error.filename))
   if missing in enumerated_children and missing!=root_absolute and root_absolute in missing.parents:return
  raise error
 total=0
 for directory, dirs, files in os.walk(root,followlinks=False,onerror=traversal_error):
  enumerated_children.update(Path(os.path.abspath(Path(directory)/name)) for name in dirs)
  for name in files:
   try:info=(Path(directory)/name).lstat()
   except FileNotFoundError:continue
   if stat.S_ISREG(info.st_mode):total+=info.st_size
 validate_root()
 return total


def observe_leader(pid):
 """Observe child exit without reaping so its PID/PGID remains reserved.

 Returns 'running', 'exited' (unreaped zombie still owned by us), or 'lost'
 (ECHILD: ownership lost; PID/PGID must never be signaled). Non-ECHILD OSError
 is raised to callers so they can distinguish probe failures from ECHILD.
 """
 if hasattr(os,'waitid'):
  try:
   info=os.waitid(os.P_PID,pid,os.WEXITED|os.WNOHANG|os.WNOWAIT)
  except ChildProcessError:
   return 'lost'
  return 'exited' if info is not None else 'running'
 if hasattr(select_mod,'kqueue'):
  kq=select_mod.kqueue()
  try:
   ev=select_mod.kevent(pid,filter=select_mod.KQ_FILTER_PROC,flags=select_mod.KQ_EV_ADD,fflags=select_mod.KQ_NOTE_EXIT)
   try:kq.control([ev],0,0)
   except ProcessLookupError:
    return 'lost' if signal.getsignal(signal.SIGCHLD)==signal.SIG_IGN else 'exited'
   return 'exited' if kq.control(None,1,0) else 'running'
  finally:
   kq.close()
 raise RuntimeError('non-reaping leader observation requires os.waitid or select.kqueue')


def read_starttime(pid):
 try:
  return Path(f'/proc/{pid}/stat').read_text().split(') ',1)[1].split()[19]
 except (FileNotFoundError,ProcessLookupError,PermissionError,IndexError):
  return None


def main():
    import resource

    p=argparse.ArgumentParser();p.add_argument('--seconds',type=int,default=600);p.add_argument('--address-space-mib',type=int,default=1024);p.add_argument('--rss-mib',type=int,default=1024);p.add_argument('--max-output-mib',type=int,default=0);p.add_argument('--disk-free-mib',type=int,default=768);p.add_argument('out',type=Path);p.add_argument('command',nargs=argparse.REMAINDER);a=p.parse_args();a.out.mkdir(parents=True,exist_ok=True)
    if not a.command or min(a.seconds,a.address_space_mib,a.rss_mib,a.disk_free_mib)<=0 or a.max_output_mib<0:p.error('positive limits and a command are required')
    address_limit=a.address_space_mib*1024**2;limit=a.rss_mib*1024**2;floor=3*1024**3;disk_floor=a.disk_free_mib*1024**2
    receipt={'complete':False,'command':a.command,'limits':{'wall_seconds':a.seconds,'address_space_per_process':address_limit,'process_tree_rss_bytes':limit,'host_available_floor':floor,'disk_free_floor':disk_floor,'max_output_bytes':a.max_output_mib*1024**2 if a.max_output_mib else None},'samples':[]}
    proc=None;leader_starttime=None;owns_leader=False;reaped=False;leader_lost=False
    received_signal=None
    start=time.monotonic();reason=None

    def on_signal(signum, frame):
        nonlocal received_signal
        # Strictly flag-only: never raise asynchronously during Popen/cleanup/reap.
        if received_signal is None:
            received_signal=signum

    def _signal_received():
        # Python function entry runs CPython's eval-breaker so any signal just
        # unblocked by pthread_sigmask invokes on_signal before flag inspection.
        return received_signal is not None

    def check_interrupted():
        if _signal_received():
            raise RuntimeError('watchdog interrupted by signal '+str(received_signal))

    def check_leader(*, swallow_oserror=False):
        nonlocal leader_lost,owns_leader,reaped
        # Single sticky observation entry point: once ECHILD ('lost') is seen,
        # ownership is permanently revoked and no further kernel probes run.
        if leader_lost:
            return 'lost'
        try:
            state=observe_leader(proc.pid)
        except OSError:
            if swallow_oserror:
                return 'probe_error'
            raise
        if state=='lost':
            leader_lost=True
            owns_leader=False
            reaped=True
            return 'lost'
        return state

    def safe_descendants():
        try:
            return descendants(), True
        except OSError:
            return {}, False

    def available():
        for line in Path('/proc/meminfo').read_text().splitlines():
            if line.startswith('MemAvailable:'):return int(line.split()[1])*1024
        raise RuntimeError('Cannot measure host available memory')
    tracked = {}
    def descendants():
        table = {}
        for path in Path('/proc').iterdir():
            if not path.name.isdigit():continue
            try:
                fields=(path/'stat').read_text().split(') ',1)[1].split()
                table[int(path.name)] = (int(fields[1]),int(fields[2]),fields[19],int((path/'statm').read_text().split()[1])*os.sysconf('SC_PAGE_SIZE'),fields[0])
            except (FileNotFoundError,ProcessLookupError,PermissionError,IndexError,ValueError):pass
        if proc is None:return {}
        owned = {pid for pid,identity in tracked.items() if pid in table and table[pid][2]==identity}
        # Only admit group members by PGID when the unreaped leader matches its
        # recorded starttime identity. Without a starttime anchor, trust only
        # the unreaped leader slot itself and never sweep unknown PIDs by PGID.
        if owns_leader:
            leader_info = table.get(proc.pid)
            if leader_info is not None:
                if leader_starttime is not None and leader_info[2]==leader_starttime:
                    owned.add(proc.pid)
                    owned |= {pid for pid,info in table.items() if info[1]==proc.pid}
                elif leader_starttime is None:
                    owned.add(proc.pid)
        while True:
            added={pid for pid,info in table.items() if info[0] in owned}-owned
            if not added:break
            owned |= added
        for pid in owned:tracked[pid]=table[pid][2]
        return {pid:table[pid] for pid in owned if table[pid][4]!='Z'}
    def rss(pgid):
        return sum(info[3] for info in descendants().values())
    def restrict():
        os.environ['MLF_BUILD_SCOPE']=str(os.getpgrp())
        resource.setrlimit(resource.RLIMIT_AS,(address_limit,address_limit));resource.setrlimit(resource.RLIMIT_CPU,(a.seconds,a.seconds))
    def write_receipt_file():
        temporary=a.out/'bounded-receipt.json.tmp'
        target=a.out/'bounded-receipt.json'
        temporary.write_text(json.dumps(receipt,indent=2)+'\n')
        os.replace(temporary,target)
    def save():
        write_receipt_file()
    def mark_interrupted():
        nonlocal reason
        receipt['complete']=False
        if reason is None:
            reason='RuntimeError: watchdog interrupted by signal '+str(received_signal)
        receipt['reason']=reason
    def publish_final_receipt():
        receipt['reason']=reason
        receipt['elapsed_seconds']=time.monotonic()-start
        receipt['peak_group_rss']=max((x['group_rss'] for x in receipt['samples']),default=0)
        if proc is not None:receipt['exit_code']=proc.returncode
        if not receipt['complete']:
            write_receipt_file()
            return
        if _signal_received():
            mark_interrupted()
            write_receipt_file()
            return
        temporary=a.out/'bounded-receipt.json.tmp'
        target=a.out/'bounded-receipt.json'
        temporary.write_text(json.dumps(receipt,indent=2)+'\n')
        commit_signals={signal.SIGTERM,signal.SIGINT}
        has_sigmask=hasattr(signal,'pthread_sigmask')
        aborted_before_replace=False
        prev_mask=signal.pthread_sigmask(signal.SIG_BLOCK,commit_signals) if has_sigmask else None
        try:
            if _signal_received():
                aborted_before_replace=True
                try:temporary.unlink()
                except FileNotFoundError:pass
            else:
                os.replace(temporary,target)
        finally:
            if has_sigmask:
                signal.pthread_sigmask(signal.SIG_SETMASK,prev_mask)
        if aborted_before_replace or _signal_received():
            mark_interrupted()
            write_receipt_file()
    def reap_once():
        nonlocal owns_leader,reaped
        if reaped or leader_lost or proc is None:return
        owns_leader=False
        reaped=True
        try:proc.wait()
        except ChildProcessError:pass
    def stop():
        if proc is None or reaped or not owns_leader or leader_lost:return
        state=check_leader(swallow_oserror=True)
        if state=='lost':return
        owned,desc_ok=safe_descendants()
        if state=='exited' and desc_ok and not owned:
            # Leader already exited with no surviving verified descendants;
            # reap once without sending any spurious signals.
            reap_once();return
        try:os.killpg(proc.pid,signal.SIGTERM);os.killpg(proc.pid,signal.SIGCONT)
        except ProcessLookupError:pass
        for pid in list(owned):
            if pid!=proc.pid:
                try:os.kill(pid,signal.SIGTERM);os.kill(pid,signal.SIGCONT)
                except ProcessLookupError:pass
        deadline=time.monotonic()+0.5
        while time.monotonic()<deadline:
            state=check_leader(swallow_oserror=True)
            if state=='lost':return
            cur_owned,cur_ok=safe_descendants()
            if state=='exited' and cur_ok and not cur_owned:break
            time.sleep(0.01)
        state=check_leader(swallow_oserror=True)
        if state=='lost':return
        cur_owned,cur_ok=safe_descendants()
        # On 'probe_error' or unreadable /proc, exit is unconfirmed so escalate to SIGKILL + single wait.
        if state!='exited' or not cur_ok or cur_owned:
            try:os.killpg(proc.pid,signal.SIGKILL)
            except ProcessLookupError:pass
            kill_deadline=time.monotonic()+2.0
            while True:
                state_k=check_leader(swallow_oserror=True)
                if state_k=='lost':return
                alive,ok_k=safe_descendants()
                if state_k=='exited' and (not ok_k or not alive):break
                if state_k=='probe_error' and (not ok_k or not alive):break
                for pid in alive:
                    try:os.kill(pid,signal.SIGKILL)
                    except ProcessLookupError:pass
                if time.monotonic()>=kill_deadline:break
                time.sleep(0.01)
        reap_once()
    def sample_and_check():
        sample={'seconds':time.monotonic()-start,'group_rss':rss(proc.pid),'host_available':available(),'disk_free':shutil.disk_usage(a.out).free}
        if a.max_output_mib:
            sample['output_bytes']=output_bytes(a.out)
        receipt['samples'].append(sample);save()
        if sample.get('output_bytes',0)>a.max_output_mib*1024**2 and a.max_output_mib:raise RuntimeError('output growth limit')
        if sample['seconds']>=a.seconds:raise RuntimeError('wall-time limit')
        if sample['group_rss']>limit:raise RuntimeError('process-group RSS limit')
        if sample['host_available']<floor:raise RuntimeError('host memory floor')
        if sample['disk_free']<disk_floor:raise RuntimeError('disk free floor')

    prev_signals={}
    try:
        for sig in (signal.SIGTERM,signal.SIGINT):
            prev_signals[sig]=signal.signal(sig,on_signal)
        try:
            check_interrupted()
            if available()<floor:raise RuntimeError('host available memory below floor before start')
            if shutil.disk_usage(a.out).free<disk_floor:raise RuntimeError('disk free below floor before start')
            with (a.out/'build.log').open('wb') as log:
                proc=subprocess.Popen(a.command,stdout=log,stderr=subprocess.STDOUT,start_new_session=True,preexec_fn=restrict)
                owns_leader=True
                leader_starttime=read_starttime(proc.pid)
                if leader_starttime is not None:tracked[proc.pid]=leader_starttime
                receipt['process_group']=proc.pid
                check_interrupted()
                while True:
                    check_interrupted()
                    state=check_leader()
                    if state=='lost':
                        raise RuntimeError('lost child process ownership (ECHILD)')
                    if state=='exited':break
                    sample_and_check()
                    next_sample=time.monotonic()+0.2
                    exited=False
                    while time.monotonic()<next_sample:
                        check_interrupted()
                        inner_state=check_leader()
                        if inner_state=='lost':
                            raise RuntimeError('lost child process ownership (ECHILD)')
                        if inner_state=='exited':
                            exited=True
                            break
                        time.sleep(0.02)
                    if exited:break
                # Leader exited while remaining unreaped (PGID still reserved):
                # run final accounting & descendant check BEFORE single terminal reap.
                check_interrupted()
                sample_and_check()
                if descendants():raise RuntimeError('descendants remained after command completion')
                check_interrupted()
                reap_once()
                receipt['exit_code']=proc.returncode
                check_interrupted()
                receipt['complete']=proc.returncode==0
        except BaseException as exc:
            reason=type(exc).__name__+': '+str(exc);stop()
        finally:
            if proc is not None and not reaped:
                stop()
            publish_final_receipt()
            print(json.dumps({k:v for k,v in receipt.items() if k!='samples'}))
    finally:
        for sig,handler in prev_signals.items():
            signal.signal(sig,handler)
    return 0 if receipt['complete'] else 1


if __name__ == '__main__':
    raise SystemExit(main())
