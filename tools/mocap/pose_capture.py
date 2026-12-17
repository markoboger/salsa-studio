"""Spike fallback capture for two dancers in one camera:
YOLO11-pose (Ultralytics) finds and tracks the two people, MediaPipe Pose Landmarker (heavy) lifts each person crop to
33 3D world landmarks (metres, hip-centred). Output JSON: per person per frame image (normalised to full frame) + world."""
import sys, json, itertools, time, cv2, numpy as np, mediapipe as mp
from ultralytics import YOLO
from mediapipe.tasks import python as mpp
from mediapipe.tasks.python import vision
video, model, out = sys.argv[1], sys.argv[2], sys.argv[3]
t0=time.time()
yolo = YOLO("yolo11m-pose.pt")
seg = YOLO("yolo11m-seg.pt")
lm = vision.PoseLandmarker.create_from_options(vision.PoseLandmarkerOptions(base_options=mpp.BaseOptions(model_asset_path=model),
    running_mode=vision.RunningMode.IMAGE, num_poses=2, min_pose_detection_confidence=0.3))
cap = cv2.VideoCapture(video); fps = cap.get(cv2.CAP_PROP_FPS); W=int(cap.get(3)); H=int(cap.get(4))
tracks={0:[],1:[]}; last={0:None,1:None}; i=0
while True:
    ok, frame = cap.read()
    if not ok: break
    r = yolo.predict(frame, classes=[0], conf=0.3, verbose=False)[0]
    boxes = r.boxes.xyxy.cpu().numpy() if r.boxes is not None else np.zeros((0,4))
    kps = r.keypoints.xy.cpu().numpy() if r.keypoints is not None else None
    order = np.argsort(-(boxes[:,2]-boxes[:,0])*(boxes[:,3]-boxes[:,1]))[:2]
    dets=[(((boxes[k,0]+boxes[k,2])/2/W,(boxes[k,1]+boxes[k,3])/2/H), boxes[k], kps[k] if kps is not None else None) for k in order]
    assign={}
    if dets:
        if last[0] is None and last[1] is None:
            for t,d in enumerate(sorted(dets,key=lambda d:d[0][0])): assign[t]=d
        else:
            best=None
            for perm in itertools.permutations(range(len(dets)), min(2,len(dets))):
                c=sum((dets[di][0][0]-(last[t] or (.5,.5))[0])**2+(dets[di][0][1]-(last[t] or (.5,.5))[1])**2 for t,di in enumerate(perm))
                if best is None or c<best[0]: best=(c,perm)
            for t,di in enumerate(best[1]): assign[t]=dets[di]
    rgb=cv2.cvtColor(frame,cv2.COLOR_BGR2RGB)
    # person masks: in each person's crop, paint the partner's pixels with the background so the lifter sees one body
    sr = seg.predict(frame, classes=[0], conf=0.3, retina_masks=True, verbose=False)[0]
    masks=[]
    if sr.masks is not None:
        mb=sr.boxes.xyxy.cpu().numpy(); md=sr.masks.data.cpu().numpy()>0.5
        for t,dd in assign.items():
            bx=dd[1]
            def iou(a,b):
                ix=max(0,min(a[2],b[2])-max(a[0],b[0])); iy=max(0,min(a[3],b[3])-max(a[1],b[1])); I=ix*iy
                return I/((a[2]-a[0])*(a[3]-a[1])+(b[2]-b[0])*(b[3]-b[1])-I+1e-9)
            k=max(range(len(mb)),key=lambda k:iou(bx,mb[k])) if len(mb) else None
            masks.append((t,md[k] if k is not None else None))
    own={t:m for t,m in masks}
    bg=np.median(rgb.reshape(-1,3),axis=0).astype(np.uint8)
    for t,d in assign.items():
        last[t]=d[0]; x0,y0,x1,y1=d[1]; pw,ph=(x1-x0)*.25,(y1-y0)*.1
        x0,y0,x1,y1=int(max(0,x0-pw)),int(max(0,y0-ph)),int(min(W,x1+pw)),int(min(H,y1+ph))
        view=rgb.copy()
        other=[m for tt,m in own.items() if tt!=t and m is not None]
        if other and own.get(t) is not None: view[other[0] & ~own[t]]=bg
        crop=np.ascontiguousarray(view[y0:y1,x0:x1])
        res=lm.detect(mp.Image(image_format=mp.ImageFormat.SRGB,data=crop))
        if not res.pose_world_landmarks: continue
        # pick the MediaPipe pose that matches this person's YOLO keypoints (the crop may contain the partner too)
        coco = d[2]/[W,H] if d[2] is not None else None
        best=None
        for k,cand in enumerate(res.pose_landmarks):
            img=[[(x0+p.x*(x1-x0))/W,(y0+p.y*(y1-y0))/H,p.z,p.visibility] for p in cand]
            if coco is None: err=0.0
            else:
                pairs=[(mi,ci) for mi,ci in zip((11,12,23,24,25,26,27,28),(5,6,11,12,13,14,15,16)) if coco[ci].any()]
                err=float(np.mean([np.hypot(img[mi][0]-coco[ci][0], img[mi][1]-coco[ci][1]) for mi,ci in pairs])) if pairs else 0.0
            if best is None or err<best[0]: best=(err,k,img)
        if best[0] > 0.03: continue
        img=best[2]
        tracks[t].append({"f":i,"image":img,"matchError":round(best[0],4),"world":[[p.x,p.y,p.z] for p in res.pose_world_landmarks[best[1]]],
                          "coco2d":(d[2]/[W,H]).round(4).tolist() if d[2] is not None else None})
    i+=1
json.dump({"source":video,"fps":fps,"frames":i,"width":W,"height":H,
  "method":"YOLO11m-pose tracking + MediaPipe Pose Landmarker heavy per crop (33 BlazePose landmarks, world metres, y down)",
  "persons":[{"id":t,"frames":tracks[t]} for t in (0,1)]},open(out,"w"))
lm.close()
print("frames",i,"fps",round(fps,3),"p0",len(tracks[0]),"p1",len(tracks[1]),"seconds",round(time.time()-t0,1))
