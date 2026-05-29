from detection.detector import ParseXML, CommonConfig
import numpy

import cv2

# yolo v5 imports
import torch
#torch.serialization.safe_globals([models.yolo.Model])

# detectron2 imports
import detectron2
from detectron2.engine import DefaultPredictor
from detectron2.config import get_cfg

from ultralytics import YOLO

class UltralyticsDetector:
    def __init__(self):
        self.model = None
        self.device = torch.device('cpu' if not torch.cuda.is_available() else 'cuda:0')
        self.image_size = 640
        self.conf_thresh = 0.1
        self.iou_thresh = 0.45
        self.yolov5_version = None

    def load(self, weights, image_size=640, conf_thresh=0.1, iou_thresh=0.45):
        self.model = YOLO(weights)

        self.model = self.model.to(self.device)
        self.model.eval()

        self.image_size = image_size
        self.conf_thresh = conf_thresh
        self.iou_thresh = iou_thresh

        self.model.conf = self.conf_thresh
        self.model.iou = self.iou_thresh

    def detect(self, image):
        output = self.model(image, verbose=False)
        boxes = output[0].boxes

        detections = []
        # output.xyxy will have num_detections rows, each of which is [left, top, right, bottom, conf, class_id]
        for i in boxes.data.cpu().numpy():#output.xyxy[0].numpy():
            d = {}
            d['left'] = i[0]#*image.shape[1]
            d['right'] = i[2]#*image.shape[1]
            d['top'] = i[1]#*image.shape[0]
            d['bottom'] = i[3]#*image.shape[0]
            d['confidence'] = i[4]
            d['class'] = i[5]
            detections.append(d)

        return detections


class Yolov5Detector:
    def __init__(self):
        self.model = None
        self.device = torch.device('cpu' if not torch.cuda.is_available() else 'cuda:0')
        self.image_size = 640
        self.conf_thresh = 0.1
        self.iou_thresh = 0.45
        self.yolov5_version = None

    def load(self, weights, image_size=640, conf_thresh=0.1, iou_thresh=0.45):
        try:        
            self.model = torch.hub.load('ultralytics/yolov5', 'custom', path=weights, skip_validation=True, verbose=True)
        except TypeError as e:
            if "custom() got an unexpected keyword argument" in str(e):
                self.model = torch.hub.load('ultralytics/yolov5', 'custom', path_or_model=weights, force_reload=False, skip_validation=True, verbose=True)
            else:
                raise e

        self.model = self.model.to(self.device)
        self.model.eval()

        self.image_size = image_size
        self.conf_thresh = conf_thresh
        self.iou_thresh = iou_thresh

        self.model.conf = self.conf_thresh
        self.model.iou = self.iou_thresh

    def detect(self, image):
        output = self.model(image, size=self.image_size)
        boxes = output.xyxy[0].to("cpu").numpy()

        detections = []
        # output.xyxy will have num_detections rows, each of which is [left, top, right, bottom, conf, class_id]
        for i in boxes:#output.xyxy[0].numpy():
            d = {}
            d['left'] = i[0]#*image.shape[1]
            d['right'] = i[2]#*image.shape[1]
            d['top'] = i[1]#*image.shape[0]
            d['bottom'] = i[3]#*image.shape[0]
            d['confidence'] = i[4]
            d['class'] = i[5]
            detections.append(d)

        return detections


class Detectron2Detector:

    def __init__(self):
        self.cfg = get_cfg()
        self.conf_thresh = 0.1
        self.predictor = None

    def load(self, config_file, weights_file, conf_thresh):
        self.cfg.merge_from_file(config_file)
        self.conf_thresh = conf_thresh
        self.cfg.MODEL.WEIGHTS = weights_file
        self.cfg.MODEL.ROI_HEADS.SCORE_THRESH_TEST = conf_thresh
        if not torch.cuda.is_available():
            self.cfg.MODEL.DEVICE = 'cpu'
        self.predictor = DefaultPredictor(self.cfg)

    def detect(self, image):        
        output = self.predictor(image)  # format is documented at https://detectron2.readthedocs.io/tutorials/models.html#model-output-format
        output = output["instances"].to("cpu")

        # can also get instances, don't need these right now
        # instances.get("pred_classes").numpy()
        boxes = output.get("pred_boxes").tensor.numpy()
        scores = output.get("scores").numpy()
        classes = output.get("pred_classes").numpy()

        detections = []
        for i in range(len(boxes)):
            d = {}
            d['left'] = boxes[i][0]
            d['right'] = boxes[i][2]
            d['top'] = boxes[i][1]
            d['bottom'] = boxes[i][3]
            d['confidence'] = scores[i]
            d['class'] = classes[i]
            detections.append(d)

        return detections

