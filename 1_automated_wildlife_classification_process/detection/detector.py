# import other stuff
import cv2
import os
import numpy as np
import time
import argparse
import xml.etree.ElementTree as ET

def CommonConfig(config, min_height, max_height, min_width, max_width, shape, mode = 0, threshold = 0.01):
	config['min_width'] = min_width
	config['max_width'] = max_width
	config['min_height'] = min_height
	config['max_height'] = max_height
	config['mode'] = mode
	config['shape'] = shape
	config['threshold'] = threshold
	return config

def ParseXML(file, min_height, max_height, min_width, max_width, shape, mode = 0, threshold = 0.01):
	config = {}
	config['darkflow'] = {}
	config['darkflow']['enabled'] = False
	config['retinanet'] = {}
	config['retinanet']['enabled'] = False
	config['frcnn'] = {}
	config['frcnn']['enabled'] = False
	config['yolov5'] = {}
	config['yolov5']['enabled'] = False
	config['detectron2'] = {}
	config['detectron2']['enabled'] = False

	tree = ET.parse(file)
	root = tree.getroot()

	frcnnconfig = root.find('fasterRCNN')
	if frcnnconfig is not None:
		config['frcnn']['enabled'] = True
		config['frcnn'] = CommonConfig(config['frcnn'], min_height, max_height, min_width, max_width, shape, mode, threshold)

		config['frcnn']['model_file'] = frcnnconfig.get('model')
		config['frcnn']['backbone'] = frcnnconfig.get('backbone')
		if 'threshold' in frcnnconfig.attrib:
			config['frcnn']['threshold'] = frcnnconfig.get('threshold')
		if 'max_per_image' in frcnnconfig.attrib:
			config['frcnn']['max_per_image'] = frcnnconfig.get('max_per_image')
		else:
			config['frcnn']['max_per_image'] = 300

	darkflowconfig = root.find('darkflow')
	if darkflowconfig is not None:
		config['darkflow']['enabled'] = True
		config['darkflow'] = CommonConfig(config['darkflow'], min_height, max_height, min_width, max_width, shape, mode, threshold)

		config['darkflow']['checkpoint'] = darkflowconfig.get('checkpoint')
		config['darkflow']['checkpointdir'] = darkflowconfig.get('checkpointdir')
		config['darkflow']['model_path'] = darkflowconfig.get('model')
		config['darkflow']['labels'] = darkflowconfig.get('labels')
		if 'threshold' in darkflowconfig.attrib:
			config['darkflow']['threshold'] = darkflowconfig.get('threshold')

	retinanetconfig = root.find('retinanet')
	if retinanetconfig is not None:
		config['retinanet']['enabled'] = True
		config['retinanet'] = CommonConfig(config['retinanet'], min_height, max_height, min_width, max_width, shape, mode, threshold)

		config['retinanet']['model_file'] = retinanetconfig.get('model')
		config['retinanet']['backbone'] = retinanetconfig.get('backbone')
		if 'threshold' in retinanetconfig.attrib:
			config['retinanet']['threshold'] = retinanetconfig.get('threshold')

	yolov5config = root.find('yolov5')
	if yolov5config is not None:
		config['yolov5']['enabled'] = True
		config['yolov5'] = CommonConfig(config['yolov5'], min_height, max_height, min_width, max_width, shape, mode, threshold)
		config['yolov5']['model_file'] = yolov5config.get('model_file')
		if 'threshold' in yolov5config.attrib:
			config['yolov5']['threshold'] = float(yolov5config.get('threshold'))

	detectron2config = root.find('detectron2')
	if detectron2config is not None:
		config['detectron2']['enabled'] = True
		config['detectron2'] = CommonConfig(config['detectron2'], min_height, max_height, min_width, max_width, shape, mode, threshold)
		config['detectron2']['config_file'] = detectron2config.get('config_file')
		config['detectron2']['weight_file'] = detectron2config.get('weight_file')
		if 'threshold' in detectron2config.attrib:
			config['detectron2']['threshold'] = float(detectron2config.get('threshold'))

	return config
