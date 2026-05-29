import argparse
import logging
import warnings

import cv2
import xml.etree.ElementTree as ET
import os
import natsort
import time
import glob
import concurrent.futures
import numpy
from datetime import datetime

from detection.detector import CommonConfig
from detection.detector_pytorch import Yolov5Detector, Detectron2Detector, UltralyticsDetector


def load_detectors(detector_config, min_height, max_height, min_width, max_width, shape, threshold=0.0, yolov5_ver=None):

	detectors = []

	tree = ET.parse(detector_config)
	root = tree.getroot()

	for d in root.findall('detector'):
		config = {}

		if d.get('type') == 'yolov5':
			config = CommonConfig(config, min_height, max_height, min_width, max_width, shape, 0, threshold)
			config['model_file'] = d.get('model_file')
			if 'threshold' in d.attrib:
				config['threshold'] = float(d.get('threshold'))
			elif (threshold > 0):
				config['threshold'] = threshold
			else:
				config['threshold'] = 0.01			

			detector = Yolov5Detector()
			detector.yolov5_version = d.get('version', None) if yolov5_ver is None else yolov5_ver
			if d.get('version') is not None and yolov5_ver is not None:
				if d.get('version') != yolov5_ver:
					print(
						f'Configuration file Yolov5 version "{d.get("version")}" '
						f'overwritten by passed Yolov5 version "{yolov5_ver}"'
					)
			else:
				warnings.warn('Yolov5 version not specified. Assuming "latest".')
			detector.load(weights=config['model_file'], conf_thresh=config['threshold'])
			detectors.append(detector)

		elif d.get('type') == 'ultralytics':
			config = CommonConfig(config, min_height, max_height, min_width, max_width, shape, 0, threshold)
			config['model_file'] = d.get('model_file')
			if 'threshold' in d.attrib:
				config['threshold'] = float(d.get('threshold'))
			elif (threshold > 0):
				config['threshold'] = threshold
			else:
				config['threshold'] = 0.01			

			detector = UltralyticsDetector()
			detector.load(weights=config['model_file'], conf_thresh=config['threshold'])
			detectors.append(detector)


		elif d.get('type') == 'detectron2':
			config = CommonConfig(config, min_height, max_height, min_width, max_width, shape, 0, threshold)
			config['config_file'] = d.get('config_file')
			config['weight_file'] = d.get('weight_file')
			if 'threshold' in d.attrib:
				config['threshold'] = float(d.get('threshold'))
			elif threshold > 0:
				config['threshold'] = threshold
			else:
				config['threshold'] = 0.01			

			detector = Detectron2Detector()
			detector.load(config_file=config['config_file'], weights_file=config['weight_file'], conf_thresh=config['threshold'])
			detectors.append(detector)

	return detectors

def iou(det1, det2):

	if(det1['class'] != det2['class']):
		return 0

	intersection_l = max(det1['left'], det2['left'])
	intersection_r = min(det1['right'], det2['right'])
	intersection_t = max(det1['top'], det2['top'])
	intersection_b = min(det1['bottom'], det2['bottom'])

	union_l = min(det1['left'], det2['left'])
	union_r = max(det1['right'], det2['right'])
	union_t = min(det1['top'], det2['top'])
	union_b = max(det1['bottom'], det2['bottom'])

	if (intersection_r < intersection_l) | (intersection_b < intersection_t):
		return 0
	else:
		return ((intersection_r - intersection_l + 1)*(intersection_b - intersection_t + 1)) / ((union_r - union_l + 1)*(union_b - union_t + 1))

def merge_detections(detections_by_detector, threshold):

	merged_detections = []

	# loop through all detections for all detectors
	for count, detections in enumerate(detections_by_detector):

		# loop through the detections for this detector
		for d in detections:

			# check that this detection has not already been merged
			if 'merged' not in d:

				# if it hasn't, create a new object for it
				merged_det = {}
				merged_det['sources'] = []
				merged_det['sources'].append(d)
				merged_det['sources'][-1]['det_idx'] = count
				merged_det['class'] = d['class']

				# set the object we're analysing to 'merged'
				d['merged'] = True

				for count_2, detections_2 in enumerate(detections_by_detector):

						# loop through the detections for this detector
						for d_2 in detections_2:

							# check that this detection has not already been merged
							if 'merged' not in d_2:

								# check the overlap between this and the source object
								if (iou(d, d_2) >= threshold):
									merged_det['sources'].append(d_2)
									merged_det['sources'][-1]['det_idx'] = count_2

									# set the object we're analysing to 'merged'
									d_2['merged'] = True

				merged_detections.append(merged_det)

	# loop through merged detection now and:
	# - compute an average position
	# - count how many things "support" it
	for m in merged_detections:
		m['total_detections'] = len(m['sources'])

		m['left'] = 0
		m['top'] = 0
		m['right'] = 0
		m['bottom'] = 0
		m['confidence'] = 0
		for s in m['sources']:
			m['left'] 	+= s['left']
			m['right'] 	+= s['right']
			m['top'] 	+= s['top']
			m['bottom'] += s['bottom']
			m['confidence'] += s['confidence']

		m['left'] 	/= m['total_detections']
		m['top'] 	/= m['total_detections']
		m['right'] 	/= m['total_detections']
		m['bottom'] /= m['total_detections']
		m['source'] = 0
		m['value'] 	= m['total_detections'] / len(detections_by_detector)
		m['confidence'] /= len(detections_by_detector)

		m['frame_number'] = 0
		m['filename'] = ''
		m['long'] = 0
		m['lat'] = 0
		m['long2'] = 0
		m['lat2'] = 0

	return merged_detections

def detect(frame, detectors, use_threading = True, max_workers = 16):

	results = []

	if (use_threading is True):
		with concurrent.futures.ThreadPoolExecutor(max_workers=max_workers) as executor:
			executor_results = []

			# submit detector threads
			for d in detectors:
				#result = d.detect(frame)
				executor_results.append(executor.submit(d.detect, frame)) 

			# wait for all threads to finish
			concurrent.futures.wait(executor_results)

			for e in executor_results:
				results.append(e.result())
	else:
		for d in detectors:
			result = d.detect(frame)
			results.append(result)

	return results