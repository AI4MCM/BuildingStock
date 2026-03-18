### 2. Functionalities
### 3. Models

import warnings
warnings.filterwarnings('ignore')


import os
import math
import numpy as np, pandas as pd, math
import matplotlib.pyplot as plt
import geopandas as gp
import copy
import seaborn as sns
###
import torch
from torch import nn
import torch.nn.functional as F
###
from pysal.lib import weights
import pysal as ps
import esda
import spreg
###
from scipy import sparse
from scipy.sparse import coo_matrix
from scipy.sparse import diags
from scipy.sparse import csr_matrix
from scipy.spatial import distance
from scipy.sparse import eye
from scipy import sparse
from scipy import stats
from scipy.sparse import csgraph
###
from sklearn import preprocessing
from sklearn.metrics import mean_squared_error as mse
from sklearn.metrics import median_absolute_error as mae
from sklearn.neighbors import NearestNeighbors

def mkdir(path):
    folder = os.path.exists(path)
    if not folder:
        os.makedirs(path)
    else:
        print ("---  There exist a folder of the same name!  ---")
def row_normalize(mx):
    '''Row-normalize sparse matrix'''
    rowsum = np.array(mx.sum(1))
    r_inv = (rowsum ** -1).flatten()
    r_inv[np.isinf(r_inv)] = 0.
    r_mat_inv = diags(r_inv)
    mx = r_mat_inv.dot(mx)
    return mx
def unlog(x):
    '''return x to the power of 10'''
    return pow(10,x)

def check_symmetric(a, tol=1e-8):
    return np.all(np.abs(a-a.T) < tol)

def make_sym_matrix_boolean_sum(mx): # This will ensure the adjacent matrix to be symmetric no matter ways of definition
    return 1*np.logical_or(mx,mx.T)

def renormalized_trick_mx(mx): # This will add diagonal ones for the adjacent matrix
    return mx+np.eye(mx.shape[0])

def renormalized_trick_laplacian_old(mx):
    return np.eye(mx.shape[0])-csgraph.laplacian(mx,normed=True) # This will give D~^(-1/2)A~D~^(-1/2)

def renormalized_trick_laplacian(mx_tilde):
    degree_tilde = np.diag(np.sum(mx_tilde, axis=1))
    D_tilde_inv_sqrt=np.linalg.inv(np.sqrt(degree_tilde))
    return np.dot(D_tilde_inv_sqrt,mx_tilde).dot(D_tilde_inv_sqrt)

def step(model,optimizer,input_tensor,idx,target_tensor,adj): ##idx: use ids in the training set
    '''
    train with element-wise loss vector，return the mean scalar of the loss
    '''
    with torch.autograd.set_detect_anomaly(True):
        model.train()
        optimizer.zero_grad()
        output = model(input_tensor, adj)
        loss = F.mse_loss(output[idx], target_tensor[idx],reduce=False)
        loss.backward(torch.reshape(torch.ones(len(idx)).to(device),(len(idx),1)),retain_graph=False)
        optimizer.step()
        return loss.mean().item()

def evaluate(model,input_tensor,idx,target_tensor,adj):## idx: use ids in the validation set
    '''
    Monitor the loss of validation set during the training
    '''
    model.eval()
    output = model(input_tensor, adj)
    loss = F.mse_loss(output[idx], target_tensor[idx],reduce=False)
    return loss.mean().item()

def evaluate_MAE(model,input_tensor,idx,target_tensor,adj):## idx: use ids in the training set
    '''
    Monitor the Mean abosolute error of validation set during the training
    '''
    model.eval()
    output = model(input_tensor, adj)
    loss = F.l1_loss(output[idx], target_tensor[idx],reduce=False)
    return loss.mean().item()

def evaluate_MAPE(model,input_tensor,idx,target_tensor,adj):## idx: use ids in the validation set
    '''
    Monitor the Mean abosolute percentage error of validation set during the training
    '''
    model.eval()
    output = model(input_tensor, adj)
    MAPE = F.l1_loss(output[idx], target_tensor[idx],reduce=False)/target_tensor[idx]
    return MAPE.mean().item()

def return_results(model,input_tensor,idx,target_tensor,adj): ## return results as arrays
    '''
    call a model and get the predicted array and the ground truth array
    '''
    model.eval()
    output = model(input_tensor, adj)
    return output[idx].cpu().detach().numpy(),target_tensor[idx].cpu().detach().numpy()



