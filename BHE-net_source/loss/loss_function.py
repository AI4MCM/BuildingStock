
import torch 
# import torch.nn as nn
import torch.nn.functional as F
# from torch.autograd import Function
# import numpy as np
# import os
# from PIL import Image
from sklearn.metrics import confusion_matrix
import copy


def REL(pre,label):
    # pre_numpy=pre.cpu().detach().numpy()
    # label_numpy=label.cpu().detach().numpy()
    # deta=np.abs(pre_numpy-label_numpy)/label_numpy
    # deta[label_numpy==0]=0
    # deta_sum=np.sum(deta)
    # label_numpy[label_numpy>0]=1
    # result=deta_sum/np.sum(label_numpy)
    # return result

    deta = torch.abs(pre - label) / label

    deta[label == 0] = 0
    deta_sum = torch.sum(deta)
    label[label > 0] = 1
    result = deta_sum / torch.sum(label)

    return result





def loss_weight(data, weight):
    precision0 = torch.exp(-weight)
    loss = data * precision0/2 + weight/2
    return loss

def loss_weight_UIS(data,weight):
    precision0 = torch.exp(-weight)
    loss = data * precision0 + weight/2
    return loss



def mseloss_local(seg_logit, seg_label): 
    ignore_index=0
    valid_mask = torch.where(seg_label !=ignore_index)
    seg_logit = seg_logit[valid_mask[0],:,valid_mask[2],valid_mask[3]]
    seg_logit = seg_logit.permute(1,0)
    seg_label = seg_label[valid_mask].unsqueeze(0)
    valid_size = seg_label.size()[1]##位置
    mse_loss=F.mse_loss(seg_logit, seg_label)
    # mse_loss = torch.mean(torch.pow((seg_logit - seg_label), 2))# x与y相减后平方，求均值即为MSE   rmse=sqrt(mse)  torch.sqrt
    return  mse_loss#, valid_size


def r2loss(seg_logit, seg_label):
    ignore_index=0
    valid_mask = torch.where(seg_label !=ignore_index)

    seg_logit = seg_logit[valid_mask[0],:,valid_mask[2],valid_mask[3]]
    seg_logit = seg_logit.permute(1,0)
    seg_label = seg_label[valid_mask].unsqueeze(0)
    valid_size = seg_label.size()[1]##位置

    target_mean = torch.mean(seg_label)
    ss_tot = torch.sum((seg_label - target_mean) ** 2)
    ss_res = torch.sum((seg_label - seg_logit) ** 2)
    r2 = 1 - ss_res / ss_tot
    return r2, valid_size


def dice_loss_cai(prediction, target):
    """Calculating the dice loss
    Args:
        prediction = predicted image
        target = Targeted image
    Output:
        dice_loss"""
    smooth = 1.0

    i_flat = prediction.view(-1)
    t_flat = target.view(-1)

    intersection = (i_flat * t_flat).sum()

    return 1 - ((2. * intersection + smooth) / (i_flat.sum() + t_flat.sum() + smooth))



def dice_loss(logits, true, eps=1e-7):
    """Computes the Sørensen–Dice loss.

    Note that PyTorch optimizers minimize a loss. In this
    case, we would like to maximize the dice loss so we
    return the negated dice loss.

    Args:
        true: a tensor of shape [B, 1, H, W].
        logits: a tensor of shape [B, C, H, W]. Corresponds to
            the raw output or logits of the model.
        eps: added to the denominator for numerical stability.

    Returns:
        dice_loss: the Sørensen–Dice loss.
    """
    num_classes = logits.shape[1]
    if num_classes == 1:
        true_1_hot = torch.eye(num_classes + 1)[true.squeeze(1)]
        true_1_hot = true_1_hot.permute(0, 3, 1, 2).float()
        true_1_hot_f = true_1_hot[:, 0:1, :, :]
        true_1_hot_s = true_1_hot[:, 1:2, :, :]
        true_1_hot = torch.cat([true_1_hot_s, true_1_hot_f], dim=1)
        pos_prob = torch.sigmoid(logits)
        neg_prob = 1 - pos_prob
        probas = torch.cat([pos_prob, neg_prob], dim=1)
    else:
        true_1_hot = torch.eye(num_classes)[true.squeeze(1)]
        true_1_hot = true_1_hot.permute(0, 3, 1, 2).float()
        probas = F.softmax(logits, dim=1)
    true_1_hot = true_1_hot.type(logits.type())
    dims = (0,) + tuple(range(2, true.ndimension()))
    intersection = torch.sum(probas * true_1_hot, dims)
    cardinality = torch.sum(probas + true_1_hot, dims)
    dice_loss = (2. * intersection / (cardinality + eps)).mean()
    return (1 - dice_loss)


def calc_loss(prediction, target, bce_weight=0.5):

    if target.shape[1] != 1:
        target = target.unsqueeze(dim=1)

    bce = F.binary_cross_entropy_with_logits(prediction, target)
    prediction = F.sigmoid(prediction)
    dice = dice_loss_cai(prediction, target)
    # FocalLoss=FocalLoss()
    loss_dice_bce = bce * bce_weight + dice * (1 - bce_weight)
    # loss_focal_bce = bce * bce_weight + focal * (1 - bce_weight)
    return loss_dice_bce



def OA(Confusion_Matrix):
    CM = Confusion_Matrix
    xia_list = []
    for i in range(len(CM)):
        xia_list.append(sum(CM[i]))
    xia = sum(xia_list)
    shang_list = []
    for i in range(len(CM)):
        shang_list.append(CM[i][i])
    shang = sum(shang_list)
    OA = shang / xia
    return OA

def KP(Overall_Accuracy, Confusion_Matrix):
    CM = Confusion_Matrix
    p0 = Overall_Accuracy
    pe_xia_list = []
    for i in range(len(CM)):
        pe_xia_list.append(sum(CM[i]))
    pe_xia = sum(pe_xia_list) ** 2
    CMT = list(map(list, zip(*CM))) # 转置
    pe_shang_list = []
    for i in range(len(CM)):
        pe_shang_list.append(sum(CM[i]) * sum(CMT[i]))
    pe_shang = sum(pe_shang_list)
    pe = pe_shang / pe_xia
    KP = (p0 - pe) / (1 - pe)
    return KP

def CE(Class, Confusion_Matrix):
    CM = Confusion_Matrix
    Class_list = CM[Class]
    Commission_list = copy.deepcopy(Class_list)
    # del Commission_list[Class]
    CE = sum(Commission_list) / sum(Class_list)
    return CE
def OE(Class, Confusion_Matrix):
    CM = Confusion_Matrix
    CMT = list(map(list, zip(*CM))) # 转置
    Class_list = CMT[Class]
    Ommission_list = copy.deepcopy(Class_list)
    del Ommission_list[Class]
    OE = sum(Ommission_list) / sum(Class_list)
    return OE

def JD(Pred, label):
    oa=0
    kappa=0
    precision=0
    recall=0
    for i in range(16):
        img_bh=Pred[i,0,:,:]
        img_uis=label[i,0,:,:]
        img_bh_f=img_bh.flatten().astype(int)
        img_uis_f=img_uis.flatten().astype(int)
        cm=confusion_matrix(img_bh_f,img_uis_f)
        _ , fp, fn, tp=cm.ravel()
        precision+= tp / (tp+fp)  # 查准率
        recall += tp / (tp+fn)
        oa+=OA(cm)
        kappa+=KP(OA(cm),cm)
    kappa=kappa/16
    oa=oa/16
    recall=recall/16
    precision=precision/16
    return oa,kappa,precision,recall

# class FocalLoss(nn.Module):
#     def __init__(self, gamma=0, alpha=None, size_average=True):  #gamma=2, alpha=0.75
#         super(FocalLoss, self).__init__()
#         self.gamma = gamma
#         self.alpha = alpha
#         if isinstance(alpha,(float,int, long)): self.alpha = torch.Tensor([alpha,1-alpha])
#         if isinstance(alpha,list): self.alpha = torch.Tensor(alpha)
#         self.size_average = size_average

#     def forward(self, input, target):
#         if input.dim()>2:
#             input = input.view(input.size(0),input.size(1),-1)  # N,C,H,W => N,C,H*W
#             input = input.transpose(1,2)    # N,C,H*W => N,H*W,C
#             input = input.contiguous().view(-1,input.size(2))   # N,H*W,C => N*H*W,C
#         target = target.view(-1,1)

#         logpt = F.log_softmax(input)
#         logpt = logpt.gather(1,target)
#         logpt = logpt.view(-1)
#         # pt = Variable(logpt.data.exp())
#         pt= torch.exp(logpt)

#         if self.alpha is not None:
#             if self.alpha.type()!=input.data.type():
#                 self.alpha = self.alpha.type_as(input.data)
#             at = self.alpha.gather(0,target.data.view(-1))
#             logpt = logpt * at

#         loss = -1 * (1-pt)**self.gamma * logpt
#         if self.size_average: return loss.mean()
#         else: return loss.sum()




def generalized_dice_coeff(y_true, y_pred):
    #y_true,y_pred shape=[num_label,H,W,C]
    num_label=y_pred.shape[0]
    w=F.zeros(shape=(num_label,))
    w=F.sum(y_true,axis=(1,2,3))
    w=1/(w**2+0.000001)
    # Compute gen dice coef:
    intersection_w = w*F.sum(y_true * y_pred, axis=[1,2,3])
    union_w = w*F.sum(y_true+y_pred, axis=[1,2,3])
    return F.mean( (2. * intersection_w + F.smooth) / (union_w + F.smooth), axis=0)    
 
def generalized_dice_loss(y_true, y_pred):
    return 1 - generalized_dice_coeff(y_true, y_pred)


