import torch
import torch.nn as nn
import dgl
import dgl.function as fn
import pandas as pd
from sklearn.model_selection import train_test_split
from torch.utils.data import DataLoader, TensorDataset

# Load LiDAR and spectral data (replace with actual file paths)
lidar_data = pd.read_csv("path/to/your/lidar_data.csv")
spectral_data = pd.read_csv("path/to/your/spectral_data.csv")

# Assuming building IDs are present in both datasets
common_building_ids = set(lidar_data['building_id']).intersection(set(spectral_data['building_id']))

# Filter data to include only common building IDs
lidar_data = lidar_data[lidar_data['building_id'].isin(common_building_ids)]
spectral_data = spectral_data[spectral_data['building_id'].isin(common_building_ids)]

# Combine LiDAR and spectral data into a single DataFrame
building_data = pd.merge(lidar_data, spectral_data, on='building_id')

# Extract features and labels
features = building_data[
    ['lidar_feature_1', 'lidar_feature_2', 'lidar_feature_3', 'spectral_feature_1', 'spectral_feature_2',
     'spectral_feature_3']].values
labels = building_data['building_height'].values

# Split the data into training and testing sets
features_train, features_test, labels_train, labels_test = train_test_split(features, labels, test_size=0.2,
                                                                            random_state=42)

# Convert data to PyTorch tensors
features_train_tensor = torch.FloatTensor(features_train)
labels_train_tensor = torch.FloatTensor(labels_train)
features_test_tensor = torch.FloatTensor(features_test)
labels_test_tensor = torch.FloatTensor(labels_test)

# Create a graph
graph = dgl.from_networkx(your_networkx_graph)  # Replace with your graph creation logic


# Define a simple GNN model
class GNNModel(nn.Module):
    def __init__(self, in_feats, hidden_feats, out_feats):
        super(GNNModel, self).__init__()
        self.conv1 = dgl.nn.GraphConv(in_feats, hidden_feats)
        self.conv2 = dgl.nn.GraphConv(hidden_feats, out_feats)

    def forward(self, g, features):
        x = F.relu(self.conv1(g, features))
        x = self.conv2(g, x)
        return x


# Instantiate the GNN model
model = GNNModel(in_feats=6, hidden_feats=64, out_feats=1)

# Define loss function and optimizer
criterion = nn.MSELoss()
optimizer = torch.optim.Adam(model.parameters(), lr=0.01)

# Training loop
for epoch in range(100):
    model.train()
    logits = model(graph, features_train_tensor)
    loss = criterion(logits.squeeze(), labels_train_tensor)

    optimizer.zero_grad()
    loss.backward()
    optimizer.step()

    print(f'Epoch {epoch + 1}, Loss: {loss.item()}')

# Test the model
model.eval()

with torch.no_grad():
    predictions = model(graph, features_test_tensor).squeeze().numpy()

# Evaluate the model (you can use appropriate metrics)
from sklearn.metrics import mean_squared_error

mse = mean_squared_error(labels_test, predictions)
print(f'Mean Squared Error on Test Data: {mse}')