# Use an official Node.js runtime as a parent image
FROM node:14

# Set the working directory in the container
WORKDIR /usr/src/app

# Copy package.json and package-lock.json to the working directory
COPY package.json package-lock.json ./

# Install project dependencies
RUN npm install -g purescript
RUN npm install -g spago
RUN npm install

# Copy the rest of the application code to the working directory
COPY . .

# Build the PureScript project
RUN npx spago build

# Expose the port the app runs on
EXPOSE 8080

# Define the command to run the application
CMD ["node", "output/Main/index.js"]