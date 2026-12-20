pipeline {
    agent any

    stages {

        stage('Checkout') {
            steps {
                echo 'Getting project source code...'
                checkout scm
            }
        }

        stage('Build Docker Image') {
            steps {
                echo 'Building Docker image...'
                sh 'docker build -t sac-a-dos-optimisation:latest .'
            }
        }

        stage('Test Docker Image') {
            steps {
                echo 'Checking required R packages...'
                sh '''
                docker run --rm sac-a-dos-optimisation:latest R -q -e "
                pkgs <- c('shiny', 'bslib', 'reticulate', 'DT', 'ggplot2', 'plotly')
                stopifnot(all(sapply(pkgs, requireNamespace, quietly=TRUE)))
                cat('All required packages are installed.\\n')
                "
                '''
            }
        }
    }

    post {
        success {
            echo 'Pipeline completed successfully!'
        }
        failure {
            echo 'Pipeline failed. Check the logs.'
        }
    }
}
