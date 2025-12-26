if ('getContext' in document.createElement('canvas')) {
    HTMLImageElement.prototype.play = function() {
        if (this.storeCanvas) {
            this.storeCanvas.parentElement.removeChild(this.storeCanvas);
            this.storeCanvas = null;
            image.style.opacity = '';
        }
        if (this.storeUrl) {
            this.src = this.storeUrl;
        }
    };
    HTMLImageElement.prototype.stop = function() {
        var canvas = document.createElement('canvas');
        var width = this.width, height = this.height;
        if (width && height) {
            if (!this.storeUrl) {
                this.storeUrl = this.src;
            }
            canvas.width = width;
            canvas.height = height;
            canvas.getContext('2d').drawImage(this, 0, 0, width, height);
            try {
                this.src = canvas.toDataURL("image/gif");
            } catch(e) {
                this.removeAttribute('src');
                canvas.style.position = 'absolute';
                this.parentElement.insertBefore(canvas, this);
                this.style.opacity = '0';
                this.storeCanvas = canvas;
            }
        }
    };
}